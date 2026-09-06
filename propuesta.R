# =============================================================================
# Propuesta: flujo unificado de imputacion
# =============================================================================
# Reemplaza la ejecucion secuencial de:
#   1 Motor_imputaciones_v2.R -> 2 Motor_componentes_imp.R -> 4 Union_bases.R
#
# La principal diferencia es que los ponderadores se calculan por grupos en
# bloque. No se filtra tabla_c una vez por cada receptor ni se conservan filas
# duplicadas por donante cuando el resultado final requiere una por receptor.
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(purrr)
  library(tidyr)
  library(arrow)
})

options(scipen = 999)

# Componentes que existen en la base. Mantener esta unica definicion evita que
# cada etapa use rangos fragiles como c1:c11.
COMPONENTES <- c(1:5, 7, 10:11)
COMPONENTES_BASE <- paste0("c", COMPONENTES)
COMPONENTES_DONANTE <- paste0(COMPONENTES_BASE, "_d")
PESOS_DONANTE <- paste0("w", COMPONENTES, "_d")
COMPONENTES_IMPUTADOS <- paste0(COMPONENTES_BASE, "_im")


validar_columnas <- function(datos, columnas, nombre) {
  faltantes <- setdiff(columnas, names(datos))
  if (length(faltantes) > 0) {
    stop(
      sprintf("%s no contiene: %s", nombre, paste(faltantes, collapse = ", ")),
      call. = FALSE
    )
  }
  invisible(datos)
}


crear_llaves <- function(base) {
  base |>
    mutate(
      key_n1 = paste(rol, sexo, grupo, patron_gen, sep = "|"),
      key_n2 = paste(rol, sexo, grupo, sep = "|"),
      key_n3 = paste(categoria, tamano, sexo, grupo, patron_gen, sep = "|"),
      key_n4 = paste(categoria, tamano, sexo, grupo, sep = "|"),
      cadena_larga = paste(ano, mes, categoria, tamano, rol, sexo, grupo, sep = "|")
    )
}


agregar_lag <- function(base, ano_ref, mes_ref) {
  periodo_ref <- ano_ref * 12 + mes_ref
  base |>
    mutate(
      lag = periodo_ref - (ano * 12 + mes),
      lag_abs = abs(lag)
    )
}


buscar_donantes_nivel <- function(receptores, pool, llave) {
  if (nrow(receptores) == 0L || nrow(pool) == 0L) return(tibble())

  receptores |>
    select(id_num, all_of(llave)) |>
    inner_join(pool, by = llave, relationship = "many-to-many") |>
    mutate(key = llave)
}


seleccionar_donante_arrastre <- function(candidatos) {
  candidatos |>
    slice_min(lag_abs, by = id_num, with_ties = TRUE) |>
    # Ante igualdad de distancia, se privilegia el pasado (lag positivo).
    slice_max(lag, by = id_num, with_ties = FALSE)
}


generar_correspondencia_periodo <- function(base, ano, mes) {
  base_ref <- base |>
    agregar_lag(ano_ref = ano, mes_ref = mes)

  receptores <- base_ref |>
    filter(ro_es_imp == 1, lag == 0) |>
    mutate(id_num = row_number())

  if (nrow(receptores) == 0L) {
    return(tibble())
  }

  pool_base <- base_ref |> filter(ro_es_imp != 1)
  pools <- list(
    con_ro = pool_base |> filter(ro > 0),
    sin_filtro = pool_base
  )

  pendientes <- receptores
  encontrados <- vector("list", 4L)
  llaves <- paste0("key_n", 1:4)

  for (i in seq_along(llaves)) {
    if (nrow(pendientes) == 0L) break
    llave <- llaves[[i]]

    candidatos <- bind_rows(
      buscar_donantes_nivel(
        pendientes |> filter(!is.na(ro_imp), ro_imp > 0), pools$con_ro, llave
      ),
      buscar_donantes_nivel(
        pendientes |> filter(is.na(ro_imp) | ro_imp <= 0), pools$sin_filtro, llave
      )
    )

    if (nrow(candidatos) == 0L) next

    encontrados[[i]] <- if (llave %in% c("key_n1", "key_n2")) {
      seleccionar_donante_arrastre(candidatos)
    } else {
      candidatos
    }

    pendientes <- pendientes |>
      filter(!id_num %in% encontrados[[i]]$id_num)
  }

  donantes <- bind_rows(encontrados)
  if (nrow(donantes) == 0L) return(tibble())

  receptores |>
    inner_join(donantes, by = "id_num", suffix = c("_r", "_d"))
}


# Calcula todos los ponderadores de una vez. Para key_n1/n2 hay un donante
# elegido; para key_n3/n4 se agregan todos los donantes candidatos del estrato.
calcular_componentes_imputados <- function(tabla_correspondencia) {
  if (nrow(tabla_correspondencia) == 0L) return(tibble())

  requeridas <- c(
    "cadena_larga_r", "key", "ro_imp_r", "ro_d", COMPONENTES_DONANTE
  )
  validar_columnas(tabla_correspondencia, requeridas, "tabla_correspondencia")

  columnas_receptor <- c(
    "cadena_larga_r", "key", "ro_imp_r", "ro_es_imp_r",
    "ano_r", "mes_r", "categoria_r", "tamano_r", "rol_r", "sexo_r", "grupo_r"
  )
  columnas_receptor <- intersect(columnas_receptor, names(tabla_correspondencia))

  # Una fila por receptor; los atributos del receptor se repiten por donante.
  receptores <- tabla_correspondencia |>
    select(all_of(columnas_receptor)) |>
    distinct(cadena_larga_r, .keep_all = TRUE)

  # En arrastre el script 1 ya escogio un donante. distinct evita copias
  # accidentales del mismo par sin alterar la seleccion realizada antes.
  pesos_arrastre <- tabla_correspondencia |>
    filter(key %in% c("key_n1", "key_n2")) |>
    select(cadena_larga_r, key, all_of(COMPONENTES_DONANTE), ro_d) |>
    distinct(cadena_larga_r, key, .keep_all = TRUE)

  # En hot-deck el ponderador es la composicion del total de donantes.
  pesos_hot_deck <- tabla_correspondencia |>
    filter(key %in% c("key_n3", "key_n4")) |>
    group_by(cadena_larga_r, key) |>
    summarise(
      across(all_of(COMPONENTES_DONANTE), ~ sum(.x, na.rm = TRUE)),
      ro_d = sum(ro_d, na.rm = TRUE),
      .groups = "drop"
    )

  pesos <- bind_rows(pesos_arrastre, pesos_hot_deck) |>
    mutate(across(
      all_of(COMPONENTES_DONANTE),
      ~ .x / ro_d,
      .names = "tmp_{.col}"
    )) |>
    select(cadena_larga_r, key, starts_with("tmp_"))
  names(pesos)[match(paste0("tmp_", COMPONENTES_DONANTE), names(pesos))] <- PESOS_DONANTE

  resultado <- receptores |>
    left_join(pesos, by = c("cadena_larga_r", "key")) |>
    mutate(across(
      all_of(PESOS_DONANTE),
      ~ ro_imp_r * .x,
      .names = "tmp_{.col}"
    ))
  names(resultado)[match(paste0("tmp_", PESOS_DONANTE), names(resultado))] <- COMPONENTES_IMPUTADOS

  resultado |>
    mutate(
      across(all_of(COMPONENTES_IMPUTADOS), ~ ifelse(.x < 2, 0, .x)),
      across(all_of(COMPONENTES_IMPUTADOS), ~ ifelse(.x == 0, 0, floor(.x + 0.5))),
      residuo = ro_imp_r - rowSums(pick(all_of(COMPONENTES_IMPUTADOS)), na.rm = TRUE),
      c1_im = c1_im + residuo,
      residuo_f = ro_imp_r - rowSums(pick(all_of(COMPONENTES_IMPUTADOS)), na.rm = TRUE)
    )
}


actualizar_base <- function(base, imputaciones) {
  if (anyDuplicated(base$cadena_larga) > 0L) {
    stop("cadena_larga no es unica en la base de entrada.", call. = FALSE)
  }
  if (anyDuplicated(imputaciones$cadena_larga_r) > 0L) {
    stop("Hay mas de una imputacion para un mismo receptor.", call. = FALSE)
  }

  actualizaciones <- imputaciones |>
    select(cadena_larga_r, all_of(COMPONENTES_IMPUTADOS)) |>
    rename(cadena_larga = cadena_larga_r)
  names(actualizaciones)[match(COMPONENTES_IMPUTADOS, names(actualizaciones))] <- COMPONENTES_BASE

  sin_receptor <- anti_join(actualizaciones, base, by = "cadena_larga")
  if (nrow(sin_receptor) > 0L) {
    stop(sprintf("%d receptores no existen en la base final.", nrow(sin_receptor)), call. = FALSE)
  }

  base |>
    rows_update(actualizaciones, by = "cadena_larga") |>
    mutate(ro = rowSums(pick(all_of(COMPONENTES_BASE)), na.rm = TRUE))
}


ejecutar_imputacion <- function(
    archivo_entrada,
    periodos,
    archivo_salida,
    directorio_auditoria = NULL) {
  base <- arrow::read_parquet(archivo_entrada)
  validar_columnas(
    base,
    c("ano", "mes", "categoria", "tamano", "rol", "sexo", "grupo", "patron_gen",
      "ro", "ro_imp", "ro_es_imp", COMPONENTES_BASE),
    "base de entrada"
  )
  validar_columnas(periodos, c("ano", "mes"), "periodos")

  base <- crear_llaves(base)
  correspondencias <- pmap_dfr(
    periodos,
    \(ano, mes) generar_correspondencia_periodo(base, ano, mes)
  )

  if (nrow(correspondencias) == 0L) {
    stop("No se encontraron receptores con donante.", call. = FALSE)
  }

  imputaciones <- calcular_componentes_imputados(correspondencias)
  if (any(imputaciones$residuo_f != 0, na.rm = TRUE)) {
    stop("La suma de componentes imputados no coincide con ro_imp.", call. = FALSE)
  }

  base_final <- actualizar_base(base, imputaciones)
  es_imputado <- base_final$ro_es_imp == 1
  if (!all(base_final$ro[es_imputado] == base_final$ro_imp[es_imputado], na.rm = TRUE)) {
    stop("La validacion ro == ro_imp fallo para al menos un receptor.", call. = FALSE)
  }

  saveRDS(base_final, archivo_salida)

  if (!is.null(directorio_auditoria)) {
    dir.create(directorio_auditoria, recursive = TRUE, showWarnings = FALSE)
    saveRDS(correspondencias, file.path(directorio_auditoria, "correspondencias.rds"))
    saveRDS(imputaciones, file.path(directorio_auditoria, "imputaciones.rds"))
  }

  message(sprintf(
    "Proceso terminado: %d receptores imputados; salida: %s",
    nrow(imputaciones), archivo_salida
  ))
  invisible(list(
    base_final = base_final,
    correspondencias = correspondencias,
    imputaciones = imputaciones
  ))
}


# =============================================================================
# EJECUCION
# Definir los periodos y proporcionar las rutas como argumentos desde un
# entorno seguro. No se incluyen rutas ni nombres de archivos en el repositorio.
# =============================================================================

# Ejemplo de uso (completar las rutas solo en una copia local y segura):
# resultado <- ejecutar_imputacion(
#   archivo_entrada = archivo_entrada_local,
#   periodos = periodos_ejecucion,
#   archivo_salida = archivo_salida_local,
#   directorio_auditoria = directorio_auditoria_local
# )
