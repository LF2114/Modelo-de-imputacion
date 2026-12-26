#-------------------------------------
# Nombre: Luis Felipe
# Fecha: 070926
#-------------------------------------

#generar cadena larga
gen_cadenalarga <- function(base) {
  base <-
    base |>
    mutate(
      cadena_larga = paste(
        ano,
        mes,
        categoria,
        tamano,
        rol,
        sexo,
        grupo,
        sep = "|"
      )
    )
}

#'1 funciones de consistencia de preparacion base imputacion
gen_arreglos <- function(base) {
  base |>
    rename(
      ro = ro_sgoe,
      cl = cl_sgoe,
      ro_es_imp = ro_es_imputado,
      cl_es_imp = cl_es_imputado
    ) |>
    mutate(
      ro_es_imp = if_else(ro_es_imp == "Imputado", 1, 0, missing = 0),
      cl_es_imp = if_else(cl_es_imp == "Imputado", 1, 0, missing = 0),
      id_temporal = paste0(ano, mes)
    )
}

#'1.1 revertir arreglos de preparacion de la base de imputacion
revertir_arreglos <- function(base) {
  base |>
    rename(
      ro_es_imputado = ro_es_imp,
      cl_es_imputado = cl_es_imp
    ) |>
    mutate(
      ro_es_imputado = if_else(
        ro_es_imputado == 1,
        "Imputado",
        "Efectivo"
      ),
      cl_es_imputado = if_else(
        cl_es_imputado == 1,
        "Imputado",
        "Efectivo"
      )
    )
}

#'2 generar variable patron componentes
gen_patron_gen <- function(base, componentes) {
  base <-
    base |>
    mutate(
      patron_gen = pmap_chr(
        #opera como un for con 11 cols
        pick(!!componentes),
        function(...) {
          #entra la fila1, fila2,..., filan
          x <- c(...) #x conserva los nombres
          nombres <- names(x) #se guardan los nombres
          paste(nombres[!is.na(x) & x != 0], collapse = ",")
          #se actualizo x > 0 por x != 0, dado que en algunos casos las empresas se equivocan
          #conserva los nombres que cumplen la condicion
        }
      )
    )
}

#'3 generar funcion de calculo para cl
gen_calculos <- function(base) {
  base |>
    mutate(
      og = cl - ro - c6,
      og_es_imp = if_else((og != og_imp) | cl_es_imp == 1, 1, 0, missing = 0)
    )
}

#'4 comparar bases
gen_result <- function(base1, base2) {
  comparacion <- tibble(
    variable = names(base2),
    iguales = map_lgl(
      names(base2),
      function(x) identical(base2[[x]], base1[[x]])
    )
  )
  print(comparacion, n = 1000)
  invisible(comparacion)
}

#'5 estimar ro/og
gen_suma_var <- function(base, componentes, var) {
  base <-
    base |>
    mutate(
      !!var := rowSums(
        pick(!!componentes),
        na.rm = TRUE
      )
    )
}

validar_vars <- function(data, vars, nombre) {
  vars_chr <- map_chr(vars, as_name)

  vars_faltantes <- setdiff(
    vars_chr,
    names(data)
  )

  if (length(vars_faltantes) == 0) {
    message(
      "✓ Todas las variables de ",
      nombre,
      " están presentes en la base."
    )
  } else {
    message(
      "✗ Faltan variables de ",
      nombre,
      ": ",
      paste(vars_faltantes, collapse = ", ")
    )
  }
}

# Lee cada archivo y extrae inmediatamente sus receptores para evitar mantener
# simultaneamente en memoria todas las bases Parquet.
extraer_receptores <- function(base_rd) {
  receptores <- vector("list", length(base_rd$receptor_donante))

  for (i in seq_along(base_rd$receptor_donante)) {
    receptores[[i]] <-
      base_rd$receptor_donante[[i]] |>
      group_by(cadena_larga_r) |>
      slice(1) |> # Elige la primera fila de cada id_num/key.
      ungroup()
  }

  bind_rows(receptores)
}

cargar_receptores <- function(archivos) {
  receptores <- vector("list", length(archivos))

  for (i in seq_along(archivos)) {
    receptores[[i]] <-
      archivos[[i]] |>
      arrow::read_parquet() |>
      extraer_receptores()
  }

  bind_rows(receptores)
}

#'6 Seleccionar variables de la base microdatos
selecc_variables <- function(base) {
  base <-
    base |>
    select(
      ano,
      mes,
      rol,
      categoria,
      tamano,
      grupo,
      sexo,
      #nt,
      ho = ho_imp,
      #he,
      #ht,
      ro = ro_imp,
      c1,
      c2,
      c3,
      c4,
      c5,
      c7,
      c10,
      c11,
      og = og_imp,
      cl = cl_imp,
      re = re_imp,
      c8,
      c12,
      c13,
      c14,
      c16,
      cadena_larga
    )
}

# gen roles unicos por ano/mes
gen_nroles <- function(base) {
  base |>
    group_by(ano, mes) |>
    summarise(n = n_distinct(rol, na.rm = TRUE), .groups = "drop")
}
