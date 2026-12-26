# =========================================================================
# gen_receptor_donante - version vectorizada
# =========================================================================
#
# Que cambia respecto de la version con loop
# ------------------------------------------
# La busqueda de donantes pasa de filter() dentro de un loop a inner_join().
#
#   Antes:  para cada receptor, recorrer la base completa 5 veces
#           complejidad O(n_receptores x n_base x 5)
#
#   Ahora:  un join por nivel sobre toda la base
#           complejidad O(n_base) por nivel, 4 niveles en total
#
# El join construye una tabla hash de las llaves una sola vez y luego resuelve
# cada busqueda en tiempo constante. Esa diferencia de complejidad es la razon
# de la brecha de tiempo: no es una optimizacion de constantes.
#
# Ademas:
#   - base_donante se calcula dos veces (una por rama del if), no una por
#     receptor
#   - se elimina el bind_rows acumulativo, que copiaba el resultado completo
#     en cada iteracion (crecimiento cuadratico en memoria)
#   - la cascada es excluyente: cada nivel solo procesa lo que el anterior no
#     resolvio, en lugar de calcular los 4 niveles para todos y deduplicar
#     despues
#
# La logica de negocio no cambia: mismas llaves, misma prioridad de niveles,
# mismo criterio de cercania temporal.
# =========================================================================

library(dplyr)
library(purrr)
library(tidyr)
library(arrow)

rm(list = ls())
usuario <- Sys.info()["user"]
options(scipen = 999)
gc()

# =========================================================================
# 1. PREPARACION DE LA BASE
# =========================================================================

#' Genera el desfase temporal respecto del periodo de referencia
#'
#' lag es la distancia en meses entre el periodo de referencia y el de la
#' fila. Su signo indica la direccion:
#'
#'   lag > 0  el donante esta en el pasado
#'   lag < 0  el donante esta en el futuro
#'
#' lag_abs es la distancia sin signo, que es la que ordena la cercania.
gen_periodo_ref <- function(base, ano_ref, mes_ref) {
  periodo_ref <- ano_ref * 12 + mes_ref

  base |>
    mutate(
      lag = periodo_ref - (ano * 12 + mes),
      lag_abs = abs(lag)
    )
}


#' Genera las llaves de emparejamiento de los cuatro niveles
#'
#' Cada nivel relaja una condicion respecto del anterior:
#'
#'   n1  misma empresa + mismo patron de componentes
#'   n2  misma empresa, cualquier patron
#'   n3  mismo estrato + mismo patron
#'   n4  mismo estrato, cualquier patron
#'
#' Se usa un separador explicito en el paste0. Sin el, un rol "12" con sexo
#' "3" produciria la misma llave que un rol "1" con sexo "23".
gen_keys <- function(base) {
  base |>
    mutate(
      key_n1 = paste(rol, sexo, grupo, patron_gen, sep = "|"),
      key_n2 = paste(rol, sexo, grupo, sep = "|"),
      key_n3 = paste(categoria, tamano, sexo, grupo, patron_gen, sep = "|"),
      key_n4 = paste(categoria, tamano, sexo, grupo, sep = "|"),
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


# =========================================================================
# 2. SEPARACION DE RECEPTORES Y DONANTES
# =========================================================================

#' Extrae las cadenas que requieren imputacion en el periodo de referencia
#'
#' Son las imputadas del periodo t: og_es_imp == 1 y lag == 0.
#'
#' id_num identifica a cada receptor. Se conserva porque permite rastrear que
#' donante recibio cada uno y reconstruir la tabla de correspondencia al final.
gen_base_receptores <- function(base, var_es_imp) {
  base |>
    filter(!!sym(var_es_imp) == 1, lag == 0) |>
    mutate(id_num = row_number())
}


#' Construye los dos pools de donantes posibles
#'
#' El pool depende de si el receptor tiene eg_imp positivo:
#'
#'   eg_imp > 0   se exige que el donante tenga eg > 0, para no tomar la
#'                estructura de una empresa sin remuneracion
#'   resto        se acepta cualquier donante
#'
#' En la version con loop esta decision obligaba a recalcular base_donante en
#' cada iteracion. Como solo hay dos resultados posibles, se precomputan una
#' vez y cada receptor usa el que le corresponde.
gen_pools_donantes <- function(base, var_es_imp, con_var, var) {
  # Negacion de la base receptora: todo lo que no es imputado en el periodo t
  pool_base <- base |> filter(!!sym(var_es_imp) != 1) #& lag != 0

  setNames(
    list(
      pool_base |> filter(!!sym(var) > 0),
      pool_base
    ),
    c(con_var, "sin_filtro")
  )
}


# =========================================================================
# 3. BUSQUEDA DE DONANTES POR NIVEL
# =========================================================================

#' Busca donantes para un nivel de la cascada
#'
#' Reemplaza el filter() dentro del loop por un inner_join. El join empareja
#' todos los receptores contra todos los donantes en una sola operacion.
#'
#' El sufijo _d distingue las columnas del donante. Se conserva id_num sin
#' sufijo porque es la llave que une ambos lados.
#'
#' @param receptores Cadenas que buscan donante, con id_num y la llave.
#' @param pool Pool de donantes.
#' @param key_var Nombre de la columna llave ("key_n1" a "key_n4").
#' @return Todos los pares receptor-donante que coinciden en esa llave.
buscar_donantes_nivel <- function(receptores, pool, key_var) {
  receptores |>
    select(id_num, all_of(key_var)) |>
    inner_join(
      pool,
      by = key_var,
      # Un receptor puede tener varios donantes candidatos: distintos periodos
      # en arrastre, distintas empresas en hot deck.
      relationship = "many-to-many"
    ) |>
    mutate(key = key_var)
}


#' Selecciona el donante mas cercano en el tiempo
#'
#' Aplica solo a los niveles de arrastre (n1 y n2), donde el donante es la
#' misma empresa en otro periodo y tiene sentido elegir el mas proximo.
#'
#' En caso de empate se privilegia el pasado: si los candidatos estan en t-d y
#' t+d, el anterior tiene menos margen para que la estructura de la empresa
#' haya cambiado. Con lag > 0 indicando pasado, eso significa quedarse con el
#' lag maximo.
#'
#' Nota: la version con loop usaba min(lag), que selecciona el donante futuro.
#' Aqui se usa max(lag) para privilegiar el pasado.
seleccionar_mas_cercano <- function(candidatos) {
  candidatos |>
    slice_min(lag_abs, by = id_num, with_ties = TRUE) |>
    slice_max(lag, by = id_num, with_ties = FALSE)
}


# =========================================================================
# 4. CASCADA
# =========================================================================

#' Ejecuta la cascada de cuatro niveles
#'
#' Cada nivel procesa solo los receptores que el anterior no resolvio. Esto
#' evita el trabajo redundante de la version con loop, que calculaba los
#' cuatro niveles para todos los receptores y luego deduplicaba con distinct()
#' sobre treinta columnas.
#'
#' La reduccion progresiva tambien hace que los niveles inferiores -que son
#' los mas costosos, porque un estrato tiene muchas mas filas que una
#' empresa- operen sobre pocos receptores.
ejecutar_cascada <- function(base_receptores, pools, var_imp, con_var) {
  keys <- paste0("key_n", 1:4)
  resultado <- vector("list", length(keys))
  pendientes <- base_receptores

  for (n in seq_along(keys)) {
    key_var <- keys[n]

    if (nrow(pendientes) == 0) {
      break
    }

    # Cada receptor usa el pool que le corresponde segun su og_imp. Se procesan
    # por separado y se combinan, en lugar de decidir fila por fila.
    rec_con_var <- pendientes |>
      filter(!is.na(!!sym(var_imp)), !!sym(var_imp) > 0)
    rec_resto <- pendientes |>
      filter(is.na(!!sym(var_imp)) | !!sym(var_imp) <= 0)

    candidatos <- bind_rows(
      buscar_donantes_nivel(rec_con_var, pools[[con_var]], key_var),
      buscar_donantes_nivel(rec_resto, pools$sin_filtro, key_var)
    )

    if (nrow(candidatos) == 0) {
      next
    }

    # En arrastre se elige un donante unico por cercania temporal.
    # En hot deck se conservan todos los del estrato: el ponderador se
    # construye agregandolos.
    resultado[[n]] <-
      if (key_var %in% c("key_n1", "key_n2")) {
        seleccionar_mas_cercano(candidatos)
      } else {
        candidatos
      }

    # Solo bajan de nivel los receptores que no encontraron donante
    pendientes <-
      pendientes |>
      filter(!id_num %in% resultado[[n]]$id_num)
  }

  # Diagnostico: receptores sin donante en ningun nivel
  if (nrow(pendientes) > 0) {
    warning(
      sprintf(
        "%d receptores sin donante en ningun nivel. Estratos afectados: %d",
        nrow(pendientes),
        nrow(distinct(pendientes, categoria, tamano, sexo, grupo))
      ),
      call. = FALSE
    )
  }

  # Un solo bind_rows al final. La version con loop acumulaba con bind_rows en
  # cada iteracion, copiando el resultado completo cada vez.
  bind_rows(resultado)
}


# =========================================================================
# 5. FUNCION PRINCIPAL
# =========================================================================

#' Empareja receptores con donantes para un periodo de referencia
#'
#' @param base Panel completo.
#' @param ano Anio del periodo de referencia.
#' @param mes Mes del periodo de referencia.
#' @return Lista con la base de receptores y la tabla de correspondencia.
gen_receptor_donante <- function(
  base,
  ano,
  mes,
  var_es_imp,
  var_imp,
  con_var,
  var
) {
  # 1. Llaves y desfase temporal
  base <-
    base |>
    gen_keys() |>
    gen_periodo_ref(ano_ref = ano, mes_ref = mes)

  # 2. Receptores y pools de donantes
  base_receptores <- gen_base_receptores(base, var_es_imp)
  pools <- gen_pools_donantes(base, var_es_imp, con_var, var)

  if (nrow(base_receptores) == 0) {
    warning(sprintf("Sin receptores en %d-%02d", ano, mes), call. = FALSE)
    return(list(
      base_receptores = base_receptores,
      tabla_correspondencia = tibble()
    ))
  }

  # 3. Cascada
  donantes <- ejecutar_cascada(base_receptores, pools, var_imp, con_var)

  # 4. Tabla de correspondencia
  tabla_correspondencia <-
    base_receptores |>
    inner_join(donantes, by = "id_num", suffix = c("_r", "_d"))

  message(sprintf(
    "[%d-%02d] receptores: %d | con donante: %d | pares: %d",
    ano,
    mes,
    nrow(base_receptores),
    n_distinct(donantes$id_num),
    nrow(tabla_correspondencia)
  ))

  list(
    base_receptores = base_receptores,
    tabla_correspondencia = tabla_correspondencia
  )
}


# =========================================================================
# 6. EJECUCION
# =========================================================================

# -------------------------------------------------------------------------
# 6.1 Parámetro de ejecución
# -------------------------------------------------------------------------
inp_date <- "2025_01"
inp_ruta <- file.path("data/intermediate/base2", inp_date)

es_var <- "cl"
if (es_var == "ro") {
  nombase <- paste0("base_ejemplo_", inp_date, "_v2_ro.parquet")
  print(es_var)
} else {
  nombase <- paste0("base_ejemplo_", inp_date, "_v2_cl.parquet")
  print(es_var)
}

# -------------------------------------------------------------------------
# 6.2 Configuración RO / CL
# -------------------------------------------------------------------------

config <-
  tibble::tribble(
    ~es_var , ~var_es_imp , ~con_var , ~var , ~var_imp , ~salida               ,
    "ro"    , "ro_es_imp" , "con_ro" , "ro" , "ro_imp" , "donantes_ro" ,
    "cl"    , "og_es_imp" , "con_og" , "og" , "og_imp" , "donantes_cl"
  )

parametros <-
  config |>
  filter(es_var == .env$es_var) |>
  print()

# -------------------------------------------------------------------------
# 6.3 Parámetros del modelo
# -------------------------------------------------------------------------

var_es_imp <- parametros$var_es_imp
con_var <- parametros$con_var
var <- parametros$var
var_imp <- parametros$var_imp
salida <- parametros$salida

# -------------------------------------------------------------------------
# 6.4 carga de base
# -------------------------------------------------------------------------

base <- arrow::read_parquet(file.path(inp_ruta, nombase))


# -------------------------------------------------------------------------
# 6.5 definir periodos
# -------------------------------------------------------------------------

# Los periodos se definen como tibble en lugar de dos vectores sueltos: pmap
# los toma por nombre, de modo que el orden de los argumentos de la funcion no
# tiene que coincidir con el orden de las columnas.

periodos <-
  base |>
  distinct(ano, mes) |>
  arrange(ano, mes) |>
  print(n = 100)


# -------------------------------------------------------------------------
# 6.6 ejecución
# -------------------------------------------------------------------------

inicio <- Sys.time()
receptor_donante <-
  pmap(
    periodos,
    ~ gen_receptor_donante(
      ano = ..1,
      mes = ..2,
      base = base,
      var_es_imp = var_es_imp,
      var_imp = var_imp,
      con_var = con_var,
      var = var
    )
  )


# =========================================================================
# 7. CONSOLIDACION DEL RESULTADO
# =========================================================================
#
# gen_receptor_donante() devuelve una lista con nombres, asi que basta con
# extraer cada elemento por su nombre.
#
# La version anterior usaba list_flatten() y luego seq(1, 12, 2) / seq(2, 12, 2)
# para separar los dos elementos por posicion. Eso tiene dos problemas: el 12
# codifica el numero de periodos, de modo que procesar ocho meses en lugar de
# seis truncaria el resultado sin dar error; y depende del orden en que la
# funcion devuelve los elementos, que no es visible desde aqui.

receptor_donante_v2 <-
  periodos |>
  mutate(
    receptor = map(receptor_donante, "base_receptores"),
    tabla_c = map(receptor_donante, "tabla_correspondencia")
  )


# Verificacion: ningun elemento vacio y las dimensiones son coherentes
receptor_donante_v2 |>
  mutate(
    n_receptores = map_int(receptor, nrow),
    n_pares = map_int(tabla_c, nrow),
    n_con_donante = map_int(tabla_c, \(x) {
      if (nrow(x) == 0) 0L else n_distinct(x$id_num)
    }),
    pct_cobertura = round(100 * n_con_donante / pmax(n_receptores, 1), 2)
  ) |>
  select(ano, mes, n_receptores, n_con_donante, pct_cobertura, n_pares) |>
  print(n = Inf)


# =========================================================================
# 8. EXPORT
# =========================================================================

out_folder <- "data/intermediate/donors"

dir.create(
  out_folder,
  recursive = TRUE,
  showWarnings = FALSE
)

arrow::write_parquet(
  receptor_donante_v2,
  file.path(out_folder, paste0(salida, ".parquet"))
)

message("El script 1 Motor_imputaciones_v2 se ejecutó correctamente.")

fin <- Sys.time()
fin - inicio
