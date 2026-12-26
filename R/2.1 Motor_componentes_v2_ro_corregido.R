# =============================================================================
# MOTOR COMPONENTES - VERSION OPTIMIZADA V2
# =============================================================================
#
# Objetivo:
#   Calcular ponderadores de los componentes del RO de los donantes y generar
#   los componentes imputados de los receptores.
#
# Cambios de eficiencia respecto del script original:
#
#   1. Se elimina el loop receptor por receptor de gen_ponderadores().
#      El script original filtraba toda tabla_c una vez por cada id_num.
#
#   2. key_n1/key_n2:
#      se calcula directamente un ponderador por fila de donante y luego se
#      conserva una sola fila por receptor.
#
#   3. key_n3/key_n4:
#      se agrega directamente por id_num + cadena_larga_r, evitando repetir
#      summarise() para cada receptor.
#
#   4. Se evita map_dfr() dentro del for.
#
#   5. Se conserva la estructura de salida receptor_donante_v3.
#
#   6. V2: con ro_d = 0, NA/NaN en componentes imputados se convierte a 0.
#
#   7. La logica de imputacion restante se mantiene:
#      ci_im = ro_imp_r * wi_d
#      ci_im < 2 -> 0
#      redondeo
#      residuo -> c1_im
#      residuo_f como control final.
#
# =============================================================================

library(dplyr)
library(tidyr)
library(purrr)
library(glue)

rm(list = ls())
usuario <- Sys.info()["user"]
options(scipen = 999)
gc()

# Definir parametros ----------------------------------------------------------
config <-
  tibble(
    inp_folder = "data/intermediate/donors",
    inp_file = "donantes_ro.parquet",
    out_folder = "data/intermediate/weights",
    out_file = "componentes_ro.parquet"
  )

inp_folder <- config$inp_folder
out_folder <- config$out_folder
inp_file <- config$inp_file
out_file <- config$out_file


# =============================================================================
# 1. DATOS
# =============================================================================

receptor_donante <-
  arrow::read_parquet(
    file.path(
      inp_folder,
      inp_file
    )
  )


# =============================================================================
# 2. PARAMETROS
# =============================================================================
componentes <- c(1:5, 7, 10:11)

vars_sel <- c(
  "id_num",
  "cadena_larga_r",
  "rol_r",
  "categoria_r",
  "tamano_r",
  "grupo_r",
  "sexo_r",
  "ano_r",
  "mes_r",
  "c1_r",
  "c2_r",
  "c3_r",
  "c4_r",
  "c5_r",
  "c7_r",
  "c10_r",
  "c11_r",
  "ro_r",
  "ro_imp_r",
  "ro_es_imp_r",
  "rol_d",
  "categoria_d",
  "tamano_d",
  "grupo_d",
  "sexo_d",
  "ano_d",
  "mes_d",
  "lag_d",
  "lag_abs_d"
)

nombres_c <- glue::glue("c{componentes}_d")
nombres_w <- glue::glue("w{componentes}_d")
nombres_i <- glue::glue("c{componentes}_im")


# =============================================================================
# 3. FUNCION OPTIMIZADA PARA CALCULAR PONDERADORES
# =============================================================================
#
# La función original recibía un id y volvía a filtrar tabla_c:
#
#   filter(id_num == id)
#
# Esto se ejecutaba una vez por cada receptor.
#
# La versión siguiente procesa toda tabla_c de una vez.
# =============================================================================

gen_ponderadores <- function(base) {
  if (nrow(base) == 0L) {
    return(tibble())
  }

  validar <- c(
    "id_num",
    "cadena_larga_r",
    "key",
    "c1_d",
    "c2_d",
    "c3_d",
    "c4_d",
    "c5_d",
    "c7_d",
    "c10_d",
    "c11_d",
    "ro_d"
  )

  faltantes <- setdiff(validar, names(base))

  if (length(faltantes) > 0L) {
    stop(
      sprintf(
        "Faltan columnas: %s",
        paste(faltantes, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  # ---------------------------------------------------------------------------
  # key_n1 / key_n2
  # ---------------------------------------------------------------------------
  #
  # En arrastre se selecciona un único donante. Por tanto, se calculan los
  # pesos de cada fila y posteriormente se conserva la primera fila por
  # id_num + cadena_larga_r.
  #
  ponderadores_arrastre <-
    base |>
    filter(key %in% c("key_n1", "key_n2")) |>
    mutate(
      across(
        all_of(nombres_c),
        ~ .x / ro_d,
        .names = "tmp_{.col}"
      )
    ) |>
    mutate(
      wro_d = rowSums(
        pick(starts_with("tmp_")),
        na.rm = TRUE
      )
    ) |>
    select(
      id_num,
      cadena_larga_r,
      key,
      all_of(nombres_c),
      ro_d,
      starts_with("tmp_"),
      wro_d
    ) |>
    distinct(
      id_num,
      cadena_larga_r,
      .keep_all = TRUE
    )

  names(ponderadores_arrastre)[
    match(
      paste0("tmp_", nombres_c),
      names(ponderadores_arrastre)
    )
  ] <- nombres_w

  # ---------------------------------------------------------------------------
  # key_n3 / key_n4
  # ---------------------------------------------------------------------------
  #
  # Hot-deck: se agregan todos los donantes disponibles del estrato.
  # Esto reemplaza el summarise() repetido receptor por receptor.
  #
  ponderadores_hotdeck <-
    base |>
    filter(key %in% c("key_n3", "key_n4")) |>
    group_by(
      id_num,
      cadena_larga_r,
      key
    ) |>
    summarise(
      across(
        all_of(nombres_c),
        ~ sum(.x, na.rm = TRUE)
      ),
      ro_d = sum(ro_d, na.rm = TRUE),
      .groups = "drop"
    ) |>
    mutate(
      across(
        all_of(nombres_c),
        ~ .x / ro_d,
        .names = "tmp_{.col}"
      )
    ) |>
    mutate(
      wro_d = rowSums(
        pick(starts_with("tmp_")),
        na.rm = TRUE
      )
    )

  names(ponderadores_hotdeck)[
    match(
      paste0("tmp_", nombres_c),
      names(ponderadores_hotdeck)
    )
  ] <- nombres_w

  bind_rows(
    ponderadores_arrastre |>
      select(
        id_num,
        cadena_larga_r,
        key,
        all_of(nombres_w),
        ro_d,
        wro_d
      ),
    ponderadores_hotdeck |>
      select(
        id_num,
        cadena_larga_r,
        key,
        all_of(nombres_w),
        ro_d,
        wro_d
      )
  )
}


# =============================================================================
# 4. FUNCION PARA PROCESAR UN PERIODO
# =============================================================================

procesar_tabla_componentes <- function(tabla_c) {
  if (nrow(tabla_c) == 0L) {
    return(tibble())
  }

  # ---------------------------------------------------------------------------
  # Ponderadores: UNA sola llamada sobre toda la tabla.
  # ---------------------------------------------------------------------------

  pesos_donantes <-
    gen_ponderadores(tabla_c)

  # ---------------------------------------------------------------------------
  # Información del receptor.
  # ---------------------------------------------------------------------------

  receptor_peso_donantes <-
    tabla_c |>
    select(all_of(vars_sel)) |>
    distinct(
      id_num,
      cadena_larga_r,
      .keep_all = TRUE
    ) |>
    left_join(
      pesos_donantes,
      by = c("id_num", "cadena_larga_r")
    )

  # ---------------------------------------------------------------------------
  # Componentes imputados.
  # ---------------------------------------------------------------------------

  receptor_peso_donantes <-
    receptor_peso_donantes |>
    mutate(
      across(
        all_of(nombres_w),
        ~ ro_imp_r * .x,
        .names = "tmp_{.col}"
      )
    )

  names(receptor_peso_donantes)[
    match(
      paste0("tmp_", nombres_w),
      names(receptor_peso_donantes)
    )
  ] <- nombres_i

  # ---------------------------------------------------------------------------
  # V2: Si el RO del donante es cero, reemplazar los componentes
  # imputados faltantes (NA o NaN) por cero.
  # Se conserva cualquier otro valor y la logica posterior de redondeo/residuo.
  # ---------------------------------------------------------------------------

  receptor_peso_donantes <-
    receptor_peso_donantes |>
    mutate(
      across(
        all_of(nombres_i),
        ~ if_else(!is.na(ro_d) & ro_d == 0 & is.na(.x), 0, .x)
      )
    )

  # ---------------------------------------------------------------------------
  # Regla c_im < 2 -> 0
  # ---------------------------------------------------------------------------

  receptor_peso_donantes <-
    receptor_peso_donantes |>
    mutate(
      across(
        all_of(nombres_i),
        ~ ifelse(.x < 2, 0, .x)
      )
    )

  # ---------------------------------------------------------------------------
  # Redondeo.
  # ---------------------------------------------------------------------------

  receptor_peso_donantes <-
    receptor_peso_donantes |>
    mutate(
      across(
        all_of(nombres_i),
        ~ ifelse(.x == 0, 0, floor(.x + 0.5))
      )
    )

  # ---------------------------------------------------------------------------
  # Residuo y validacion final.
  # ---------------------------------------------------------------------------

  receptor_peso_donantes <-
    receptor_peso_donantes |>
    mutate(
      residuo = ro_imp_r -
        rowSums(
          pick(all_of(nombres_i)),
          na.rm = TRUE
        ),

      c1_im = c1_im + residuo,

      residuo_f = ro_imp_r -
        rowSums(
          pick(all_of(nombres_i)),
          na.rm = TRUE
        )
    )

  receptor_peso_donantes
}


# =============================================================================
# 5. EJECUCION
# =============================================================================

ini <- Sys.time()

receptores_peso_donantes <-
  vector(
    "list",
    length(receptor_donante$tabla_c)
  )

for (i in seq_along(receptor_donante$tabla_c)) {
  tabla_c <-
    receptor_donante$tabla_c[[i]]

  receptores_peso_donantes[[i]] <-
    procesar_tabla_componentes(tabla_c)
}


# =============================================================================
# 6. ALMACENAR
# =============================================================================

receptor_donante_v3 <-
  receptor_donante |>
  select(ano, mes)

rm(receptor_donante)

receptor_donante_v3 <-
  receptor_donante_v3 |>
  mutate(
    receptor_donante = receptores_peso_donantes,
    index = "ro"
  )

# =============================================================================
# 7. EXPORTAR
# =============================================================================

dir.create(
  out_folder,
  recursive = TRUE,
  showWarnings = FALSE
)

arrow::write_parquet(
  receptor_donante_v3,
  file.path(out_folder, out_file)
)

message("El script 2 Motor_componentes_v2_ro se ejecutó correctamente.")

message(paste(
  "Archivo receptor_donante_v3 exportado a: ",
  out_folder,
  out_file,
  ".parquet",
  sep = ""
))

fin <- Sys.time()
fin - ini
