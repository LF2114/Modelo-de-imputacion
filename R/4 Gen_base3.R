#-------------------------------------
# Nombre: Luis Felipe
# Fecha: 100926
#-------------------------------------
# Objetivo: integrar los componentes imputados de RO y CL en base2.
# Inputs: base2 + bases receptor-donante RO y CL.
#-------------------------------------

library(dplyr)
library(tidyr)
library(purrr)
library(glue)
library(tibble)

rm(list = ls())
usuario <- Sys.info()["user"]
options(scipen = 999)
gc()

source("R/100 funciones.R")


# =====================================================================
#                           INSTRUCCIONES
# =====================================================================

# inp_folder : carpeta de entrada de la base v2.
# out_folder : carpeta de salida de la base v3.
# out_file   : período de referencia de la base final. Actualizar cada coyuntura.
#
# El script carga y valida las bases receptor-donante de RO y CL, actualiza
# sus componentes imputados en la base v2 y recalcula ro y og.
# Finalmente, valida los resultados y exporta la base v3.
# ---------------------------------------------------------------------

# Definir parametros ------------------------------------------------
config <-
  tibble::tibble(
    date = "2025_01", #actualizar
    inp_folder1 = "data/intermediate/base2/2025_01", #actualizar
    inp_file1 = "base_ejemplo_2025_01_v2.parquet", #actualizar
    inp_folder2 = "data/intermediate/weights",
    inp_file2 = "componentes_ro.parquet",
    inp_file3 = "componentes_cl.parquet",
    out_folder = "data/intermediate/base3",
    out_file = "base_ejemplo_2025_01_v3.parquet" #actualizar
  )

#base
date <- config$date |> print()
inp_folder1 <- config$inp_folder1 |> print()
inp_file1 <- config$inp_file1 |> print()

#ro_imp/cl_imp
inp_folder2 <- config$inp_folder2 |> print()
inp_file2 <- config$inp_file2 |> print()
inp_file3 <- config$inp_file3 |> print()

#out
out_folder <- config$out_folder |> print()
out_file <- config$out_file |> print()

#--------------------------------------------------------------------
#1 ------------ Cargar receptor donante RO y revisión ---------------
#--------------------------------------------------------------------
rds_ro <-
  arrow::read_parquet(
    file.path(inp_folder2, inp_file2)
  ) |>
  extraer_receptores()


#' revision id unico
val_id_ro <-
  rds_ro |>
  group_by(cadena_larga_r, ano_r, mes_r) |>
  summarise(
    n = n(),
    .groups = "drop"
  ) |>
  filter(n > 1) #0 bien, id unico

if (nrow(val_id_ro) == 0) {
  message(
    "✓ Validación correcta: no existen identificadores duplicados en rds_ro."
  )
} else {
  message("✗ Revisar: existen identificadores duplicados en rds_ro.")
}


#' revision residuo_f
val_residuo_ro <-
  rds_ro |>
  filter(residuo_f != 0) #0 bien

if (nrow(val_residuo_ro) == 0) {
  message(
    "✓ Validación correcta: residuo_f = 0 para todos los registros en rds_ro."
  )
} else {
  message(
    "✗ Revisar: se encontraron ",
    nrow(val_residuo_ro),
    " registros con residuo_f distinto de 0."
  )
}

#--------------------------------------------------------------------
#2 ------------ Cargar receptor donante CL y revisión ---------------
#--------------------------------------------------------------------
rds_cl <-
  arrow::read_parquet(
    file.path(inp_folder2, inp_file3)
  ) |>
  extraer_receptores()

#' revision id unico
val_id_cl <-
  rds_cl |>
  group_by(cadena_larga_r, ano_r, mes_r) |>
  summarise(
    n = n(),
    .groups = "drop"
  ) |>
  filter(n > 1) #0 bien, id unico

if (nrow(val_id_cl) == 0) {
  message(
    "✓ Validación correcta: no existen identificadores duplicados en rds_cl."
  )
} else {
  message("✗ Revisar: existen identificadores duplicados en rds_cl.")
}

#' revision residuo_f
val_residuo_cl <-
  rds_cl |>
  filter(residuo_f != 0) #0 bien

if (nrow(val_residuo_cl) == 0) {
  message(
    "✓ Validación correcta: residuo_f = 0 para todos los registros en rds_cl."
  )
} else {
  message(
    "✗ Revisar: se encontraron ",
    nrow(val_residuo_cl),
    " registros con residuo_f distinto de 0."
  )
}


#--------------------------------------------------------------------
#3 ------------ Cargar BASE 2 ---------------------------------------
#--------------------------------------------------------------------
base <- arrow::read_parquet(file.path(inp_folder1, inp_file1))

# prueba id unico
val_id <-
  base |>
  group_by(cadena_larga, ano, mes) |>
  summarise(
    n = n(),
    .groups = "drop"
  ) |>
  filter(n > 1) # 0 bien! id unico

if (nrow(val_id) == 0) {
  message("✓ Validación correcta: no existen identificadores duplicados.")
} else {
  message("✗ Revisar: existen identificadores duplicados.")
}


# ===================================================================
#4 --------- UNION BASE2 CON RECEPTORES RO IMPUTADO ---------
# ===================================================================

base_v3 <-
  rows_update(
    base,
    rds_ro |>
      select(cadena_larga_r, c1_im:c11_im) |>
      rename(
        cadena_larga = cadena_larga_r
      ) |>
      rename_with(
        ~ sub("_im$", "", .x),
        ends_with("_im")
      ),
    by = "cadena_larga"
  )

num_ro <- c(1:5, 7, 10:11)
componentes_ro <- glue::glue("c{num_ro}")
base_v3 <-
  gen_suma_var(
    base = base_v3,
    componentes = componentes_ro,
    var = "ro"
  )

#' verificar que ro == ro_imp:
val_ro <-
  all(
    base_v3 |>
      pull(ro) ==
      base_v3 |>
        pull(ro_imp)
  )
if (val_ro == TRUE) {
  message(
    "✓ Validación correcta: ro = ro_imp para todos los registros de base_v3."
  )
} else {
  message(
    "✗ Validación incorrecta: ro != ro_imp para todos los registros de base_v3."
  )
}

# ===================================================================
#5 --------- UNION BASE2 CON RECEPTORES CL IMPUTADO ---------
# ===================================================================

base_v3 <-
  rows_update(
    base_v3,
    rds_cl |>
      select(cadena_larga_r, c8_im:c16_im) |>
      rename(
        cadena_larga = cadena_larga_r
      ) |>
      rename_with(
        ~ sub("_im$", "", .x),
        ends_with("_im")
      ),
    by = "cadena_larga"
  )

num_cl <- c(8, 12:14, 16)
componentes_cl <- glue::glue("c{num_cl}")
base_v3 <-
  gen_suma_var(
    base = base_v3,
    componentes = componentes_cl,
    var = "og"
  )

#verificar: og == og_imp:
val_og <-
  all(
    base_v3 |>
      pull(og) ==
      base_v3 |>
        pull(og_imp)
  ) #TRUE bien!
if (val_og == TRUE) {
  message(
    "✓ Validación correcta: og = og_imp para todos los registros de base_v3."
  )
} else {
  message(
    "✗ Validación incorrecta: og != og_imp para todos los registros de base_v3."
  )
}

# ===================================================================
#6 --------- COMPARAR BASES ---------------------------------
# ===================================================================

gen_result(
  base1 = base,
  base2 = base_v3
)
#deben ser iguales todas las variables, excepto las que se actualizaron con los receptores imputados (ro, og, c1:c16)

#7 Export -----------------------------------------------------------

dir.create(
  out_folder,
  recursive = TRUE,
  showWarnings = FALSE
)

arrow::write_parquet(
  base_v3,
  file.path(out_folder, out_file)
)

message("El script 4 Gen_base3 se ejecutó correctamente.")
