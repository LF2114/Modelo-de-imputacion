#-------------------------------------
# Nombre: Luis Felipe
# Fecha: 011026
#-------------------------------------
# Objetivo: actualizar la base histórica con la base actual.
# base_actual : base3 correspondiente a la coyuntura actual.
# base_hist: base5 correspondiente a la coyuntura anterior.
#-------------------------------------

library(dplyr)
library(tidyr)
library(purrr)
library(glue)

rm(list = ls())
usuario <- Sys.info()["user"]
options(scipen = 999)
gc()

source("R/100 funciones.R")


# =====================================================================
#                         INSTRUCCIONES
# =====================================================================
# base_actual: base v3 de la coyuntura actual. Actualizar cada coyuntura.
# base_hist  : base v5 de la coyuntura anterior. Actualizar cada coyuntura.

# 1 El script elimina de la base histórica el último mes.
# 2 Conserva los dos últimos meses de la base actual y une ambas bases.
# 3 Finalmente, valida la estructura y exporta la base consolidada como base4.

# En resumen:
# de la base actual se conservan los 2 últimos meses.
# de la base histórica se elimina el mes más reciente para evitar duplicados.
# La primera coyuntura no requiere actualización histórica.
# En la transición inicial puede utilizarse una base histórica v3.
# En el flujo regular se utiliza la base histórica v5 de la coyuntura anterior.
# ---------------------------------------------------------------------

#' Definir parametros -------------------------------------------------
config <-
  tibble::tibble(
    actual_date = "2025_01", #actualizar
    hist_date = "2024_12", #actualizar
    inp_folder_act = "data/intermediate/base3",
    inp_file_act = "base_ejemplo_2025_01_v3.parquet", #actualizar
    inp_folder_hist = "data/intermediate/base5",
    inp_file_hist = "base_ejemplo_2024_12_v5.parquet", #actualizar
    out_folder = "data/intermediate/base4",
    out_file = "base_ejemplo_2025_01_v4.parquet", #actualizar
    hist_es_v5 = TRUE
  )

#actual
actual_date <- config$actual_date |> print()
inp_folder_act <- config$inp_folder_act |> print()
inp_file_act <- config$inp_file_act |> print()

#historica
hist_date <- config$hist_date |> print()
inp_folder_hist <- config$inp_folder_hist |> print()
inp_file_hist <- config$inp_file_hist |> print()

#output
out_folder <- config$out_folder |> print()
out_file <- config$out_file |> print()

# ---------------------------------------------------------------------
#'1 ----------------- Cargar bases ------------------------------------
# ---------------------------------------------------------------------
# En el flujo regular se utiliza la base histórica v5.
base_actual <-
  arrow::read_parquet(file.path(inp_folder_act, inp_file_act))

base_hist <-
  arrow::read_parquet(file.path(inp_folder_hist, inp_file_hist))

#names(base_actual)
#names(base_hist)
# ---------------------------------------------------------------------
#'2 ----------------- Ajustar bases -----------------------------------
# ---------------------------------------------------------------------

# Ajustar nombres de base actual para que coincidan con Base histórica
# Base histórica se deben eliminar las variables nt, he, ht que no estan en base actual

if (config$hist_es_v5) {
  base_actual <- selecc_variables(base_actual)

  base_hist <-
    base_hist |>
    select(-c(nt, he, ht))

  all(names(base_actual) == names(base_hist)) #TRUE
}


# ---------------------------------------------------------------------
#'3 ----------------- Arreglar bases ----------------------------------
#' base actual conserva solo los 2 últimos meses ----
#' base histórica elimina el último mes ----
# ---------------------------------------------------------------------

{
  # 3.1 para base actual, conservar solo los 2 últimos meses
  ultimos_2_meses <-
    base_actual |>
    distinct(ano, mes) |>
    arrange(desc(ano), desc(mes)) |>
    slice(1:2) |>
    print()

  base_actual <-
    base_actual |>
    semi_join(ultimos_2_meses, by = c("ano", "mes"))

  # 3.2 para base histórica, eliminar el último mes para evitar duplicados
  periodo <-
    base_hist |>
    distinct(ano, mes) |>
    arrange(desc(ano), desc(mes)) |>
    slice(1) |>
    print()

  base_hist <-
    base_hist |>
    filter(!(ano == periodo$ano & mes == periodo$mes))
}

# ---------------------------------------------------------------------
#'4 ----------------- Revisar bases -----------------------------------
# ---------------------------------------------------------------------
{
  gen_nroles(base_actual) |> print(n = 100)
  gen_nroles(base_hist) |> print(n = 100)
  #all(names(base_hist) == names(base_actual)) #TRUE
}


# ---------------------------------------------------------------------
#'5 ----------------- Unir bases y revisar ---------------------------
# Unión de base historica y base actual
# ---------------------------------------------------------------------

base <- bind_rows(base_hist, base_actual)

{
  gen_nroles(base) |> print(n = 100)

  # Periodos presentes en base
  periodos_base <-
    base |>
    distinct(ano, mes)
  val_periodos <-
    anti_join(
      ultimos_2_meses,
      periodos_base,
      by = c("ano", "mes")
    )

  if (nrow(val_periodos) == 0) {
    message("✓ Validación correcta: la base contiene los 2 últimos períodos.")
  } else {
    message("✗ Revisar: la base no contiene los 2 últimos períodos.")
  }
}

rm(base_actual, base_hist)


#'6 Exportar ----------------------------------------------------------
dir.create(out_folder, recursive = TRUE, showWarnings = FALSE)
arrow::write_parquet(base, file.path(out_folder, out_file))

message("El script 5 Gen_base4 se ejecutó correctamente.")
