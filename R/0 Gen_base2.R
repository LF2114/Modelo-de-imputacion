#-------------------------------------
# Nombre: Luis Felipe
# Fecha: 270826
#-------------------------------------
# Objetivo:
# generar bases ro, cl y general para imputación
#-------------------------------------

#install.packages("arrow")

{
  library(dplyr)
  library(tidyverse)
  library(rlang)
  library(tidyr)
  library(purrr)
  library(arrow)
}

rm(list = ls())
usuario <- Sys.info()["user"]
options(scipen = 999)
gc()

source("R/100 funciones.R")


# =====================================================================
#                           INSTRUCCIONES
# =====================================================================
# date       : fecha de la coyuntura. Actualizar cada coyuntura.
# inp_folder : carpeta de entrada de la base consolidada.
# inp_file   : base consolidada de entrada. Actualizar cada coyuntura.
# out_folder : carpeta de salida de las bases procesadas. Actualizar cada coyuntura.
# ---------------------------------------------------------------------

# Definir parametros --------------------------------------------------
config <-
  tibble(
    date = "2025_01", #actualizar
    inp_folder = "data/input",
    inp_file = "base_ejemplo_2025_01.parquet", #actualizar
    out_folder = "data/intermediate/base2/2025_01" #actualizar
  )

date <- config$date |> print()
inp_file <- config$inp_file |> print()
inp_folder <- config$inp_folder |> print()
out_folder <- config$out_folder |> print()


# 1. BASE -------------------------------------------------------------
base <-
  arrow::read_parquet(
    file.path(inp_folder, inp_file)
  ) |>
  gen_arreglos()

gen_nroles(base) |>
  print(n = 100)

# =====================================================================
# 2. RO dejar solo los componentes de ro y variables necesarias -------
# =====================================================================
vars_ro <- exprs(
  rol,
  categoria,
  tamano,
  grupo,
  sexo,
  ano,
  mes,
  c1,
  c2,
  c3,
  c4,
  c5,
  c7,
  c10,
  c11,
  ro,
  ro_imp,
  ro_es_imp,
  id_temporal
)
base_ro <-
  base |>
  select(!!!vars_ro)

#' generar variable patron componentes
num_ro <- c(1:5, 7, 10:11)
componentes_ro <- glue::glue("c{num_ro}")
base_ro <-
  gen_patron_gen(
    base_ro,
    componentes_ro
  )


# =====================================================================
# 3. CL dejar solo los componentes de cl y variables necesarias -------
# =====================================================================
vars_cl <- exprs(
  rol,
  categoria,
  tamano,
  grupo,
  sexo,
  ano,
  mes,
  c6,
  c8,
  c12,
  c13,
  c14,
  c16,
  ro,
  ro_imp,
  ro_es_imp,
  cl,
  cl_imp,
  cl_es_imp,
  og_imp,
  id_temporal
)
base_cl <-
  base |>
  select(!!!vars_cl)

#' generar variable patron componentes
num_cl <- c(8, 12:14, 16)
componentes_cl <- glue::glue("c{num_cl}")

base_cl <-
  gen_patron_gen(
    base_cl,
    componentes_cl
  )

#' generar variables og
base_cl <-
  gen_calculos(base_cl) |>
  relocate(c("og", "og_imp", "og_es_imp"), .after = "c16")


# 4. Revisión de bases ------------------------------------------------

validar_vars(base_ro, vars_ro, "RO")
validar_vars(base_cl, vars_cl, "CL")


# =====================================================================
# 5. Preparar base total para unión con receptores imputados ----------
# Esta base se utilizará con la ejecución script 4 Union_bases.R
# =====================================================================

#'5.1 crear cadena larga (id) para anexar receptores imputados
base <- gen_cadenalarga(base)

#' prueba id unico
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


# 6. Creación de folder de salida --------------------------------------
dir.create(
  out_folder,
  recursive = TRUE,
  showWarnings = FALSE
)

# 7. Export ------------------------------------------------------------
arrow::write_parquet(
  base,
  paste0(out_folder, "/base_ejemplo_", date, "_v2.parquet")
)

arrow::write_parquet(
  base_cl,
  paste0(out_folder, "/base_ejemplo_", date, "_v2_cl.parquet")
)

arrow::write_parquet(
  base_ro,
  paste0(out_folder, "/base_ejemplo_", date, "_v2_ro.parquet")
)

message("El script 0 Consistencias se ejecutó correctamente.")
