#-------------------------------------
# Nombre: Luis Felipe
# Fecha: 091026
#-------------------------------------
# Objetivo:
# De la base de microdatos:
# 1 se deben traer las variables he,ht,nt para ingresar a calculo de incidencias y
# 2 para validar la base versión 4. Si la validación se aprueba, la base se actualiza a base_v5.
# 3 Para que la validación se apruebe, los objetos comparación 1 y comparación 2 deben ser iguales
# a TRUE y 0 respectivamente.

# La base de microdatos corresponde a la coyuntura actual.
# ------------------------------------

library(dplyr)
library(tidyr)
library(purrr)
library(glue)

rm(list = ls())
usuario <- Sys.info()["user"]
options(scipen = 999)
gc()

source("R/100 funciones.R")

#' Definir parametros -------------------------------------------------
config <-
  tibble::tibble(
    date = "2025_01", #actualizar
    inp_folder = "data/intermediate/base4",
    inp_file = "base_ejemplo_2025_01_v4.parquet", #actualizar
    inp_folder_bmic = "data/input/microdata", #actualizar
    inp_file_bmic = "microdatos_ejemplo.parquet", #actualizar
    out_folder = "data/intermediate/base5",
    out_file = "base_ejemplo_2025_01_v5.parquet", #actualizar
    ajuste_inicial = FALSE
  )

#inp base
date <- config$date |> print()
inp_folder <- config$inp_folder |> print()
inp_file <- config$inp_file |> print()

#inp bmic
inp_folder_bmic <- config$inp_folder_bmic |> print()
inp_file_bmic <- config$inp_file_bmic |> print()

#out
out_folder <- config$out_folder |> print()
out_file <- config$out_file |> print()


#'1 Cargar base_v4 ----------------------------------------------------
base <-
  arrow::read_parquet(file.path(inp_folder, inp_file))


#'2 Cargar base microdatos --------------------------------------------
base_microdatos <-
  arrow::read_parquet(
    file.path(inp_folder_bmic, inp_file_bmic)
  )


#'3 Traer las variables de horas trabajo he,ht,nt ---------------------
base_microdatos <- gen_cadenalarga(base_microdatos)
base <-
  base |>
  left_join(
    base_microdatos |> select(cadena_larga, he, ht, nt),
    by = "cadena_larga"
  )

#'4 Seleccionar solo variables que estan en base_microdatos -----------
# Este ajuste aplica solo a las coyunturas iniciales.
if (config$ajuste_inicial) {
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
      nt,
      ho = ho_imp,
      he,
      ht,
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

all(names(base_microdatos) %in% names(base)) #TRUE


#'5 Validar base ------------------------------------------------------
base_join <-
  base_microdatos |>
  inner_join(
    base,
    by = "cadena_larga",
    suffix = c("_bmic", "_besp")
  )

variables <- intersect(
  names(base_microdatos),
  names(base)
)

comparacion1 <-
  tibble(
    variable = variables,
    iguales = sapply(
      variables,
      function(x) {
        identical(
          base_join[[paste0(x, "_bmic")]],
          base_join[[paste0(x, "_besp")]]
        )
      }
    ),
    n_diferencias = sapply(
      variables,
      function(x) {
        sum(
          base_join[[paste0(x, "_bmic")]] != base_join[[paste0(x, "_besp")]],
          na.rm = TRUE
        )
      }
    )
  )

comparacion2 <- tibble(
  variable = variables,
  n_diferencias = sapply(variables, function(x) {
    a <- base_join[[paste0(x, "_bmic")]]
    b <- base_join[[paste0(x, "_besp")]]

    sum(
      xor(is.na(a), is.na(b)) |
        (!is.na(a) & !is.na(b) & a != b)
    )
  })
) |>
  mutate(iguales = n_diferencias == 0, .after = variable)

print(comparacion1, n = 1000)
print(comparacion2, n = 1000)


#'6 Export ------------------------------------------------------------
dir.create(out_folder, recursive = TRUE, showWarnings = FALSE)
arrow::write_parquet(
  base,
  file.path(out_folder, out_file)
)

message("El script 5 Gen_base5.R  se ejecutó correctamente.")
