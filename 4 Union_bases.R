#-------------------------------------
# Nombre: Luis Felipe
# Fecha: 250826
#-------------------------------------
# Objetivo: unir base_rd con base_sgoe
# base_rds: casos con receptor donante
# base final del proceso: base_conrds
# recalculo del ro con componentes imp: ro = ro_imp
# para identificar casos imputados revisar ro_es_imp
#-------------------------------------

#librarys
{
  library(dplyr)
  library(tidyverse)
  library(magrittr)
  library(rlang)
  library(lubridate)
  library(tidyr)
  library(purrr)
  library(openxlsx)
  library(readxl)
  library(janitor)
  library(glue)
  library(sqldf)
  library(ggplot2)
  library(here)
}

rm(list = ls())
usuario <- Sys.info()["user"]
options(scipen = 999)
gc()

#1 carga bases --------------------------------------------------------------
# Cargar `base` y `bases_rd` desde el entorno seguro antes de ejecutar este
# bloque. No se incluyen rutas ni nombres de archivos en el repositorio.


#2 extraer receptor donante -------------------------------------------
rds <- list()
for (i in seq_along(bases_rd)) {
  rd <- list()
  for (j in seq_along(bases_rd[[i]]$receptor_donante)) {
    rd[[j]] <-
      bases_rd[[i]]$receptor_donante[[j]] |>
      group_by(cadena_larga_r) |>
      slice(1) |> #elige la fila 1 de cada id_num/key
      ungroup()
  }
  rds[[i]] <- bind_rows(rd)
}
rds <- bind_rows(rds)
#names(rds)

#prueba id unico:
rds |>
  count(cadena_larga_r, key, ano_r, mes_r) |>
  filter(n > 1) # 0bien!
rds |>
  filter(residuo_f != 0) # 0bien!

#eliminar bases_rd para quitar peso a la sesion
rm(bases_rd)


#3 base sgoe -------------------------------------------------------------------
#crear cadena larga (id) para anexar receptores imputados
base %<>%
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
#names(base)

#prueba id unico:
base |>
  count(cadena_larga) |>
  filter(n > 1) # 0bien!


#4 agregar casos imputados a la base ------------------------------------------
base_conrds <-
  rows_update(
    base,
    rds |>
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

#5 recalcular ro --------------------------------------------------------------
gen_ro <- function(base) {
  base <-
    base |>
    mutate(
      ro = rowSums(
        pick(c1:c11),
        na.rm = TRUE
      )
    )
}
base_conrds <-
  gen_ro(base = base_conrds)

#verificar: ro == ro_imp:
all(
  base_conrds |>
    #filter(!is.na(ro_imp)) |>
    pull(ro) ==
    base_conrds |>
      #  filter(!is.na(ro_imp)) |>
      pull(ro_imp)
)
#filtro para extraer NA de ro_imp y hacer la comparacion
#TRUE bien!

#5 export --------------------------------------------------------------------
# Guardar `base_conrds` y `rds` en los destinos seguros definidos para la
# corrida.
