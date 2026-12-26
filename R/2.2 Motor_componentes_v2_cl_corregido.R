#-------------------------------------
# Nombre: Luis Felipe
# Fecha: 310826
#-------------------------------------
# Objetivo: estimar ponderadores

# br_fel: tabla_correspondencia
# calcular pesos relativos componentes del og del donante w_d = c_di / og
# calcular componentes (ci*) del receptor con los pesos relativos del donante
# calcular los residuos y sumarlos al componente de mayor valor
# residuo_final: eg* - Sum ci* = 0
#-------------------------------------

# tratamiento del residuo:
# el residuo siempre se suma al c16, siempre que c16 > 0.
# si todos los componentes son iguales, c16 = residuo + c16
# si hay 2 componentes con igual ponderador, si uno de ellos es c12, entonces residuo se suma a c12
#-------------------------------------

#install.packages("matrixStats")

library(dplyr)
library(tidyr)
library(purrr)
library(glue)
library(matrixStats)

rm(list = ls())
usuario <- Sys.info()["user"]
options(scipen = 999)
gc()


# Definir parametros ----------------------------------------------------------

config <-
  tibble(
    inp_folder = "data/intermediate/donors",
    inp_file = "donantes_cl.parquet",
    out_folder = "data/intermediate/weights",
    out_file = "componentes_cl.parquet"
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


#2 funciones ---------------------------------------------------------------
# Calcular pesos relativos de TODOS los receptores de una tabla de una vez.
# La version original ejecutaba esta funcion una vez por cada id_num mediante
# map_dfr(), volviendo a recorrer tabla_c repetidamente.
gen_ponderadores <- function(base) {
  nombres_w <- glue::glue("w{componentes}_d")
  nombres_c <- glue::glue("c{componentes}_d")

  # -----------------------------------------------------------------------
  # key_n1 / key_n2: arrastre
  # -----------------------------------------------------------------------

  arrastre <-
    base |>
    filter(key %in% c("key_n1", "key_n2")) |>
    select(
      id_num,
      cadena_larga_r,
      key,
      all_of(nombres_c),
      og_d
    ) |>
    mutate(
      across(
        all_of(nombres_c),
        ~ .x / og_d,
        .names = "tmp_{.col}"
      )
    ) |>
    mutate(
      wog_d = rowSums(
        pick(starts_with("tmp_")),
        na.rm = TRUE
      )
    ) |>
    distinct(
      id_num,
      cadena_larga_r,
      .keep_all = TRUE
    ) |>
    select(
      id_num,
      cadena_larga_r,
      key,
      starts_with("tmp_"),
      wog_d,
      og_d
    )

  names(arrastre)[
    names(arrastre) %in% paste0("tmp_", nombres_c)
  ] <-
    nombres_w

  # -----------------------------------------------------------------------
  # key_n3 / key_n4: hot-deck
  # -----------------------------------------------------------------------

  hotdeck <-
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
        function(x) sum(x, na.rm = TRUE)
      ),
      og_d = sum(og_d, na.rm = TRUE),
      .groups = "drop"
    ) |>
    mutate(
      across(
        all_of(nombres_c),
        ~ .x / og_d,
        .names = "tmp_{.col}"
      )
    ) |>
    mutate(
      wog_d = rowSums(
        pick(starts_with("tmp_")),
        na.rm = TRUE
      )
    ) |>
    select(
      id_num,
      cadena_larga_r,
      key,
      starts_with("tmp_"),
      wog_d,
      og_d
    )

  names(hotdeck)[
    names(hotdeck) %in% paste0("tmp_", nombres_c)
  ] <-
    nombres_w

  bind_rows(
    arrastre,
    hotdeck
  )
}

#3 ejecutar un for para calculo funcion gen_ponderadores -------------------
#Parametros:
componentes <- c(8, 12:14, 16)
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
  "c6_r",
  "c8_r",
  "c12_r",
  "c13_r",
  "c14_r",
  "c16_r",
  "og_r",
  "og_imp_r",
  "og_es_imp_r",
  "ro_r",
  "ro_imp_r",
  "ro_es_imp_r",
  "cl_r",
  "cl_imp_r",
  "cl_es_imp_r",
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
nombres_i <- glue::glue("c{componentes}_im")
receptores_peso_donantes <- vector("list", nrow(receptor_donante))

ini <- Sys.time()
#i <- 1
for (i in seq_len(nrow(receptor_donante))) {
  tabla_c <- receptor_donante$tabla_c[[i]]
  # Calculo vectorizado: todos los id_num de tabla_c en una sola operacion.
  pesos_donantes <-
    gen_ponderadores(
      base = tabla_c
    )

  receptor_peso_donantes <-
    tabla_c |>
    select(all_of(vars_sel)) |>
    left_join(
      pesos_donantes,
      by = c("id_num", "cadena_larga_r")
    )

  #4 agregar componentes imputado ci*, residuo y residuo_final ------------------
  #calcular componentes (ci*) del receptor con los pesos relativos del donante
  #agregar diferencia eg_imp y sum(ci*)
  nombres_max_i <- c(
    "c12_im",
    "c8_im",
    "c13_im",
    "c14_im",
    "c16_im"
  )

  receptor_peso_donantes <-
    receptor_peso_donantes |>
    mutate(
      across(
        w8_d:w16_d,
        ~ og_imp_r * .x,
        .names = "{nombres_i}" #crear ci_imputado (ci_im)
      )
    ) |>
    # Correccion v2: si og_d = 0 y el componente imputado es NA/NaN,
    # asignar 0 antes de aplicar umbral, redondeo y ajuste residual.
    mutate(
      across(
        all_of(nombres_i),
        ~ if_else(!is.na(og_d) & og_d == 0 & is.na(.x), 0, .x)
      )
    ) |>
    #agregar condicion: c_im < 2 = 0:
    mutate(
      across(
        all_of(nombres_i),
        ~ ifelse(.x < 2, 0, .x)
      )
    ) |>
    #redondeo con floor a los c_im != 0
    mutate(
      across(
        all_of(nombres_i),
        ~ ifelse(.x == 0, 0, floor(.x + 0.5)) #redondeo por floor(value_prov + 0.5) / redondeo por exceso: ceiling()
      )
    ) |>
    #generar residuo:
    mutate(
      residuo = og_imp_r -
        rowSums(
          pick(all_of(nombres_i)), #calculo residuo de redondeo
          na.rm = TRUE
        ),

      variable_max = nombres_max_i[
        max.col(
          as.matrix(pick(all_of(nombres_max_i))),
          ties.method = "first" #toma el 1ro,
        )
      ],
      #compara si los cx_im son iguales
      todos_iguales = matrixStats::rowMaxs(
        as.matrix(pick(all_of(nombres_i))),
        na.rm = TRUE
      ) ==
        matrixStats::rowMins(
          as.matrix(pick(all_of(nombres_i))),
          na.rm = TRUE
        )
    ) |>
    mutate(
      variable_max = ifelse(
        c16_im > 0 | todos_iguales,
        "c16_im",
        variable_max
      )
    ) |>
    select(-todos_iguales) |>
    mutate(
      across(
        all_of(nombres_i),
        ~ .x + if_else(variable_max == cur_column(), residuo, 0)
      )
    ) |>
    mutate(
      residuo_f = og_imp_r -
        rowSums(
          pick(all_of(nombres_i)), #verificacion consistencia: residuo final debe ser 0
          na.rm = TRUE
        )
    )
  #almacena:
  receptores_peso_donantes[[i]] <- receptor_peso_donantes
  # bien!. receptores tiene mismo nrow de tabla_correspondencia
}


#5 almacenar ---------------------------------------------------------------

receptor_donante_v3 <-
  receptor_donante |>
  select(ano, mes)

rm(receptor_donante)


receptor_donante_v3 <-
  receptor_donante_v3 |>
  mutate(
    receptor_donante = receptores_peso_donantes,
    index = "cl"
  )


#6 export ------------------------------------------------------------------
dir.create(
  out_folder,
  recursive = TRUE,
  showWarnings = FALSE
)

arrow::write_parquet(
  receptor_donante_v3,
  file.path(out_folder, out_file)
)

message("El script 2 Motor_componentes_v2_cl se ejecutó correctamente.")

message(paste(
  "Archivo receptor_donante_v3 exportado a: ",
  out_folder,
  out_file,
  ".parquet",
  sep = ""
))

fin <- Sys.time()
fin - ini
