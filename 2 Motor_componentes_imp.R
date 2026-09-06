#-------------------------------------
# Nombre: Luis Felipe
# Fecha: 140826
#-------------------------------------
# Objetivo: estimar ponderadores
#br_fel: tabla_correspondencia
#comparamos: 2626/01
#calcular pesos relativos componentes del ro del donante pi = ci / ro
#calcular componentes (ci*) del receptor con los pesos relativos del donante
#calcular los residuos y sumarlos a c1
#residuo_final: ro * - Sum ci = 0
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

#1 data --------------------------------------------------------------------
# Cargar el objeto `receptor_donante` desde el entorno seguro antes de ejecutar
# este bloque. No se incluyen rutas ni nombres de archivos en el repositorio.

#glimpse(receptor_donante)

#2 funciones ---------------------------------------------------------------
#calcular pesos relativos componentes del ro del donante pi = ci / ro
gen_ponderadores <- function(base, id, comp) {
  tab <-
    base |>
    filter(id_num == id)

  key <- first(tab$key)

  nombres_w <- glue::glue("w{componentes}_d")
  nombres_c <- glue::glue("c{componentes}_d")

  if (key %in% c("key_n1", "key_n2")) {
    #k1 / k2
    tab |>
      select(id_num, cadena_larga_r, key, c(c1_d:ro_d)) |>
      mutate(
        across(
          c1_d:c11_d,
          ~ . / ro_d,
          .names = "{nombres_w}"
        ),
        wro_d = rowSums(
          pick(w1_d:w11_d),
          na.rm = TRUE
        )
      ) |>
      slice(1)
  } else {
    #k3 / k4
    tab |>
      select(id_num, cadena_larga_r, key, c(c1_d:ro_d)) |>
      summarise(
        id_num = first(id_num),
        cadena_larga_r = first(cadena_larga_r),
        key = first(key),
        across(
          all_of(nombres_c),
          ~ sum(.x, na.rm = TRUE),
          .names = "{nombres_c}"
        ),
        ro_d = sum(ro_d, na.rm = TRUE)
      ) |>
      mutate(
        across(
          all_of(nombres_c),
          ~ . / ro_d,
          .names = "{nombres_w}"
        ),
        wro_d = rowSums(
          pick(w1_d:w11_d),
          na.rm = TRUE
        )
      )
  }
}

#3 ejecutar un for para calculo funcion gen_ponderadores -------------------
#Parametros:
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
nombres_i <- glue::glue("c{componentes}_im")
receptores_peso_donantes <- vector("list", nrow(receptor_donante))

ini <- Sys.time()
#i <- 1
for (i in seq_len(nrow(receptor_donante))) {
  tabla_c <- receptor_donante$tabla_c[[i]]
  llave <-
    tabla_c |>
    distinct(id_num) |>
    pull()

  #ejecuta fn:
  pesos_donantes <-
    map_dfr(
      llave,
      ~ gen_ponderadores(
        base = tabla_c,
        id = .,
        comp = componentes
      )
    )

  receptor_peso_donantes <-
    left_join(
      tabla_c |>
        select(all_of(vars_sel)),
      pesos_donantes,
      by = c("id_num", "cadena_larga_r")
    )

  #4 agregar componentes imputado ci*, residuo y residuo_final
  #calcular componentes (ci*) del receptor con los pesos relativos del donante
  #agregar diferencia ro_imp y sum(ci*)
  receptor_peso_donantes <-
    receptor_peso_donantes |>
    #generar componentes imputados (cx_im)
    mutate(
      across(
        w1_d:w11_d,
        ~ ro_imp_r * .x,
        .names = "{nombres_i}" #crear ci_imputado (ci_im)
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
        ~ ifelse(.x == 0, 0, floor(.x + 0.5))
      )
    ) |>
    #generar residuo
    mutate(
      residuo = ro_imp_r -
        rowSums(
          pick(all_of(nombres_i)), #calculo residuo de redondeo
          na.rm = TRUE
        )
    ) |>
    #asignar residuo / generar residuo_f
    mutate(
      c1_im = c1_im + residuo, #ajuste del residuo: residuo se incorpora a c1
      residuo_f = ro_imp_r -
        rowSums(
          pick(all_of(nombres_i)), #verificacion consistencia: residuo final debe ser 0
          na.rm = TRUE
        )
    )
  #almacena:
  receptores_peso_donantes[[i]] <- receptor_peso_donantes
  # bien!. receptores tiene mismo nrow de tabla_correspondencia
}
fin <- Sys.time()
fin - ini


#4 almacenar ---------------------------------------------------------------
receptor_donante_v3 <-
  receptor_donante |>
  mutate(receptor_donante = receptores_peso_donantes)


#5 export ------------------------------------------------------------------
# Guardar `receptor_donante_v3` en el destino seguro definido para la corrida.
