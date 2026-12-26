# Script de calculo de incidencias por componentes IR/ICL con Bases de Ajuste
# Fecha: Agosto 2026

rm(list = ls())
options(scipen = 999)

suppressPackageStartupMessages({
  library(tidyverse)
  library(readxl)
  library(openxlsx)
  library(janitor)
  library(lubridate)
  library(arrow)
})

# funcion para truncar a 15 decimales
trunc_15 <- function(x) {
  ifelse(is.na(x), NA_real_, trunc(x * 1e15) / 1e15)
}

# pre-procesamiento de base
prep_microdatos <- function(df) {
  if (nrow(df) == 0) {
    return(data.frame())
  }

  df %>%
    clean_names() %>%
    rename(
      id = any_of(c("rol", "id")),
      actividad = any_of(c("categoria", "actividad")),
      c6 = any_of(c("re", "c6"))
    ) %>%
    mutate(
      across(everything(), as.character),
      grupo = case_when(
        grupo == "5.1" ~ "5",
        grupo == "5.2" ~ "6",
        TRUE ~ grupo
      ),
      # Se asigna el dia 01 a todas las fechas para estandarizar
      fecha = as.Date(paste(ano, mes, "01", sep = "-")),
      cadena_larga_id = paste(actividad, sexo, grupo, tamano, id, sep = "_"),
      cadena_corta_id = paste(actividad, sexo, grupo, tamano, sep = "_"),
      across(any_of(c("ho", "he", "ht", "ro", "cl", "og")), as.numeric),
      across(matches("^c\\d+$"), as.numeric)
    ) %>%
    filter(!is.na(fecha), !is.na(cadena_larga_id))
}

# calculo de serie base a nivel micro
calc_micro_indice <- function(df_mod, list_ajustes, w_pond, tipo = "IR") {
  v_valor <- if (tipo == "IR") "ro_calc" else "cl_calc"
  v_horas <- if (tipo == "IR") "ho" else "ht"

  # Preparar df principal
  df_calc <- df_mod %>%
    mutate(precio = !!sym(v_valor) / !!sym(v_horas)) %>%
    filter(is.finite(precio), precio > 0) %>%
    select(fecha, cadena_larga_id, cadena_corta_id, precio)

  # Preparar dfs de ajuste
  ajustes_calc <- map(list_ajustes, function(df_aj) {
    df_aj %>%
      mutate(precio = !!sym(v_valor) / !!sym(v_horas)) %>%
      filter(is.finite(precio), precio > 0) %>%
      select(fecha, cadena_larga_id, cadena_corta_id, precio)
  })

  fechas <- sort(unique(df_calc$fecha))
  if (length(fechas) == 0) {
    return(data.frame())
  }

  # Semilla dic-22 artificial para arrancar la base 100
  if (min(fechas) == as.Date("2023-01-01")) {
    df_semilla <- df_calc %>%
      filter(fecha == as.Date("2023-01-01")) %>%
      mutate(fecha = fecha %m-% months(1))

    df_calc <- bind_rows(df_semilla, df_calc)
    fechas <- sort(unique(df_calc$fecha))
  }

  if (length(fechas) < 2) {
    return(data.frame())
  }

  # Construccion encadenada del MIGO
  igo_seq <- map_dfr(2:length(fechas), function(i) {
    fecha_t1 <- fechas[i]
    fecha_t0 <- fechas[i - 1]

    # Lógica de inyección de Bases de Ajuste
    # Si estamos calculando enero 2024, t0 debe venir del ajuste dic 2023
    if (
      fecha_t1 == as.Date("2024-01-01") && !is.null(ajustes_calc[["dic2023"]])
    ) {
      df_t0 <- ajustes_calc[["dic2023"]]
    } else if (
      fecha_t1 == as.Date("2024-07-01") && !is.null(ajustes_calc[["jun2024"]])
    ) {
      # Si estamos calculando julio 2024, t0 debe venir del ajuste jun 2024
      df_t0 <- ajustes_calc[["jun2024"]]
    } else {
      # De lo contrario, t0 viene de la base normal
      df_t0 <- df_calc %>% filter(fecha == fecha_t0)
    }

    t0 <- df_t0 %>%
      group_by(cadena_larga_id) %>%
      summarise(p0 = mean(precio, na.rm = TRUE), .groups = 'drop')
    t1 <- df_calc %>%
      filter(fecha == fecha_t1) %>%
      group_by(cadena_larga_id, cadena_corta_id) %>%
      summarise(p1 = mean(precio, na.rm = TRUE), .groups = 'drop')

    inner_join(t1, t0, by = "cadena_larga_id") %>%
      mutate(ibge = (p1 / p0) * 100) %>%
      group_by(cadena_corta_id) %>%
      summarise(
        fecha = fecha_t1,
        igo = trunc_15(exp(mean(log(ibge), na.rm = TRUE))),
        .groups = 'drop'
      )
  })

  t0_base <- df_calc %>%
    filter(fecha == fechas[1]) %>%
    distinct(cadena_corta_id) %>%
    mutate(fecha = fechas[1], igo = 100)

  idx_bruto <- bind_rows(t0_base, igo_seq) %>%
    group_by(cadena_corta_id) %>%
    arrange(fecha) %>%
    mutate(
      factor = if_else(fecha == fechas[1], 1, igo / 100),
      m_idx = trunc_15(100 * cumprod(factor))
    ) %>%
    ungroup()

  promedios_23 <- idx_bruto %>%
    filter(year(fecha) == 2023) %>%
    group_by(cadena_corta_id) %>%
    summarise(mean_23 = mean(m_idx, na.rm = TRUE), .groups = 'drop')

  bd_final <- idx_bruto %>%
    inner_join(promedios_23, by = "cadena_corta_id") %>%
    mutate(r_migo = trunc_15((m_idx / mean_23) * 100)) %>%
    separate(
      cadena_corta_id,
      into = c("actividad", "sexo", "grupo", "tamano"),
      sep = "_",
      remove = FALSE
    ) %>%
    inner_join(w_pond, by = c("actividad", "sexo", "grupo", "tamano"))

  return(bd_final)
}

# agrupacion por dominios
agg_dim <- function(bd_micro, tipo, dimension = NULL) {
  v_peso <- if (tipo == "IR") "ir_wi" else "icl_wi"
  grp_vars <- c("fecha")

  if (!is.null(dimension)) {
    grp_vars <- c(grp_vars, dimension)
  }

  agg <- bd_micro %>%
    group_by(across(all_of(grp_vars))) %>%
    summarise(
      Indice = sum(r_migo * !!sym(v_peso), na.rm = TRUE) /
        sum(!!sym(v_peso), na.rm = TRUE),
      .groups = 'drop'
    ) %>%
    mutate(Indice = trunc_15(Indice))

  if (is.null(dimension)) {
    agg <- agg %>%
      arrange(fecha) %>%
      mutate(
        VM = trunc_15((Indice / lag(Indice) - 1) * 100),
        V12M = if_else(
          year(fecha) == 2023,
          NA_real_,
          trunc_15((Indice / lag(Indice, 12) - 1) * 100)
        )
      )
  } else {
    agg <- agg %>%
      arrange(across(all_of(c(dimension, "fecha")))) %>%
      group_by(across(all_of(dimension))) %>%
      mutate(
        VM = trunc_15((Indice / lag(Indice) - 1) * 100),
        V12M = if_else(
          year(fecha) == 2023,
          NA_real_,
          trunc_15((Indice / lag(Indice, 12) - 1) * 100)
        )
      ) %>%
      ungroup()
  }
  return(agg)
}

# loop principal de componentes adaptado para las bases de ajuste
calcula_matriz_desagregada <- function(
  df_datos,
  list_ajustes,
  pond,
  comps,
  tipo = "IR"
) {
  dims <- c("General", "actividad", "tamano", "sexo", "grupo")

  cat(sprintf("\nCalculando base oficial %s...\n", tipo))
  df_base <- df_datos %>% mutate(ro_calc = ro, cl_calc = cl)

  # Preparar las bases de ajuste restando el componente 0 (es decir, dejandolas intactas para el Indice Oficial)
  ajustes_base <- map(list_ajustes, ~ .x %>% mutate(ro_calc = ro, cl_calc = cl))

  m_ofi <- calc_micro_indice(df_base, ajustes_base, pond, tipo)

  agg_ofi <- list()
  for (d in dims) {
    dim_col <- if (d == "General") NULL else d
    agg_ofi[[d]] <- agg_dim(m_ofi, tipo, dim_col)
  }

  res_dim <- list()
  for (d in dims) {
    res_dim[[d]] <- list()
  }

  for (comp in comps) {
    cat(sprintf("  -> procesando exclusión de %s\n", comp))

    # Exclusión del componente en la base principal
    df_mod <- df_datos %>%
      mutate(
        val_comp = replace_na(!!sym(comp), 0),
        ro_calc = ro - val_comp,
        cl_calc = cl - val_comp
      )

    # Exclusión del componente TAMBIÉN en las bases de ajuste (vital para medir la incidencia real en enero y julio)
    ajustes_mod <- map(list_ajustes, function(df_aj) {
      df_aj %>%
        mutate(
          val_comp = replace_na(!!sym(comp), 0),
          ro_calc = ro - val_comp,
          cl_calc = cl - val_comp
        )
    })

    m_rec <- calc_micro_indice(df_mod, ajustes_mod, pond, tipo)

    if (nrow(m_rec) > 0) {
      for (d in dims) {
        dim_col <- if (d == "General") NULL else d
        agg_rec <- agg_dim(m_rec, tipo, dim_col)

        j_cols <- if (is.null(dim_col)) "fecha" else c(dim_col, "fecha")

        res_comp <- agg_ofi[[d]] %>%
          left_join(agg_rec, by = j_cols, suffix = c("_ofi", "_rec")) %>%
          mutate(
            !!paste0("VM_", comp) := trunc_15(VM_ofi - VM_rec),
            !!paste0("V12M_", comp) := trunc_15(V12M_ofi - V12M_rec),
            !!paste0("Indice_rec_", comp) := Indice_rec
          ) %>%
          select(
            all_of(j_cols),
            all_of(paste0("VM_", comp)),
            all_of(paste0("V12M_", comp)),
            all_of(paste0("Indice_rec_", comp))
          )

        res_dim[[d]][[comp]] <- res_comp
      }
    }
    gc()
  }

  out_list <- list()
  c_vm <- paste0("VM_", comps)
  c_v12m <- paste0("V12M_", comps)

  for (d in dims) {
    dim_col <- if (d == "General") NULL else d
    j_cols <- if (is.null(dim_col)) "fecha" else c(dim_col, "fecha")
    p_cols <- c(j_cols, "Indice_ofi")

    df_comp <- reduce(res_dim[[d]], left_join, by = j_cols)

    df_fin <- agg_ofi[[d]] %>%
      rename(Indice_ofi = Indice) %>%
      left_join(df_comp, by = j_cols) %>%
      mutate(
        VM_c1 = trunc_15(VM - rowSums(select(., any_of(c_vm)), na.rm = TRUE)),
        V12M_c1 = trunc_15(
          V12M - rowSums(select(., any_of(c_v12m)), na.rm = TRUE)
        ),
        Indice_rec_c1 = NA_real_
      ) %>%
      filter(fecha >= as.Date("2023-01-01"))

    df_long <- df_fin %>%
      select(
        all_of(p_cols),
        starts_with("VM_"),
        starts_with("V12M_"),
        starts_with("Indice_rec_")
      ) %>%
      pivot_longer(
        cols = -all_of(p_cols),
        names_to = c(".value", "componente"),
        names_pattern = "(VM|V12M|Indice_rec)_(.*)"
      ) %>%
      rename(
        inc_var01 = VM,
        inc_var12 = V12M,
        indice_oficial = Indice_ofi,
        indice_recalculado = Indice_rec
      ) %>%
      mutate(
        ano = year(fecha),
        mes = month(fecha),
        inc_var01 = round(inc_var01, 12),
        inc_var12 = round(inc_var12, 12)
      )

    if (is.null(dim_col)) {
      df_long <- df_long %>%
        select(
          ano,
          mes,
          componente,
          indice_oficial,
          indice_recalculado,
          inc_var01,
          inc_var12
        )
    } else {
      df_long <- df_long %>%
        select(
          ano,
          mes,
          all_of(dim_col),
          componente,
          indice_oficial,
          indice_recalculado,
          inc_var01,
          inc_var12
        )
    }

    out_list[[str_to_title(d)]] <- df_long
  }

  return(out_list)
}

# --- EJECUCION ---
cat("\nCargando insumos y bases de ajuste...\n")


#' Definir parametros -------------------------------------------------

config <-
  tibble::tibble(
    inp_folder = "data/intermediate/base5",
    inp_file = "base_ejemplo_2025_01_v5.parquet", #actualizar
    out_folder = "data/output",
    out_file1 = "incidencias_ir.xlsx",
    out_file2 = "incidencias_cl.xlsx" #actualizar
  )

inp_folder <- config$inp_folder
inp_file <- config$inp_file
out_folder <- config$out_folder
out_file1 <- config$out_file1
out_file2 <- config$out_file2


df_in <-
  read_parquet(file.path(inp_folder, inp_file)) %>%
  prep_microdatos() %>%
  arrange(fecha) %>%
  distinct(fecha, cadena_larga_id, .keep_all = TRUE)

# Los ponderadores, base_dic2023/base_jun2024 son fijos
# Carga de las bases de ajuste empalmadas
df_ajuste_dic2023 <- read_parquet(
  "data/input/ajuste_dic2023.parquet"
) %>%
  prep_microdatos() %>%
  distinct(fecha, cadena_larga_id, .keep_all = TRUE)

df_ajuste_jun2024 <- read_parquet(
  "data/input/ajuste_jun2024.parquet"
) %>%
  prep_microdatos() %>%
  distinct(fecha, cadena_larga_id, .keep_all = TRUE)

list_ajustes <- list(
  dic2023 = df_ajuste_dic2023,
  jun2024 = df_ajuste_jun2024
)

w_pond <- read_excel("data/input/ponderadores.xlsx") %>%
  clean_names() %>%
  mutate(
    across(c(grupo, tamano, sexo), as.character),
    grupo = case_when(grupo == "5.1" ~ "5", grupo == "5.2" ~ "6", TRUE ~ grupo),
    across(c(ir_wi, icl_wi), ~ as.numeric(.) / 100)
  )

base_ir <- c("c2", "c3", "c4", "c5", "c7", "c10", "c11")
base_icl <- c(base_ir, "c6", "c8", "c12", "c13", "c14", "c16")

c_ir <- intersect(base_ir, names(df_in))
c_icl <- intersect(base_icl, names(df_in))

# Correr el proceso inyectando las bases de ajuste
ls_ir <- calcula_matriz_desagregada(df_in, list_ajustes, w_pond, c_ir, "IR")
ls_icl <- calcula_matriz_desagregada(df_in, list_ajustes, w_pond, c_icl, "ICL")

dir.create(out_folder, recursive = TRUE, showWarnings = FALSE)

write.xlsx(ls_ir, file.path(out_folder, out_file1), overwrite = TRUE)
write.xlsx(ls_icl, file.path(out_folder, out_file2), overwrite = TRUE)

cat("\nProceso terminado exitosamente. Archivos generados en", out_folder, "\n")
