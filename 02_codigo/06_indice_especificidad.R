# =============================================================================
# 02_codigo/06_indice_especificidad.R
# Etapa 3 (parte A): índice de especificidad diagnóstica de demencia y del ACV,
# por año y por período, con IC 95 % de Wilson.
#
# Entrada : 03_datos/series_mensuales_def_2013_2025.csv  (producida por 05_frecuencias_codigos.R)
# Salidas : 04_resultados/tasas_indices/indice_anual.csv
#           04_resultados/tasas_indices/indice_periodos.csv
#           04_resultados/tasas_indices/indice_variantes_anual.csv
#
# Definiciones (protocolo):
#   Índice de demencia = (G30 + F01 + G31.0 + G31.8) / total de demencias
#   Proporción de Alzheimer = G30 / total de demencias
#   Control ACV: proporción NO especificada = I64 / (I60–I64)
#                (se reporta también su complemento, especificidad del ACV,
#                 para leerlo en el mismo sentido que el índice de demencia)
# Todo en defunciones ≥40 años (causa básica). El índice no usa población.
# Este análisis es descriptivo (sin ajuste por edad ni sexo); el ajuste se
# hace en la Etapa 4 con regresión logística.
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(readr)
})

dir.create("04_resultados/tasas_indices", showWarnings = FALSE, recursive = TRUE)

# --- 1. Leer la serie mensual y verificar su estructura ----------------------
m <- read_csv("03_datos/series_mensuales_def_2013_2025.csv",
              show_col_types = FALSE)
stopifnot(all(c("mes", "dem_total", "dem_especif", "alzheimer", "vascular",
                "acv_esp", "acv_noesp", "R54", "F067", "F059",
                "dem_sinF01", "esp_sinF01") %in% names(m)))
m <- m %>% mutate(mes = as.Date(mes), anio = as.integer(format(mes, "%Y")))
stopifnot(nrow(m) == 156, min(m$mes) == as.Date("2013-01-01"))

# Control: el numerador especificado debe ser la suma de los subtipos
stopifnot(all(m$dem_especif ==
              m$alzheimer + m$vascular + m$frontotemporal + m$lewy_otras))
stopifnot(all(m$dem_total == m$dem_especif + m$no_especificada))

# --- 2. IC 95 % de Wilson para una proporción --------------------------------
wilson <- function(x, n, z = qnorm(0.975)) {
  p <- x / n
  centro <- (p + z^2 / (2 * n)) / (1 + z^2 / n)
  semi   <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / (1 + z^2 / n)
  tibble(p = p, li = centro - semi, ls = centro + semi)
}
con_ic <- function(df, x, n, prefijo) {
  r <- wilson(df[[x]], df[[n]])
  names(r) <- paste0(prefijo, c("", "_li", "_ls"))
  bind_cols(df, r)
}

# --- 3. Índices por año ------------------------------------------------------
anual <- m %>%
  group_by(anio) %>%
  summarise(across(c(dem_total, dem_especif, alzheimer, vascular,
                     frontotemporal, lewy_otras, no_especificada,
                     acv_esp, acv_noesp, acv_total), sum), .groups = "drop") %>%
  con_ic("dem_especif", "dem_total", "idx_dem") %>%
  con_ic("alzheimer",   "dem_total", "prop_alz") %>%
  con_ic("acv_noesp",   "acv_total", "prop_acv_noesp") %>%
  con_ic("acv_esp",     "acv_total", "idx_acv") %>%
  mutate(nota = case_when(
    anio == 2013 ~ "Solo descriptivo: codificación previa a ene-2014",
    anio == 2015 ~ "Año atípico (menos F03 y menos causas mal definidas)",
    anio == 2019 ~ "Año de inicio del GES (oct-2019): mezcla pre y post",
    anio %in% 2020:2022 ~ "Pandemia",
    anio >= 2024 ~ "Preliminar",
    TRUE ~ ""))

# Comparación con los totales anuales de la Etapa 2 (control de calidad)
ref <- read_csv("04_resultados/frecuencias_codigos/indices_anuales_variantes.csv",
                show_col_types = FALSE)
chk <- anual %>% select(anio, dem_total, idx_dem) %>%
  inner_join(ref %>% select(anio, dem_total_ref = dem_total,
                            idx_ref = idx_dem), by = "anio")
stopifnot(all(chk$dem_total == chk$dem_total_ref),
          all(abs(round(chk$idx_dem, 3) - chk$idx_ref) < 1e-9))

write_csv(anual, "04_resultados/tasas_indices/indice_anual.csv")

# --- 4. Índices por período (con fechas mensuales exactas) -------------------
# El GES rige desde oct-2019; la pandemia se define mar-2020 a dic-2022.
periodo_de <- function(f) case_when(
  f <  as.Date("2014-01-01") ~ "0. 2013 (codificación previa)",
  f <  as.Date("2019-10-01") ~ "1. Pre-GES (ene-2014 a sep-2019)",
  f <  as.Date("2020-03-01") ~ "2. GES antes de la pandemia (oct-2019 a feb-2020)",
  f <  as.Date("2023-01-01") ~ "3. GES en pandemia (mar-2020 a dic-2022)",
  f <  as.Date("2024-01-01") ~ "4. GES pospandemia, definitivo (2023)",
  TRUE                       ~ "5. GES pospandemia, preliminar (2024-2025)")

per <- m %>%
  mutate(periodo = periodo_de(mes)) %>%
  group_by(periodo) %>%
  summarise(meses = n(),
            across(c(dem_total, dem_especif, alzheimer, acv_esp, acv_noesp,
                     acv_total), sum), .groups = "drop") %>%
  con_ic("dem_especif", "dem_total", "idx_dem") %>%
  con_ic("alzheimer",   "dem_total", "prop_alz") %>%
  con_ic("acv_esp",     "acv_total", "idx_acv")

# Diferencia simple pre-GES (2014-sep 2019) vs. todo el post-GES (oct-2019 a 2025)
# en puntos porcentuales, IC 95 % de Wald para diferencia de proporciones.
dif_pp <- function(x1, n1, x2, n2) {
  p1 <- x1 / n1; p2 <- x2 / n2; se <- sqrt(p1*(1-p1)/n1 + p2*(1-p2)/n2)
  100 * c(dif = p2 - p1, li = p2 - p1 - 1.96*se, ls = p2 - p1 + 1.96*se)
}
pre  <- m %>% filter(mes >= as.Date("2014-01-01"), mes < as.Date("2019-10-01"))
post <- m %>% filter(mes >= as.Date("2019-10-01"))
s <- function(d, v) sum(d[[v]])
difs <- bind_rows(
  c(indicador = "Índice de demencia",
    dif_pp(s(pre,"dem_especif"), s(pre,"dem_total"),
           s(post,"dem_especif"), s(post,"dem_total"))),
  c(indicador = "Proporción de Alzheimer",
    dif_pp(s(pre,"alzheimer"), s(pre,"dem_total"),
           s(post,"alzheimer"), s(post,"dem_total"))),
  c(indicador = "Especificidad del ACV (1 - I64/I60-I64)",
    dif_pp(s(pre,"acv_esp"), s(pre,"acv_total"),
           s(post,"acv_esp"), s(post,"acv_total"))))

difs <- difs %>% mutate(across(c(dif, li, ls), ~ round(as.numeric(.x), 2)))
write_csv(per,  "04_resultados/tasas_indices/indice_periodos.csv")
write_csv(difs, "04_resultados/tasas_indices/indice_diferencia_pre_post_pp.csv")

# --- 5. Variantes de definición (suplemento) ---------------------------------
# a) sin F01 (elimina el quiebre de 2014); b) R54 en el denominador;
# c) R54 + F06.7 + F05.9 en el denominador.
var <- m %>%
  group_by(anio) %>%
  summarise(dem_total = sum(dem_total), dem_especif = sum(dem_especif),
            dem_sinF01 = sum(dem_sinF01), esp_sinF01 = sum(esp_sinF01),
            R54 = sum(R54), F067_F059 = sum(F067 + F059), .groups = "drop") %>%
  mutate(den_R54 = dem_total + R54, den_R54_F = den_R54 + F067_F059) %>%
  con_ic("dem_especif", "dem_total",  "idx_principal") %>%
  con_ic("esp_sinF01",  "dem_sinF01", "idx_sinF01") %>%
  con_ic("dem_especif", "den_R54",    "idx_conR54") %>%
  con_ic("dem_especif", "den_R54_F",  "idx_conR54_F067_F059")
write_csv(var, "04_resultados/tasas_indices/indice_variantes_anual.csv")

# --- 6. Resumen en consola ---------------------------------------------------
f <- function(p, li, ls) sprintf("%.3f (%.3f–%.3f)", p, li, ls)
cat("\nÍndice anual (IC 95 % Wilson)\n")
print(anual %>% transmute(anio, dem_total,
        idx_dem = f(idx_dem, idx_dem_li, idx_dem_ls),
        prop_alz = f(prop_alz, prop_alz_li, prop_alz_ls),
        idx_acv = f(idx_acv, idx_acv_li, idx_acv_ls)), n = Inf)
cat("\nPor período\n")
print(per %>% transmute(periodo, meses, dem_total,
        idx_dem = f(idx_dem, idx_dem_li, idx_dem_ls),
        prop_alz = f(prop_alz, prop_alz_li, prop_alz_ls),
        idx_acv = f(idx_acv, idx_acv_li, idx_acv_ls)), n = Inf, width = 200)
cat("\nDiferencia post-GES menos pre-GES (puntos porcentuales)\n")
print(difs)
