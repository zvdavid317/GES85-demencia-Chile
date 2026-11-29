# =============================================================================
# 02_codigo/07_tasas_ajustadas.R
# Etapa 3 (parte B): tasas de mortalidad ajustadas por edad (método directo,
# población estándar OMS 2000-2025, truncada a ≥40 años), con IC 95 % gamma
# de Fay y Feuer (1997), por subtipo de demencia, ACV, sexo, año y período.
# Además: índice de especificidad por sexo (IC 95 % de Wilson).
#
# Entradas: 03_datos/defunciones_mensuales_40mas.csv   (Etapa 1)
#           03_datos/poblacion_mensual_40mas.csv       (Etapa 1)
# Salidas : 04_resultados/tasas_indices/tasas_anuales.csv
#           04_resultados/tasas_indices/tasas_periodos.csv
#           04_resultados/tasas_indices/indice_por_sexo_anual.csv
#           04_resultados/tasas_indices/indice_por_sexo_periodos.csv
#           04_resultados/tasas_indices/Tabla_1_borrador.docx
#
# Notas de método
# - Denominador: tiempo-persona (columna personas_anio = población mensual
#   interpolada × días del mes / 365). Sumar 12 meses da los años-persona del
#   año; sumar los meses de un período da los años-persona del período, así que
#   las tasas por período son tasas anuales promedio, no sumas.
# - Población estándar: OMS (Ahmad et al., 2001), grupos 40-44 … 85+ (85+ =
#   85-89 + 90-94 + 95-99 + 100+), con pesos re-escalados para sumar 1 dentro de
#   ≥40. Las tasas son "por 100.000 personas de 40 años o más". Para llevarlas
#   al estándar OMS completo (todas las edades) multiplicar por 0,34505.
# - IC de Fay y Feuer: misma fórmula que epitools::ageadjust.direct.
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(readr)
})
dir.create("04_resultados/tasas_indices", showWarnings = FALSE, recursive = TRUE)

# --- 1. Leer y verificar -----------------------------------------------------
def <- read_csv("03_datos/defunciones_mensuales_40mas.csv",
                show_col_types = FALSE)
pob <- read_csv("03_datos/poblacion_mensual_40mas.csv",
                show_col_types = FALSE)

stopifnot(all(c("anio", "mes_fecha", "grupo_causa", "sexo", "grupo_edad",
                "defunciones") %in% names(def)),
          all(c("anio", "mes", "sexo", "grupo_edad", "personas_anio")
              %in% names(pob)))

edades <- c("40-44", "45-49", "50-54", "55-59", "60-64",
            "65-69", "70-74", "75-79", "80-84", "85+")
stopifnot(setequal(unique(def$grupo_edad), edades),
          setequal(unique(pob$grupo_edad), edades),
          setequal(unique(def$sexo), c("hombre", "mujer")))
# La grilla debe estar completa (incluye ceros): 156 meses × 2 × 10 por grupo
stopifnot(all(count(def, grupo_causa)$n == 156 * 2 * 10),
          nrow(pob) == 156 * 2 * 10)
# El grupo "dem_asterisco_revisar" (F00/F02 como causa básica) debe ser 0
stopifnot(sum(def$defunciones[def$grupo_causa == "dem_asterisco_revisar"]) == 0)

pob <- pob %>% rename(mes_fecha = mes)

# --- 2. Población estándar OMS (por 100.000) ---------------------------------
estandar <- tibble(
  grupo_edad = edades,
  w_oms = c(6590, 6040, 5370, 4550, 3720, 2960, 2210, 1520, 910,
            440 + 150 + 40 + 5)) %>%
  mutate(w = w_oms / sum(w_oms))
stopifnot(sum(estandar$w_oms) == 34505)

# --- 3. Indicadores (grupos de causa que se suman) ---------------------------
indicadores <- list(
  "Demencia, total"               = c("dem_alzheimer", "dem_vascular",
                                      "dem_frontotemporal",
                                      "dem_lewy_otras_degenerativas",
                                      "dem_no_especificada"),
  "Demencia especificada"         = c("dem_alzheimer", "dem_vascular",
                                      "dem_frontotemporal",
                                      "dem_lewy_otras_degenerativas"),
  "Alzheimer (G30)"               = "dem_alzheimer",
  "Vascular (F01)"                = "dem_vascular",
  "Frontotemporal (G31.0)"        = "dem_frontotemporal",
  "Lewy y otras (G31.8)"          = "dem_lewy_otras_degenerativas",
  "No especificada (F03, G31.1, G31.9)" = "dem_no_especificada",
  "ACV, total (I60-I64)"          = c("acv_especificado", "acv_no_especificado"),
  "ACV no especificado (I64)"     = "acv_no_especificado",
  "Senilidad (R54), sensibilidad" = "sens_senilidad_R54")

def_ind <- bind_rows(lapply(names(indicadores), function(nm) {
  def %>% filter(grupo_causa %in% indicadores[[nm]]) %>%
    group_by(anio, mes_fecha, sexo, grupo_edad) %>%
    summarise(d = sum(defunciones), .groups = "drop") %>%
    mutate(indicador = nm)
})) %>%
  mutate(indicador = factor(indicador, levels = names(indicadores)))

# --- 4. Funciones: tasa directa con IC de Fay y Feuer ------------------------
# d: muertes por grupo de edad; n: años-persona; w: pesos estándar (suman 1)
tasa_directa <- function(d, n, w, por = 1e5, conf = 0.95) {
  a  <- (1 - conf) / 2
  y  <- sum(w * d / n)            # tasa ajustada
  v  <- sum(w^2 * d / n^2)        # varianza
  wm <- max(w / n)
  li <- if (y == 0) 0 else qgamma(a, shape = y^2 / v, scale = v / y)
  ls <- qgamma(1 - a, shape = (y + wm)^2 / (v + wm^2),
               scale = (v + wm^2) / (y + wm))
  tibble(muertes = sum(d), anios_persona = sum(n),
         tasa_cruda = por * sum(d) / sum(n),
         tasa_aj = por * y, li = por * li, ls = por * ls)
}

# Agrega muertes y años-persona según un agrupador (año o período) y calcula
# la tasa para cada sexo y para ambos sexos.
calcular_tasas <- function(def_x, pob_x, agrupador) {
  base <- def_x %>%
    inner_join(pob_x %>% select(mes_fecha, sexo, grupo_edad, personas_anio),
               by = c("mes_fecha", "sexo", "grupo_edad")) %>%
    mutate(unidad = agrupador(mes_fecha))
  ambos <- base %>% mutate(sexo = "ambos")
  bind_rows(base, ambos) %>%
    group_by(indicador, unidad, sexo, grupo_edad) %>%
    summarise(d = sum(d), n = sum(personas_anio), .groups = "drop") %>%
    left_join(estandar, by = "grupo_edad") %>%
    group_by(indicador, unidad, sexo) %>%
    group_modify(~ { stopifnot(nrow(.x) == 10); tasa_directa(.x$d, .x$n, .x$w) }) %>%
    ungroup()
}

# --- 5. Tasas por año --------------------------------------------------------
por_anio <- function(f) as.integer(format(f, "%Y"))
tasas_anio <- calcular_tasas(def_ind, pob, por_anio) %>%
  rename(anio = unidad) %>%
  mutate(sexo = factor(sexo, levels = c("ambos", "mujer", "hombre"))) %>%
  arrange(indicador, sexo, anio)

# Control: las muertes de ambos sexos deben cuadrar con la Etapa 2
ref <- read_csv("04_resultados/frecuencias_codigos/indices_anuales_variantes.csv",
                show_col_types = FALSE)
chk <- tasas_anio %>% filter(indicador == "Demencia, total", sexo == "ambos") %>%
  inner_join(ref, by = "anio")
stopifnot(all(chk$muertes == chk$dem_total))

write_csv(tasas_anio %>% mutate(across(c(tasa_cruda, tasa_aj, li, ls),
                                       ~ round(.x, 3))),
          "04_resultados/tasas_indices/tasas_anuales.csv")

# --- 6. Tasas por período ----------------------------------------------------
periodo_de <- function(f) case_when(
  f <  as.Date("2014-01-01") ~ "0. 2013 (codificación previa)",
  f <  as.Date("2019-10-01") ~ "1. Pre-GES (ene-2014 a sep-2019)",
  f <  as.Date("2023-01-01") ~ "2. GES hasta fin de la pandemia (oct-2019 a dic-2022)",
  f <  as.Date("2024-01-01") ~ "3. GES pospandemia, definitivo (2023)",
  TRUE                       ~ "4. GES pospandemia, preliminar (2024-2025)")
post_total <- function(f) case_when(
  f >= as.Date("2019-10-01") ~ "9. Post-GES total (oct-2019 a dic-2025)",
  TRUE ~ NA_character_)

tasas_per <- bind_rows(
  calcular_tasas(def_ind, pob, periodo_de),
  calcular_tasas(def_ind, pob, post_total) %>% filter(!is.na(unidad))) %>%
  rename(periodo = unidad) %>%
  mutate(sexo = factor(sexo, levels = c("ambos", "mujer", "hombre"))) %>%
  arrange(indicador, sexo, periodo)

# Razón de tasas post/pre (descriptiva). IC aproximado en escala log usando
# la varianza de cada tasa ajustada (método de Tiwari et al. no se usa aquí:
# la inferencia formal es la serie de tiempo interrumpida de la Etapa 4).
razon <- tasas_per %>%
  filter(periodo %in% c("1. Pre-GES (ene-2014 a sep-2019)",
                        "9. Post-GES total (oct-2019 a dic-2025)")) %>%
  mutate(cual = ifelse(grepl("^1", periodo), "pre", "post")) %>%
  select(indicador, sexo, cual, tasa_aj) %>%
  pivot_wider(names_from = cual, values_from = tasa_aj) %>%
  mutate(razon_post_pre = round(post / pre, 3),
         cambio_pct = round(100 * (post / pre - 1), 1))

write_csv(tasas_per %>% mutate(across(c(tasa_cruda, tasa_aj, li, ls),
                                      ~ round(.x, 3))),
          "04_resultados/tasas_indices/tasas_periodos.csv")
write_csv(razon, "04_resultados/tasas_indices/tasas_razon_post_pre.csv")

# --- 7. Índice de especificidad por sexo -------------------------------------
wilson <- function(x, n, z = qnorm(0.975)) {
  p <- x / n
  c0 <- (p + z^2 / (2 * n)) / (1 + z^2 / n)
  s0 <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / (1 + z^2 / n)
  list(p = p, li = c0 - s0, ls = c0 + s0)
}
indice_sexo <- function(agrupador) {
  x <- def %>% mutate(unidad = agrupador(mes_fecha))
  x <- bind_rows(x, x %>% mutate(sexo = "ambos")) %>% filter(!is.na(unidad))
  x %>% group_by(unidad, sexo) %>%
    summarise(
      dem_total   = sum(defunciones[grupo_causa %in% indicadores[["Demencia, total"]]]),
      dem_especif = sum(defunciones[grupo_causa %in% indicadores[["Demencia especificada"]]]),
      alzheimer   = sum(defunciones[grupo_causa == "dem_alzheimer"]),
      acv_total   = sum(defunciones[grupo_causa %in% indicadores[["ACV, total (I60-I64)"]]]),
      acv_esp     = sum(defunciones[grupo_causa == "acv_especificado"]),
      .groups = "drop") %>%
    mutate(idx_dem  = wilson(dem_especif, dem_total)$p,
           idx_dem_li = wilson(dem_especif, dem_total)$li,
           idx_dem_ls = wilson(dem_especif, dem_total)$ls,
           prop_alz = alzheimer / dem_total,
           idx_acv  = wilson(acv_esp, acv_total)$p,
           idx_acv_li = wilson(acv_esp, acv_total)$li,
           idx_acv_ls = wilson(acv_esp, acv_total)$ls) %>%
    mutate(sexo = factor(sexo, levels = c("ambos", "mujer", "hombre"))) %>%
    arrange(sexo, unidad)
}
idx_anio <- indice_sexo(por_anio) %>% rename(anio = unidad)
idx_per  <- bind_rows(indice_sexo(periodo_de), indice_sexo(post_total)) %>%
  rename(periodo = unidad)
stopifnot(all(abs(idx_anio$idx_dem[idx_anio$sexo == "ambos"] -
                  ref$idx_dem) < 0.0006))
write_csv(idx_anio, "04_resultados/tasas_indices/indice_por_sexo_anual.csv")
write_csv(idx_per,  "04_resultados/tasas_indices/indice_por_sexo_periodos.csv")

# --- 8. Resumen en consola ---------------------------------------------------
fmt <- function(x, d = 1) formatC(x, format = "f", digits = d, big.mark = ".",
                                  decimal.mark = ",")
cat("\nTasas ajustadas por 100.000 (≥40 años, estándar OMS), ambos sexos\n")
print(tasas_anio %>% filter(sexo == "ambos") %>%
        transmute(indicador, anio, muertes,
                  cruda = fmt(tasa_cruda),
                  ajustada = paste0(fmt(tasa_aj), " (", fmt(li), "–", fmt(ls), ")")) %>%
        pivot_wider(id_cols = anio, names_from = indicador,
                    values_from = ajustada), width = 250)
cat("\nRazón de tasas post-GES / pre-GES (descriptiva)\n")
print(razon, n = Inf)
cat("\nÍndice de especificidad de demencia por sexo y período\n")
print(idx_per %>% transmute(periodo, sexo, dem_total,
        idx = paste0(fmt(idx_dem, 3), " (", fmt(idx_dem_li, 3), "–",
                     fmt(idx_dem_ls, 3), ")"), prop_alz = fmt(prop_alz, 3),
        idx_acv = fmt(idx_acv, 3)), n = Inf, width = 200)

# --- 9. Borrador de Tabla 1 (Word) -------------------------------------------
# Formato de la revista: Arial, sin grises ni líneas verticales; una línea
# sobre los títulos, otra debajo y otra al final.
if (requireNamespace("flextable", quietly = TRUE) &&
    requireNamespace("officer", quietly = TRUE)) {
  library(flextable); library(officer)

  anios_tab <- c(2013, 2014, 2019, 2025)
  ind_tab <- c("Demencia, total", "Alzheimer (G30)", "Vascular (F01)",
               "Frontotemporal (G31.0)", "Lewy y otras (G31.8)",
               "No especificada (F03, G31.1, G31.9)", "ACV, total (I60-I64)")
  sx <- c(ambos = "Ambos sexos", mujer = "Mujeres", hombre = "Hombres")
  ft_t <- function(x) ifelse(x < 1, fmt(x, 2), fmt(x, 1))  # tasas < 1 con 2 decimales

  celda_anio <- tasas_anio %>%
    filter(anio %in% anios_tab, indicador %in% ind_tab) %>%
    transmute(indicador, sexo, col = paste0("a", anio),
              val = paste0(fmt(muertes, 0), "; ", ft_t(tasa_aj)))
  celda_per <- tasas_per %>%
    filter(indicador %in% ind_tab,
           grepl("^1|^9", periodo)) %>%
    transmute(indicador, sexo,
              col = ifelse(grepl("^1", periodo), "pre", "post"),
              val = paste0(ft_t(tasa_aj), " (", ft_t(li), "–", ft_t(ls), ")"))
  t1 <- bind_rows(celda_anio, celda_per) %>%
    pivot_wider(names_from = col, values_from = val) %>%
    left_join(razon %>% select(indicador, sexo, cambio_pct),
              by = c("indicador", "sexo")) %>%
    mutate(cambio_pct = paste0(ifelse(cambio_pct > 0, "+", ""),
                               fmt(cambio_pct))) %>%
    arrange(factor(indicador, levels = ind_tab), sexo) %>%
    mutate(Causa = ifelse(sexo == "ambos", as.character(indicador), ""),
           Sexo = sx[as.character(sexo)]) %>%
    select(Causa, Sexo, a2013, a2014, a2019, a2025, pre, post, cambio_pct)

  # Filas del índice de especificidad (%), por sexo
  idx_rows <- idx_anio %>% filter(anio %in% anios_tab) %>%
    transmute(sexo, col = paste0("a", anio), val = fmt(100 * idx_dem)) %>%
    bind_rows(idx_per %>% filter(grepl("^1|^9", periodo)) %>%
      transmute(sexo, col = ifelse(grepl("^1", periodo), "pre", "post"),
                val = paste0(fmt(100 * idx_dem), " (", fmt(100 * idx_dem_li),
                             "–", fmt(100 * idx_dem_ls), ")"))) %>%
    pivot_wider(names_from = col, values_from = val) %>%
    left_join(idx_per %>% filter(grepl("^1|^9", periodo)) %>%
                mutate(k = ifelse(grepl("^1", periodo), "pre", "post")) %>%
                select(sexo, k, idx_dem) %>%
                pivot_wider(names_from = k, values_from = idx_dem) %>%
                transmute(sexo, cambio_pct = paste0(
                  ifelse(post > pre, "+", ""), fmt(100 * (post - pre)), " pp")),
              by = "sexo") %>%
    arrange(sexo) %>%
    mutate(Causa = ifelse(sexo == "ambos",
                          "Índice de especificidad de demencia (%)", ""),
           Sexo = sx[as.character(sexo)]) %>%
    select(names(t1))
  t1 <- bind_rows(t1, idx_rows)
  # Tabla 1 en formato de datos (la usa 02_codigo/10_tablas_finales.R)
  write_csv(t1, "04_resultados/tasas_indices/Tabla_1_borrador.csv")

  borde <- fp_border(color = "black", width = 1)
  ft <- flextable(t1) %>%
    set_header_labels(Causa = "Causa", Sexo = "Sexo",
                      a2013 = "2013ª", a2014 = "2014", a2019 = "2019",
                      a2025 = "2025ᵇ",
                      pre = "Pre-GES\nene-2014 a sep-2019",
                      post = "Post-GES\noct-2019 a dic-2025ᵇ",
                      cambio_pct = "Cambio\npost/pre (%)") %>%
    add_header_row(values = c("", "Muertes; tasa ajustada por año",
                              "Tasa ajustada (IC 95 %) por período", ""),
                   colwidths = c(2, 4, 2, 1)) %>%
    font(fontname = "Arial", part = "all") %>% fontsize(size = 8, part = "all") %>%
    bg(bg = "white", part = "all") %>%
    border_remove() %>%
    hline_top(border = borde, part = "header") %>%
    hline_bottom(border = borde, part = "header") %>%
    hline_bottom(border = borde, part = "body") %>%
    align(j = 3:9, align = "center", part = "all") %>%
    padding(padding.top = 1, padding.bottom = 1, part = "all") %>%
    line_spacing(space = 1, part = "all") %>%
    autofit()

  titulo <- paste("Tabla 1. Defunciones y tasas de mortalidad ajustadas por",
                  "edad por demencia, según subtipo y sexo, e índice de",
                  "especificidad diagnóstica. Chile, personas de 40 años o",
                  "más, 2013-2025.")
  notas <- c(
    paste("Tasas por 100.000 personas de 40 años o más, ajustadas por edad",
          "(método directo, población estándar OMS 2000-2025 truncada a ≥40",
          "años); IC 95 % gamma de Fay y Feuer. Las tasas por período son",
          "tasas anuales promedio. Índice de especificidad = (G30 + F01 +",
          "G31.0 + G31.8) / total de demencias; IC 95 % de Wilson. pp:",
          "puntos porcentuales."),
    paste("ª 2013 tiene una codificación distinta (cambio general del DEIS en",
          "enero de 2014) y se presenta solo como referencia."),
    "ᵇ 2024-2025: datos preliminares.",
    paste("Fuente: elaboración propia a partir de defunciones del DEIS",
          "(MINSAL) y estimaciones de población del INE (base 2024)."))
  doc <- read_docx() %>%
    body_set_default_section(prop_section(
      page_size = page_size(orient = "landscape"),
      page_margins = page_mar(top = 1.18, bottom = 1.18,
                              left = 1.18, right = 1.18))) %>%
    body_add_fpar(fpar(ftext(titulo, fp_text(font.family = "Arial",
                                             font.size = 10, bold = TRUE)))) %>%
    body_add_flextable(ft)
  for (n in notas) doc <- body_add_fpar(doc, fpar(ftext(n,
                           fp_text(font.family = "Arial", font.size = 8))))
  print(doc, target = "04_resultados/tasas_indices/Tabla_1_borrador.docx")
  cat("\nTabla 1 (borrador) guardada.\n")
}
