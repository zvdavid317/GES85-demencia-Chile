# =============================================================================
# 02_codigo/15_figuras_r1.R
# Figuras 1 y 2 de la versión revisada (dictamen CMS N°2598).
#
# Cambios respecto de 09_figuras.R:
#   Figura 1B: agrega la especificidad de la diabetes (control principal).
#   Figura 2 : agrega el contrafactual con tendencia previa plana, lo distingue
#              con otro tipo de línea y símbolos, y mueve el recuadro con las
#              diferencias de 2025 a una zona sin pandemia ni datos.
#   Pandemia : trama de líneas diagonales (sin colores ni grises de relleno).
#
# Entradas:
#   04_resultados/tasas_indices/tasas_anuales.csv, indice_anual.csv (etapa 3)
#   04_resultados/revision/A5_conteos_anuales.csv                    (script 11)
#   03_datos/ + funciones de los scripts 08 y 11 (para los contrafactuales)
# Salidas: 04_resultados/figuras_r1/Figura_1.*, Figura_2.* y datos graficados
# Uso: Rscript 02_codigo/15_figuras_r1.R   (desde la raíz del paquete)
# =============================================================================

suppressPackageStartupMessages({
  library(ggplot2); library(patchwork); library(dplyr); library(tidyr); library(readr); library(scales)
})
dir_out <- "04_resultados/figuras_r1"
dir.create(dir_out, showWarnings = FALSE, recursive = TRUE)

fuentes <- systemfonts::system_fonts()$family
fuente  <- if ("Arial" %in% fuentes) "Arial" else "Liberation Sans"   # mismas métricas
ancho_cm <- 15

ges_inicio <- as.Date("2019-10-01"); pand_inicio <- as.Date("2020-03-01")
pand_fin   <- as.Date("2022-12-31"); prelim_desde <- as.Date("2024-01-01")
ges_dec <- 2019 + 9/12; pand_ini_dec <- 2020 + 2/12; pand_fin_dec <- 2023

pct  <- label_percent(accuracy = 1, decimal.mark = ",")
num1 <- label_number(accuracy = 1, big.mark = ".", decimal.mark = ",")
f1   <- function(x) formatC(x, format = "f", digits = 1, decimal.mark = ",")
sg   <- function(x) paste0(ifelse(x >= 0, "+", "−"), f1(abs(x)))

tema <- theme_classic(base_size = 9, base_family = fuente) +
  theme(axis.text = element_text(colour = "black"),
        axis.ticks = element_line(colour = "black", linewidth = 0.3),
        axis.line = element_line(colour = "black", linewidth = 0.3),
        legend.position = "bottom", legend.title = element_blank(),
        legend.key.width = unit(1.4, "cm"), legend.text = element_text(size = 8),
        legend.margin = margin(0, 0, 0, 0),
        plot.tag = element_text(face = "bold", size = 10))

# Trama diagonal del período de pandemia, en unidades de los datos.
# paso = separación horizontal entre líneas; pend = pendiente (unidades y / x).
trama <- function(x0, x1, y0, y1, paso, pend) {
  ini <- seq(x0 - (y1 - y0) / pend, x1, by = paso)
  segs <- lapply(ini, function(a) {
    # recta y = y0 + pend (x − a), recortada al rectángulo
    xa <- max(a, x0, a + 0); xb <- min(x1, a + (y1 - y0) / pend)
    if (xb <= xa) return(NULL)
    data.frame(x = xa, xend = xb, y = y0 + pend * (xa - a), yend = y0 + pend * (xb - a))
  })
  bind_rows(segs) |> mutate(y = pmin(pmax(y, y0), y1), yend = pmin(pmax(yend, y0), y1))
}
capas_ref <- function(x_ges, x_p1, x_p2, y0, y1, paso, es_fecha = FALSE) {
  tr <- trama(as.numeric(x_p1), as.numeric(x_p2), y0, y1, paso,
              pend = (y1 - y0) / (as.numeric(x_p2) - as.numeric(x_p1)) * 1.2)
  if (es_fecha) tr <- mutate(tr, x = as.Date(x, origin = "1970-01-01"),
                             xend = as.Date(xend, origin = "1970-01-01"))
  list(
    geom_segment(data = tr, aes(x = x, xend = xend, y = y, yend = yend),
                 inherit.aes = FALSE, colour = "grey65", linewidth = 0.2),
    geom_vline(xintercept = x_ges, linetype = "dotted", linewidth = 0.4),
    annotate("label", x = x_ges, y = y1, label = "GES N°85", hjust = 1.05, vjust = 1,
             size = 2.6, family = fuente, label.size = 0, fill = "white",
             label.padding = unit(0.6, "mm")),
    annotate("label", x = x_p1 + (x_p2 - x_p1) / 2, y = y1, label = "Pandemia",
             vjust = 1, size = 2.6, family = fuente, fontface = "italic",
             label.size = 0, fill = "white", label.padding = unit(0.6, "mm")))
}
guardar <- function(p, nombre, alto_cm) {
  ggsave(file.path(dir_out, paste0(nombre, ".pdf")), p, device = cairo_pdf,
         width = ancho_cm, height = alto_cm, units = "cm")
  ggsave(file.path(dir_out, paste0(nombre, ".tiff")), p, device = ragg::agg_tiff,
         width = ancho_cm, height = alto_cm, units = "cm", dpi = 600, compression = "lzw")
  ggsave(file.path(dir_out, paste0(nombre, ".png")), p, device = ragg::agg_png,
         width = ancho_cm, height = alto_cm, units = "cm", dpi = 300)
  message("Guardada: ", nombre)
}
wilson <- function(x, n, z = qnorm(0.975)) {
  p <- x / n; c0 <- (p + z^2 / (2 * n)) / (1 + z^2 / n)
  h <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / (1 + z^2 / n)
  cbind(li = c0 - h, ls = c0 + h)
}

# =============================================================================
# 1. FIGURA 1
# =============================================================================
tasas  <- read_csv("04_resultados/tasas_indices/tasas_anuales.csv", show_col_types = FALSE)
indice <- read_csv("04_resultados/tasas_indices/indice_anual.csv", show_col_types = FALSE)
dmc    <- read_csv("04_resultados/revision/A5_conteos_anuales.csv", show_col_types = FALSE)
stopifnot(setequal(indice$anio, 2013:2025), setequal(dmc$anio, 2013:2025))

niveles_A <- c("Demencia, total", "Alzheimer (G30)", "No especificada (F03, G31.1, G31.9)", "Vascular (F01)")
dA <- tasas |> filter(sexo == "ambos", indicador %in% niveles_A) |>
  mutate(serie = factor(indicador, levels = niveles_A), x = anio + 0.5,
         prelim = anio >= 2024, tramo = if_else(anio == 2013, "2013", "2014+"))
yA1 <- ceiling(max(dA$tasa_aj) / 10) * 10
pA <- ggplot(dA, aes(x, tasa_aj, group = interaction(serie, tramo))) +
  capas_ref(ges_dec, pand_ini_dec, pand_fin_dec, 0, yA1, paso = 0.12) +
  geom_line(aes(linetype = serie), linewidth = 0.45) +
  geom_point(aes(shape = serie, fill = prelim), size = 1.6, stroke = 0.4) +
  scale_linetype_manual(values = c("solid", "longdash", "dotted", "dotdash")) +
  scale_shape_manual(values = c(21, 24, 22, 23)) +
  scale_fill_manual(values = c(`FALSE` = "black", `TRUE` = "white"), guide = "none") +
  scale_x_continuous(breaks = seq(2013, 2025, 2) + 0.5, labels = seq(2013, 2025, 2),
                     limits = c(2013, 2026), expand = c(0, 0)) +
  scale_y_continuous(limits = c(0, yA1), expand = c(0, 0), labels = num1) +
  labs(x = NULL, y = "Tasa ajustada por edad\n(por 100.000 personas ≥40 años)") +
  guides(linetype = guide_legend(nrow = 2, byrow = TRUE),
         shape = guide_legend(nrow = 2, byrow = TRUE, override.aes = list(fill = "black"))) +
  tema

ci_dm <- wilson(dmc$E10_E13, dmc$E10_E13 + dmc$E14)
niveles_B <- c("Demencia: subtipo especificado", "Diabetes (control principal): tipo especificado",
               "ACV (control secundario): tipo especificado")
dB <- bind_rows(
  indice |> transmute(anio, valor = idx_dem, li = idx_dem_li, ls = idx_dem_ls, serie = niveles_B[1]),
  dmc |> transmute(anio, valor = E10_E13 / (E10_E13 + E14), li = ci_dm[, "li"], ls = ci_dm[, "ls"],
                   serie = niveles_B[2]),
  indice |> transmute(anio, valor = idx_acv, li = idx_acv_li, ls = idx_acv_ls, serie = niveles_B[3])) |>
  mutate(serie = factor(serie, levels = niveles_B), x = anio + 0.5, prelim = anio >= 2024,
         tramo = if_else(anio == 2013, "2013", "2014+"))
stopifnot(abs(dB$valor[dB$serie == niveles_B[2] & dB$anio == 2014] - 0.5881645) < 1e-6)
yB <- c(floor(min(dB$li) * 20) / 20, ceiling(max(dB$ls) * 20) / 20)
desp <- position_dodge(width = 0.3)
pB <- ggplot(dB, aes(x, valor, group = interaction(serie, tramo))) +
  capas_ref(ges_dec, pand_ini_dec, pand_fin_dec, yB[1], yB[2], paso = 0.12) +
  geom_errorbar(aes(ymin = li, ymax = ls), width = 0.14, linewidth = 0.3, position = desp) +
  geom_line(aes(linetype = serie), linewidth = 0.45, position = desp) +
  geom_point(aes(shape = serie, fill = prelim), size = 1.7, stroke = 0.4, position = desp) +
  scale_linetype_manual(values = c("solid", "dotted", "longdash")) +
  scale_shape_manual(values = c(21, 22, 24)) +
  scale_fill_manual(values = c(`FALSE` = "black", `TRUE` = "white"), guide = "none") +
  scale_x_continuous(breaks = seq(2013, 2025, 2) + 0.5, labels = seq(2013, 2025, 2),
                     limits = c(2013, 2026), expand = c(0, 0)) +
  scale_y_continuous(labels = pct, limits = yB, breaks = seq(yB[1], yB[2], 0.05), expand = c(0, 0)) +
  labs(x = "Año", y = "Defunciones con causa\nespecificada (%)") +
  guides(linetype = guide_legend(ncol = 1), shape = guide_legend(ncol = 1, override.aes = list(fill = "black"))) +
  tema
fig1 <- (pA / pB) + plot_annotation(tag_levels = "A") &
  theme(plot.tag = element_text(family = fuente, face = "bold", size = 10))
guardar(fig1, "Figura_1", alto_cm = 19)
write_csv(dA |> dplyr::select(serie, anio, tasa_aj, li, ls, prelim), file.path(dir_out, "datos_figura_1A.csv"))
write_csv(dB |> dplyr::select(serie, anio, valor, li, ls, prelim), file.path(dir_out, "datos_figura_1B.csv"))

# =============================================================================
# 2. FIGURA 2: contrafactuales mensuales (extrapolado y plano)
# =============================================================================
src08 <- readLines("02_codigo/08_series_interrumpidas.R", encoding = "UTF-8")
eval(parse(text = src08[grep("^INICIO\\s*<-", src08):(grep("^# --- 6\\.", src08) - 1)], encoding = "UTF-8"))
src11 <- readLines("02_codigo/11_analisis_revision.R", encoding = "UTF-8")
eval(parse(text = src11[c(grep("^# Envoltorio de ajustar_logit", src11):grep("^RHS_SIN_PAND", src11),
                          grep("^# --- 1\\. Funciones auxiliares", src11):(grep("^resumen <- list\\(\\)", src11) - 1))],
           encoding = "UTF-8"))
m_dem <- ajustar_logit(datos_bin(d_principal, "dem"))
TT_SEP19 <- meses_entre(INICIO, as.Date("2019-09-01")) / 12
df0_lin <- mutate(m_dem$df, ges = 0L, tpost = 0)
df0_pla <- mutate(m_dem$df, ges = 0L, tpost = 0, tt = ifelse(mes >= F_GES, TT_SEP19, tt))
set.seed(20191001); lin_m <- predecir_cf(m_dem, df0_lin, por = "mes")
set.seed(20191001); pla_m <- predecir_cf(m_dem, df0_pla, por = "mes")
set.seed(20191001); lin_a <- predecir_cf(m_dem, df0_lin, por = "anio") |> filter(anio == 2025)
set.seed(20191001); pla_a <- predecir_cf(m_dem, df0_pla, por = "anio") |> filter(anio == 2025)
# Deben coincidir con A6 (script 11) y con la Tabla 2
stopifnot(abs(lin_a$diferencia - 0.0794045) < 1e-6)
a6 <- read_csv("04_resultados/revision/A6_contrafactual_plano.csv", show_col_types = FALSE) |>
  filter(anio == 2025, grepl("plana", contrafactual_tipo))
stopifnot(abs(pla_a$diferencia - a6$diferencia) < 1e-9)

d2 <- lin_m |> transmute(mes = as.Date(mes), observado, ajustado,
                         cf_lin = contrafactual, cf_lin_li = contraf_li, cf_lin_ls = contraf_ls) |>
  left_join(pla_m |> transmute(mes = as.Date(mes), cf_pla = contrafactual), by = "mes") |>
  mutate(post = mes >= ges_inicio, prelim = mes >= prelim_desde)
stopifnot(nrow(d2) == 144)
write_csv(d2, file.path(dir_out, "datos_figura_2.csv"))

etq <- c(obs = "Observado (mensual)", aj = "Ajustado por el modelo (con GES)",
         lin = "Esperado sin GES: tendencia previa extrapolada (IC 95 %)",
         pla = "Esperado sin GES: tendencia previa plana")
lin_df <- bind_rows(
  d2 |> transmute(mes, valor = ajustado, tipo = etq["aj"]),
  d2 |> filter(post) |> transmute(mes, valor = cf_lin, tipo = etq["lin"]),
  d2 |> filter(post) |> transmute(mes, valor = cf_pla, tipo = etq["pla"])) |>
  mutate(tipo = factor(tipo, levels = etq[c("aj", "lin", "pla")]))
# símbolos sobre la línea plana (enero y julio) para distinguirla sin color
pla_pts <- d2 |> filter(post, format(mes, "%m") %in% c("01", "07")) |>
  transmute(mes, valor = cf_pla, tipo = etq["pla"])

y2 <- c(0.40, ceiling(max(d2$observado, d2$cf_lin_ls) * 20) / 20)
# Las flechas y el recuadro muestran la diferencia PROMEDIO de 2025 (valores anuales del modelo),
# no la de diciembre: se dibujan a la derecha del último mes, entre los valores anuales.
x_fl <- as.Date(c("2026-01-08", "2026-01-28"))
caja <- sprintf("Diferencia promedio en 2025 frente al\nvalor esperado sin GES:\n%s pp (IC 95 %%: %s a %s), tendencia extrapolada\n%s pp (IC 95 %%: %s a %s), tendencia plana",
                sg(100 * lin_a$diferencia), f1(100 * lin_a$dif_li), f1(100 * lin_a$dif_ls),
                sg(100 * pla_a$diferencia), f1(100 * pla_a$dif_li), f1(100 * pla_a$dif_ls))
# Una sola leyenda: tipo de línea y símbolo comparten las mismas categorías
niv <- unname(etq[c("obs", "aj", "lin", "pla")])
v_shape <- setNames(c(21, NA, NA, 2), niv)
v_lt    <- setNames(c("blank", "solid", "22", "longdash"), niv)
fig2 <- ggplot() +
  capas_ref(ges_inicio, pand_inicio, pand_fin, y2[1], y2[2], paso = 30, es_fecha = TRUE) +
  geom_ribbon(data = filter(d2, post), aes(mes, ymin = cf_lin_li, ymax = cf_lin_ls), fill = "grey85") +
  geom_point(data = d2, aes(mes, observado, shape = etq["obs"], fill = prelim),
             size = 0.8, stroke = 0.3, colour = "grey30") +
  geom_line(data = lin_df, aes(mes, valor, linetype = as.character(tipo)), linewidth = 0.55) +
  geom_point(data = pla_pts, aes(mes, valor, shape = tipo), size = 1.5, stroke = 0.5) +
  annotate("segment", x = x_fl[1], xend = x_fl[1], y = lin_a$contrafactual, yend = lin_a$ajustado,
           arrow = arrow(length = unit(1.3, "mm"), type = "closed"), linewidth = 0.35, linetype = "22") +
  annotate("segment", x = x_fl[2], xend = x_fl[2], y = pla_a$contrafactual, yend = pla_a$ajustado,
           arrow = arrow(length = unit(1.3, "mm"), type = "closed"), linewidth = 0.35, linetype = "longdash") +
  annotate("label", x = as.Date("2014-03-01"), y = y2[1] + 0.005, label = caja, hjust = 0, vjust = 0,
           size = 2.4, family = fuente, lineheight = 0.95, label.size = 0, fill = "white") +
  scale_shape_manual(values = v_shape, breaks = niv, limits = niv, name = NULL) +
  scale_linetype_manual(values = v_lt, breaks = niv, limits = niv, name = NULL) +
  scale_fill_manual(values = c(`FALSE` = "grey30", `TRUE` = "white"), guide = "none") +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y",
               limits = as.Date(c("2014-01-01", "2026-02-28")), expand = c(0, 0)) +
  scale_y_continuous(labels = pct, limits = y2, expand = c(0, 0)) +
  labs(x = "Mes de defunción", y = "Defunciones por demencia con subtipo especificado (%)") +
  guides(shape = guide_legend(ncol = 1, override.aes = list(size = c(1.6, NA, NA, 1.6), fill = "grey30")),
         linetype = guide_legend(ncol = 1)) +
  tema + theme(legend.spacing.y = unit(0, "pt"), plot.margin = margin(5.5, 14, 5.5, 5.5))
guardar(fig2, "Figura_2", alto_cm = 12)
writeLines(capture.output(sessionInfo()), file.path(dir_out, "sessionInfo_15.txt"))
message("Listo. Fuente: ", fuente, ". 2025: extrapolada ", f1(100 * lin_a$diferencia),
        " pp; plana ", f1(100 * pla_a$diferencia), " pp")
