# =============================================================================
# 02_codigo/09_figuras.R
# Etapa 5: Figuras del artículo
# "¿Cambió la garantía explícita cómo Chile diagnostica la demencia? 2013–2025"
#
# Produce (en 04_resultados/figuras/):
#   Figura_1  Tendencias anuales 2013–2025:
#             (A) tasas ajustadas por edad por subtipo de demencia
#             (B) índice de especificidad de demencia y especificidad del ACV
#   Figura_2  Índice de especificidad mensual observado frente al
#             contrafactual sin GES (figura central)
#   Figura_S1 (suplemento) Contrafactual de las tres series modeladas:
#             especificidad de demencia, especificidad del ACV y muertes
#
# Formatos: PDF vectorial (envío), TIFF 600 ppp LZW y PNG 300 ppp (revisión).
# Diseño: escala de grises; las series se distinguen por tipo de línea y
# símbolo (requisito de Cuadernos Médico Sociales: sin colores).
# Convención común a todas las figuras: símbolo lleno = 2013/2014–2023;
# símbolo vacío = 2024–2025 (datos preliminares).
#
# Versión etapa 7: en las Figuras 2 y S1 los puntos observados de 2024–2025
# pasan a ser vacíos y los de 2014–2023 llenos (antes eran todos vacíos).
#
# Entradas (generadas en etapas previas, no se recalcula nada aquí):
#   04_resultados/tasas_indices/tasas_anuales.csv
#   04_resultados/tasas_indices/indice_anual.csv
#   04_resultados/modelos_ITS/sti_series_contrafactual_mensual.csv
#   04_resultados/modelos_ITS/sti_efecto_absoluto_ultimo_anio.csv
#
# Ejecutar desde la raíz del repositorio:  Rscript 02_codigo/09_figuras.R
# Paquetes: ggplot2 (>= 3.4), patchwork, dplyr, readr, scales, ragg
# Codificación: el archivo está en UTF-8 (tildes, ≥, –). En Linux/Mac ejecutar
# con una configuración regional UTF-8 (p. ej. LANG=es_CL.UTF-8); R >= 4.2 en
# Windows ya usa UTF-8.
# =============================================================================

suppressPackageStartupMessages({
  library(ggplot2)
  library(patchwork)
  library(dplyr)
  library(readr)
  library(scales)
})

dir_out <- "04_resultados/figuras"
dir.create(dir_out, showWarnings = FALSE, recursive = TRUE)

# ---- 0. Parámetros generales ------------------------------------------------

# Fuente: Arial (exigida por la revista). Si no está instalada se usa
# Liberation Sans, que tiene las mismas métricas.
fuentes <- systemfonts::system_fonts()$family
fuente  <- if ("Arial" %in% fuentes) "Arial" else "Liberation Sans"

# Ancho útil de la página: 21 cm − 2 × 3 cm de margen = 15 cm
ancho_cm <- 15

# Fechas clave
ges_inicio   <- as.Date("2019-10-01")   # GES N°85 vigente
pand_inicio  <- as.Date("2020-03-01")   # término de pandemia del modelo
pand_fin     <- as.Date("2022-12-31")
prelim_desde <- as.Date("2024-01-01")   # 2024–2025: datos preliminares
# Equivalentes en "año decimal" para las figuras anuales: cada año se dibuja
# en su punto medio (año + 0,5), así oct-2019 = 2019,75 queda bien ubicado.
ges_dec      <- 2019 + 9/12
pand_ini_dec <- 2020 + 2/12
pand_fin_dec <- 2023

# Formatos numéricos en español (coma decimal)
pct  <- label_percent(accuracy = 1, decimal.mark = ",")
num1 <- label_number(accuracy = 1, big.mark = ".", decimal.mark = ",")

# Tema común: blanco, sin grilla de fondo, texto negro
tema <- theme_classic(base_size = 9, base_family = fuente) +
  theme(
    axis.text          = element_text(colour = "black"),
    axis.ticks         = element_line(colour = "black", linewidth = 0.3),
    axis.line          = element_line(colour = "black", linewidth = 0.3),
    legend.position    = "bottom",
    legend.title       = element_blank(),
    legend.key.width   = unit(1.4, "cm"),
    legend.text        = element_text(size = 8),
    legend.margin      = margin(0, 0, 0, 0),
    plot.tag           = element_text(face = "bold", size = 10),
    plot.title         = element_text(size = 9, face = "bold"),
    plot.title.position = "plot",
    strip.background   = element_blank(),
    strip.text         = element_text(face = "bold", size = 9, hjust = 0)
  )

# Capas de referencia: sombreado de pandemia y línea vertical del GES
capas_ref <- function(x_ges, x_p1, x_p2, y_lab = Inf) {
  list(
    annotate("rect", xmin = x_p1, xmax = x_p2, ymin = -Inf, ymax = Inf,
             fill = "grey90", colour = NA),
    geom_vline(xintercept = x_ges, linetype = "dotted", linewidth = 0.4),
    annotate("text", x = x_ges, y = y_lab, label = "GES N°85",
             hjust = 1.08, vjust = 1.4, size = 2.6, family = fuente),
    annotate("text", x = x_p1 + (x_p2 - x_p1) / 2, y = y_lab,
             label = "Pandemia", vjust = 1.4, size = 2.6, family = fuente,
             fontface = "italic")
  )
}

# Guardar en los tres formatos
guardar <- function(p, nombre, alto_cm) {
  ggsave(file.path(dir_out, paste0(nombre, ".pdf")), p, device = cairo_pdf,
         width = ancho_cm, height = alto_cm, units = "cm")
  ggsave(file.path(dir_out, paste0(nombre, ".tiff")), p, device = ragg::agg_tiff,
         width = ancho_cm, height = alto_cm, units = "cm", dpi = 600,
         compression = "lzw")
  ggsave(file.path(dir_out, paste0(nombre, ".png")), p, device = ragg::agg_png,
         width = ancho_cm, height = alto_cm, units = "cm", dpi = 300)
  message("Guardada: ", nombre)
}

# =============================================================================
# 1. FIGURA 1: tendencias anuales
# =============================================================================

tasas  <- read_csv("04_resultados/tasas_indices/tasas_anuales.csv", show_col_types = FALSE)
indice <- read_csv("04_resultados/tasas_indices/indice_anual.csv",  show_col_types = FALSE)

# Comprobaciones de estructura (no suponer: detener si cambió)
stopifnot(
  all(c("indicador", "anio", "sexo", "tasa_aj", "li", "ls") %in% names(tasas)),
  all(c("anio", "idx_dem", "idx_dem_li", "idx_dem_ls",
        "idx_acv", "idx_acv_li", "idx_acv_ls") %in% names(indice)),
  setequal(indice$anio, 2013:2025)
)

# ---- Panel A: tasas ajustadas por subtipo (ambos sexos) ---------------------
# Se muestran el total y los tres subtipos con volumen suficiente.
# Frontotemporal (G31.0) y Lewy y otras (G31.8) tienen tasas < 1 por 100.000:
# quedarían superpuestas en el eje; se informan en la Tabla 1 y el suplemento.
subtipos <- c(
  "Demencia, total"                     = "Demencia, total",
  "Alzheimer (G30)"                     = "Alzheimer (G30)",
  "No especificada (F03, G31.1, G31.9)" = "No especificada (F03, G31.1, G31.9)",
  "Vascular (F01)"                      = "Vascular (F01)"
)
stopifnot(all(names(subtipos) %in% tasas$indicador))

dA <- tasas |>
  filter(sexo == "ambos", indicador %in% names(subtipos)) |>
  mutate(
    serie   = factor(indicador, levels = names(subtipos)),
    x       = anio + 0.5,
    # 2024–2025 son preliminares: símbolo vacío
    prelim  = anio >= 2024,
    # 2013 se dibuja aislado: la codificación de F01 cambió en ene-2014
    # (ver etapa 3); unir 2013 con 2014 sugeriría una caída real.
    tramo   = if_else(anio == 2013, "2013", "2014+")
  )

lineas  <- c("solid", "longdash", "dotted", "dotdash")
simbolos <- c(21, 24, 22, 23)   # círculo, triángulo, cuadrado, rombo (rellenables)

pA <- ggplot(dA, aes(x, tasa_aj, group = interaction(serie, tramo))) +
  capas_ref(ges_dec, pand_ini_dec, pand_fin_dec) +
  geom_line(aes(linetype = serie), linewidth = 0.45) +
  geom_point(aes(shape = serie, fill = prelim), size = 1.6, stroke = 0.4) +
  scale_linetype_manual(values = lineas) +
  scale_shape_manual(values = simbolos) +
  scale_fill_manual(values = c(`FALSE` = "black", `TRUE` = "white"), guide = "none") +
  scale_x_continuous(breaks = seq(2013, 2025, 2) + 0.5,
                     labels = seq(2013, 2025, 2),
                     limits = c(2013, 2026), expand = c(0, 0)) +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.08)),
                     labels = num1) +
  labs(x = NULL, y = "Tasa ajustada por edad\n(por 100.000 personas ≥40 años)",
       linetype = NULL, shape = NULL) +
  guides(linetype = guide_legend(nrow = 2, byrow = TRUE),
         shape    = guide_legend(nrow = 2, byrow = TRUE,
                                 override.aes = list(fill = "black"))) +
  tema

# ---- Panel B: índices de especificidad (demencia y ACV) ---------------------
# Ambos se expresan como "proporción especificada" (más alto = más específico):
#   demencia: (G30 + F01 + G31.0 + G31.8) / total de demencias
#   ACV:      (I60–I63) / (I60–I64) = 1 − proporción de I64
dB <- bind_rows(
  indice |> transmute(anio, valor = idx_dem, li = idx_dem_li, ls = idx_dem_ls,
                      serie = "Demencia: subtipo especificado"),
  indice |> transmute(anio, valor = idx_acv, li = idx_acv_li, ls = idx_acv_ls,
                      serie = "ACV (control): tipo especificado")
) |>
  mutate(
    serie  = factor(serie, levels = c("Demencia: subtipo especificado",
                                      "ACV (control): tipo especificado")),
    x      = anio + 0.5,
    prelim = anio >= 2024,
    tramo  = if_else(anio == 2013, "2013", "2014+")
  )

# Desplazamiento horizontal leve para que los IC de ambas series no se tapen
desp <- position_dodge(width = 0.22)
pB <- ggplot(dB, aes(x, valor, group = interaction(serie, tramo))) +
  capas_ref(ges_dec, pand_ini_dec, pand_fin_dec) +
  geom_errorbar(aes(ymin = li, ymax = ls), width = 0.16, linewidth = 0.3,
                position = desp) +
  geom_line(aes(linetype = serie), linewidth = 0.45, position = desp) +
  geom_point(aes(shape = serie, fill = prelim), size = 1.7, stroke = 0.4,
             position = desp) +
  scale_linetype_manual(values = c("solid", "longdash")) +
  scale_shape_manual(values = c(21, 24)) +
  scale_fill_manual(values = c(`FALSE` = "black", `TRUE` = "white"), guide = "none") +
  scale_x_continuous(breaks = seq(2013, 2025, 2) + 0.5,
                     labels = seq(2013, 2025, 2),
                     limits = c(2013, 2026), expand = c(0, 0)) +
  scale_y_continuous(labels = pct, limits = c(0.50, 0.65),
                     breaks = seq(0.50, 0.65, 0.05)) +
  labs(x = "Año", y = "Defunciones con causa\nespecificada (%)") +
  guides(linetype = guide_legend(nrow = 1),
         shape    = guide_legend(nrow = 1, override.aes = list(fill = "black"))) +
  tema

# Verificación: el eje del panel B debe contener todos los IC
stopifnot(min(dB$li) >= 0.50, max(dB$ls) <= 0.65)

fig1 <- (pA / pB) + plot_annotation(tag_levels = "A") &
  theme(plot.tag = element_text(family = fuente, face = "bold", size = 10))
guardar(fig1, "Figura_1", alto_cm = 17)

# =============================================================================
# 2. FIGURA 2: contrafactual del índice de especificidad de demencia
# =============================================================================

cf  <- read_csv("04_resultados/modelos_ITS/sti_series_contrafactual_mensual.csv",
                show_col_types = FALSE)
efe <- read_csv("04_resultados/modelos_ITS/sti_efecto_absoluto_ultimo_anio.csv",
                show_col_types = FALSE)

stopifnot(
  all(c("mes", "observado", "ajustado", "contrafactual", "contraf_li",
        "contraf_ls", "serie") %in% names(cf)),
  setequal(unique(cf$serie),
           c("Especificidad demencia", "Especificidad ACV", "Muertes por demencia")),
  all(table(cf$serie) == 144)          # ene-2014 a dic-2025
)
cf <- cf |> mutate(mes = as.Date(mes), post = mes >= ges_inicio)

# Prepara una serie en formato largo para dibujar (solo lo que lleva leyenda)
preparar <- function(nombre) {
  d <- cf |> filter(serie == nombre)
  lineas <- bind_rows(
    d |> transmute(mes, valor = ajustado, tipo = "Ajustado por el modelo (con GES)"),
    # El contrafactual coincide con el ajuste antes del GES: se dibuja
    # solo desde oct-2019, donde ambos se separan.
    d |> filter(post) |>
      transmute(mes, valor = contrafactual, tipo = "Contrafactual sin GES (IC 95 %)")
  ) |>
    mutate(tipo = factor(tipo, levels = c("Ajustado por el modelo (con GES)",
                                          "Contrafactual sin GES (IC 95 %)")))
  list(d = d, lineas = lineas)
}

# Etiqueta del efecto absoluto en 2025 (modelo principal), desde el CSV
etiqueta_efecto <- function(resultado, escala = c("pp", "n")) {
  escala <- match.arg(escala)
  e <- efe |> filter(resultado == !!resultado, grepl("^Principal", ventana))
  stopifnot(nrow(e) == 1)
  if (escala == "pp") {
    f <- label_number(accuracy = 0.1, decimal.mark = ",", style_positive = "plus",
                      style_negative = "minus")
    sprintf("%s: %s pp\n(IC 95 %%: %s a %s)", e$anio,
            f(100 * e$diferencia), f(100 * e$dif_li), f(100 * e$dif_ls))
  } else {
    sprintf("%s: %s %%\n(IC 95 %%: %s a %s)", e$anio,
            label_number(accuracy = 1, style_positive = "plus")(100 * (e$razon - 1)),
            label_number(accuracy = 1, style_positive = "plus")(100 * (e$razon_li - 1)),
            label_number(accuracy = 1, style_positive = "plus")(100 * (e$razon_ls - 1)))
  }
}

# y_etiqueta: altura (en unidades del eje) del borde inferior de la etiqueta del
# efecto; se ubica abajo a la derecha, en una zona sin datos.
panel_cf <- function(nombre, ylab, yfmt, etiqueta = NULL, ylim = NULL,
                     y_etiqueta = NULL) {
  p <- preparar(nombre)
  d <- p$d |> mutate(prelim = mes >= prelim_desde)
  g <- ggplot() +
    capas_ref(ges_inicio, pand_inicio, pand_fin) +
    # IC 95 % del contrafactual (gris semitransparente para que se vea
    # el sombreado de la pandemia debajo)
    geom_ribbon(data = d |> filter(post),
                aes(mes, ymin = contraf_li, ymax = contraf_ls),
                fill = "grey55", alpha = 0.35) +
    # Observado mensual: puntos pequeños; llenos = 2014–2023,
    # vacíos = 2024–2025 (preliminares), igual que en la Figura 1
    geom_point(data = d, aes(mes, observado, shape = "Observado (mensual)",
                             fill = prelim),
               size = 0.8, stroke = 0.3, colour = "grey35") +
    geom_line(data = p$lineas, aes(mes, valor, linetype = tipo), linewidth = 0.6) +
    scale_shape_manual(values = c("Observado (mensual)" = 21)) +
    scale_fill_manual(values = c(`FALSE` = "grey35", `TRUE` = "white"), guide = "none") +
    scale_linetype_manual(values = c("solid", "22")) +
    scale_x_date(date_breaks = "2 years", date_labels = "%Y",
                 limits = as.Date(c("2014-01-01", "2026-01-31")),
                 expand = c(0, 0)) +
    scale_y_continuous(labels = yfmt, limits = ylim) +
    labs(x = NULL, y = ylab) +
    guides(shape = guide_legend(order = 1,
                                override.aes = list(size = 1.6, fill = "grey35")),
           linetype = guide_legend(order = 2)) +
    tema +
    theme(plot.margin = margin(5.5, 12, 5.5, 5.5))
  if (!is.null(etiqueta)) {
    # Flecha vertical entre el contrafactual y el ajuste en el último mes,
    # con el efecto absoluto del último año (tomado del CSV de la etapa 4)
    ult <- d |> filter(mes == max(mes))
    g <- g +
      annotate("segment", x = ult$mes + 20, xend = ult$mes + 20,
               y = ult$contrafactual, yend = ult$ajustado,
               arrow = arrow(length = unit(1.4, "mm"), type = "closed"),
               linewidth = 0.35) +
      annotate("text", x = ult$mes - 20, y = y_etiqueta,
               label = etiqueta, hjust = 1, vjust = 0, size = 2.5,
               family = fuente, lineheight = 0.9)
  }
  g
}

lim_dem <- range(cf |> filter(serie == "Especificidad demencia") |>
                   select(observado, contraf_li, contraf_ls))
stopifnot(lim_dem[1] > 0.42)   # el eje desde 40 % no recorta datos y deja
                               # espacio para la etiqueta del efecto
fig2 <- panel_cf("Especificidad demencia",
                 ylab = "Defunciones por demencia con subtipo especificado (%)",
                 yfmt = pct,
                 etiqueta = etiqueta_efecto("Especificidad demencia", "pp"),
                 ylim = c(0.40, ceiling(lim_dem[2] * 20) / 20), y_etiqueta = 0.41) +
  labs(x = "Mes de defunción") +
  theme(legend.box = "vertical", legend.spacing.y = unit(0, "pt"))
guardar(fig2, "Figura_2", alto_cm = 11)

# =============================================================================
# 3. FIGURA S1 (suplemento): las tres series modeladas
# =============================================================================

lim_acv <- range(cf |> filter(serie == "Especificidad ACV") |>
                   select(observado, contraf_li, contraf_ls))
s1a <- panel_cf("Especificidad demencia", "Subtipo especificado (%)", pct,
                etiqueta_efecto("Especificidad demencia", "pp"),
                ylim = c(0.40, ceiling(lim_dem[2] * 20) / 20), y_etiqueta = 0.41) +
  ggtitle("Especificidad de la demencia")
s1b <- panel_cf("Especificidad ACV", "Tipo especificado, I60–I63 (%)", pct,
                etiqueta_efecto("Especificidad ACV (control)", "pp"),
                ylim = c(floor(lim_acv[1] * 20) / 20, ceiling(lim_acv[2] * 20) / 20),
                y_etiqueta = floor(lim_acv[1] * 20) / 20 + 0.01) +
  ggtitle("Control: especificidad del ACV")
s1c <- panel_cf("Muertes por demencia", "Defunciones por mes", num1,
                etiqueta_efecto("Mortalidad por demencia", "n"),
                ylim = c(0, NA), y_etiqueta = 20) +
  ggtitle("Defunciones por demencia (causa básica)") +
  labs(x = "Mes de defunción")

figS1 <- (s1a / s1b / s1c) +
  plot_layout(guides = "collect") +
  plot_annotation(tag_levels = "A") &
  theme(legend.position = "bottom", legend.box = "vertical",
        plot.tag = element_text(family = fuente, face = "bold", size = 10))
guardar(figS1, "Figura_S1", alto_cm = 22)

# =============================================================================
# 4. Datos exactos graficados (para el repositorio y para revisión)
# =============================================================================
write_csv(dA |> select(serie, anio, tasa_aj, li, ls, prelim),
          file.path(dir_out, "datos_figura_1A.csv"))
write_csv(dB |> select(serie, anio, valor, li, ls, prelim),
          file.path(dir_out, "datos_figura_1B.csv"))
write_csv(cf |> filter(serie == "Especificidad demencia") |>
            select(mes, observado, ajustado, contrafactual, contraf_li, contraf_ls, pandemia),
          file.path(dir_out, "datos_figura_2.csv"))

writeLines(capture.output(sessionInfo()), file.path(dir_out, "sessionInfo_09.txt"))
message("Listo. Fuente usada: ", fuente)
