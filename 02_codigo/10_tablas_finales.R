# =============================================================================
# 02_codigo/10_tablas_finales.R
# Tablas finales del artículo y del material suplementario en formato de datos
# "¿Cambió la garantía explícita cómo Chile diagnostica la demencia? 2013–2025"
#
# No estima nada nuevo: reúne y da formato a salidas de los scripts 05 a 08 y a
# las bases de 03_datos, para que cada cifra de las tablas del manuscrito y del
# suplemento tenga un archivo de datos trazable.
#
# Entradas:
#   04_resultados/tasas_indices/Tabla_1_borrador.csv          (07_tasas_ajustadas.R)
#   04_resultados/modelos_ITS/Tabla_2_borrador.csv            (08_series_interrumpidas.R)
#   04_resultados/modelos_ITS/sti_efectos_principal_y_sensibilidad.csv
#   04_resultados/modelos_ITS/sti_verificaciones_suplemento.csv
#   04_resultados/frecuencias_codigos/frecuencias_codigos_def_anual_ancha.csv
#   04_resultados/control_calidad/qc_defunciones_por_anio.csv (03_defunciones.R)
#   04_resultados/control_calidad/qc_egresos_por_anio.csv     (04_egresos.R)
#   03_datos/ges85_trimestral.csv                             (02_poblacion_ges.R)
#   03_datos/defunciones_limpias.rds                          (03_defunciones.R)
#
# Salidas (04_resultados/tablas/):
#   Tabla_1.csv, Tabla_2.csv, Tabla_S1_codigos_CIE10.csv,
#   Tabla_S2_frecuencias_codigos.csv, Tabla_S3_control_calidad.csv,
#   Tabla_S4_casos_GES_trimestral.csv, Tabla_S5_egresos.csv,
#   Tabla_S6_sensibilidad.csv y Tablas_manuscrito_y_suplemento.xlsx (una hoja
#   por tabla). Los CSV usan coma como separador y UTF-8.
#
# Ejecutar desde la raíz del paquete:  Rscript 02_codigo/10_tablas_finales.R
# Paquetes: dplyr, tidyr, readr, writexl
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(readr)
})
SAL <- "04_resultados/tablas"
dir.create(SAL, showWarnings = FALSE, recursive = TRUE)

# Redondeo "hacia arriba en el 5" (el habitual en las publicaciones), aplicado
# sobre el valor ya guardado en el CSV; coma decimal.
r_up <- function(x, d = 2) {
  y <- floor(abs(x) * 10^d + 0.5 + 1e-9) / 10^d * sign(x)
  formatC(y, format = "f", digits = d, decimal.mark = ",")
}
miles <- function(x) formatC(x, format = "d", big.mark = ".")

# ---- Tabla 1 y Tabla 2 (ya formateadas por los scripts 07 y 08) ---------------
t1 <- read_csv("04_resultados/tasas_indices/Tabla_1_borrador.csv",
               show_col_types = FALSE, col_types = cols(.default = "c"))
names(t1) <- c("Causa", "Sexo", "2013 (muertes; tasa)", "2014 (muertes; tasa)",
               "2019 (muertes; tasa)", "2025 (muertes; tasa)",
               "Pre-GES ene-2014 a sep-2019, tasa (IC 95 %)",
               "Post-GES oct-2019 a dic-2025, tasa (IC 95 %)",
               "Cambio post/pre (%)")
t2 <- read_csv("04_resultados/modelos_ITS/Tabla_2_borrador.csv",
               show_col_types = FALSE, col_types = cols(.default = "c"))

# ---- Tabla S1: definiciones CIE-10 (protocolo del estudio) -------------------
s1 <- tribble(
  ~grupo, ~codigos_CIE10, ~uso,
  "Alzheimer", "G30 (G30.0–G30.9)", "Numerador del índice y de la proporción de Alzheimer",
  "Vascular", "F01", "Numerador del índice",
  "Frontotemporal", "G31.0", "Numerador del índice",
  "Lewy y otras degenerativas especificadas", "G31.8", "Numerador del índice",
  "No especificada", "F03, G31.1, G31.9", "Solo denominador del índice",
  "Códigos asterisco", "F00, F02", "No válidos como causa básica; ninguno en 2013–2025 (egresos: F00 con Alzheimer, F02.0 con frontotemporal, F02.1–F02.4 y F02.8 como demencia en otras enfermedades)",
  "ACV especificado", "I60, I61, I62, I63", "Numerador del índice control",
  "ACV no especificado", "I64", "Solo denominador del índice control",
  "COVID-19", "U07.1, U07.2", "Descriptivo",
  "Senilidad", "R54", "Verificación: se suma al denominador del índice",
  "Enfermedad de Binswanger", "I67.3", "Revisado en la Tabla S2; no entra en los índices",
  "Excluidos por protocolo", "F05.0, F05.9, F06.7, G31.2, F10.6, F10.7, A81.0, G10", "No se consideran demencia; frecuencia en la Tabla S2"
)

# ---- Tabla S2: frecuencia anual de cada código observado ---------------------
fr <- read_csv("04_resultados/frecuencias_codigos/frecuencias_codigos_def_anual_ancha.csv",
               show_col_types = FALSE)
punto <- function(c4) {           # G300 -> G30.0 ; F03X -> F03 ; G10X -> G10
  ifelse(substr(c4, 4, 4) == "X", substr(c4, 1, 3),
         paste0(substr(c4, 1, 3), ".", substr(c4, 4, 4)))
}
s2 <- fr %>% filter(seccion == "protocolo", total > 0) %>%
  transmute(grupo, codigo = punto(causa4), descripcion,
            across(as.character(2013:2025)), total, patron)
stopifnot(nrow(s2) == 56)

# ---- Tabla S3: registros y control de calidad por año ------------------------
qc <- read_csv("04_resultados/control_calidad/qc_defunciones_por_anio.csv",
               show_col_types = FALSE)
def <- readRDS("03_datos/defunciones_limpias.rds")
covid <- def %>% group_by(anio) %>%
  summarise(covid_todas_edades = sum(substr(causa4, 1, 3) == "U07", na.rm = TRUE),
            .groups = "drop")
s3 <- qc %>% left_join(covid, by = "anio") %>%
  transmute(anio, registros_todas_edades = total_defunciones,
            defunciones_40mas = def_40mas, pct_R00_R99_40mas = pct_mal_def_R_40mas,
            demencias_40mas, indice_demencia_pct = 100 * indice_especificidad_dem,
            indice_acv_pct = 100 * indice_especificidad_acv, R54_40mas = r54_40mas,
            covid_todas_edades)
stopifnot(sum(s3$defunciones_40mas) == 1412448, sum(s3$demencias_40mas) == 61105)

# ---- Tabla S4: casos GES N°85 por trimestre ----------------------------------
s4 <- read_csv("03_datos/ges85_trimestral.csv", show_col_types = FALSE) %>%
  filter(acum_total > 0) %>%
  select(anio, trimestre, fecha_corte_fonasa, fecha_corte_isapre,
         nuevos_trim_fonasa, nuevos_trim_isapre, nuevos_trim_total,
         acum_fonasa, acum_isapre, acum_total)
stopifnot(tail(s4$acum_total, 1) == 159748)

# ---- Tabla S5: egresos hospitalarios ----------------------------------------
s5 <- read_csv("04_resultados/control_calidad/qc_egresos_por_anio.csv",
               show_col_types = FALSE) %>%
  transmute(anio, egresos_40mas, demencias_40mas, dem_especificas_40mas,
            indice_demencia_pct = round(100 * dem_especificas_40mas / demencias_40mas, 1),
            pct_demencias_ocultas = pct_dem_ocultas, acv_40mas)

# ---- Tabla S6: cambio de pendiente según el análisis -------------------------
efe <- bind_rows(
  read_csv("04_resultados/modelos_ITS/sti_efectos_principal_y_sensibilidad.csv", show_col_types = FALSE),
  read_csv("04_resultados/modelos_ITS/sti_verificaciones_suplemento.csv", show_col_types = FALSE)) %>%
  filter(grepl("^Cambio de pendiente", termino))
celda <- function(res, ven, d = 2) {
  x <- efe %>% filter(resultado == res, ventana == ven)
  if (nrow(x) != 1) return("—")
  paste0(r_up(x$est, d), " (", r_up(x$li, d), "–", r_up(x$ls, d), ")")
}
D <- "Especificidad demencia"; C <- "Contraste demencia / ACV"; M <- "Mortalidad por demencia"
P <- "Principal (2014–2025)"
filas <- list(
  c("Modelo principal (ene-2014 a dic-2025)", celda(D, P), celda(C, P), celda(M, P)),
  c("Sin 2024–2025 (preliminares)", celda(D, "Sensibilidad: sin 2024–2025"), celda(C, "Sensibilidad: sin 2024–2025"), celda(M, "Sensibilidad: sin 2024–2025")),
  c("Sin 2020–2021 (pandemia)", celda(D, "Sensibilidad: sin 2020–2021"), celda(C, "Sensibilidad: sin 2020–2021"), celda(M, "Sensibilidad: sin 2020–2021")),
  c("Desde 2013, con escalón en ene-2014", celda(D, "Verificación: desde 2013 + escalón ene-2014"), "—", celda(M, "Verificación: desde 2013 + escalón ene-2014")),
  c("R54 incluido", celda("Especificidad demencia (R54 en denominador)", "Verificación: definición con R54"), "—", celda("Mortalidad por demencia + R54", "Verificación: definición con R54")),
  c("Tendencia previa desde ene-2016", celda(D, "Verificación: inicio en 2016"), "—", celda(M, "Verificación: inicio en 2016")),
  c("Tendencia previa desde ene-2017", celda(D, "Verificación: inicio en 2017"), "—", celda(M, "Verificación: inicio en 2017", 3)),
  c("Driscoll–Kraay con rezago de 12 meses", celda(D, "Verificación: Driscoll–Kraay con L = 12"), "—", celda(M, "Verificación: Driscoll–Kraay con L = 12")),
  c("Errores estándar sin corrección", celda(D, "Verificación: EE binomiales sin corrección"), "—", "—"),
  c("Mujeres", celda(D, "Estratificado: mujer"), "—", celda(M, "Estratificado: mujer")),
  c("Hombres", celda(D, "Estratificado: hombre"), "—", celda(M, "Estratificado: hombre")),
  c("Proporción de Alzheimer (secundario)", celda("Proporción de Alzheimer", "Secundario"), "—", "—"))
s6 <- as_tibble(do.call(rbind, filas), .name_repair = "minimal")
names(s6) <- c("analisis", "especificidad_demencia_OR", "demencia_vs_ACV_razon_OR",
               "mortalidad_demencia_IRR")

# ---- Guardar ----------------------------------------------------------------
tablas <- list(Tabla_1 = t1, Tabla_2 = t2, Tabla_S1_codigos_CIE10 = s1,
               Tabla_S2_frecuencias_codigos = s2, Tabla_S3_control_calidad = s3,
               Tabla_S4_casos_GES_trimestral = s4, Tabla_S5_egresos = s5,
               Tabla_S6_sensibilidad = s6)
for (n in names(tablas)) write_csv(tablas[[n]], file.path(SAL, paste0(n, ".csv")))
if (requireNamespace("writexl", quietly = TRUE)) {
  names(tablas) <- substr(names(tablas), 1, 31)   # límite de Excel
  writexl::write_xlsx(tablas, file.path(SAL, "Tablas_manuscrito_y_suplemento.xlsx"))
}
cat("Tablas finales guardadas en", SAL, "\n")
print(s6, width = 200)
