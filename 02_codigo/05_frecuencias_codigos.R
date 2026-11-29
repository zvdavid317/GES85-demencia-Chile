# =============================================================================
# 02_codigo/05_frecuencias_codigos.R  —  ETAPA 2
# Tabla de frecuencias de códigos CIE-10 por año y revisión de quiebres de
# codificación en las series de demencia y ACV.
#
# Proyecto: ¿Cambió la garantía explícita cómo Chile diagnostica la demencia?
#           Chile, 2013–2025 (GES N°85, vigente desde el 1-oct-2019).
#
# Entradas (productos de la Etapa 1):
#   03_datos/defunciones_limpias.rds      microdatos de defunciones 2013–2025
#   03_datos/poblacion_mensual_40mas.csv  tiempo-persona mensual ≥40
#   03_datos/egresos_anuales_40mas.csv    egresos anuales ≥40 por GRUPO
#   04_resultados/control_calidad/qc_defunciones_por_anio.csv     control cruzado de totales
#   02_codigo/00_funciones_cie10.R                        normalización y grupos CIE-10
#
# Salidas: carpeta 04_resultados/frecuencias_codigos/ (ver lista al final del script).
#
# Qué hace:
#   1. Tabla anual (2013–2025, ≥40 años) de cada código de 4 caracteres de
#      demencia, ACV I60–I64, sensibilidad (R54, I67.3) y exclusión, con su
#      grupo y una etiqueta automática de patrón (aparece, desaparece, cambio
#      brusco). Se agregan, solo en el CSV, códigos "vecinos" fuera del
#      protocolo (F04–F09, I67, I69) para ver hacia dónde se mueven muertes.
#   2. Quiebre de F01 (demencia vascular) en 2013: serie mensual, códigos
#      marcadores de un cambio general de codificación, posibles destinos y
#      efecto de cada opción de modelado sobre la tendencia previa al GES.
#   3. Quiebres en las series mensuales: barrido local de cambios de nivel
#      (ventanas de ±24 meses, umbral de Bonferroni) + cambios de nivel en
#      fechas preespecificadas + pandemia observada frente a esperada.
#   4. R54, F06.7 y F05.9 frente a las demencias: momento de los cambios e
#      índices recalculados.
#   5. Egresos (diagnóstico principal, anual): resumen por grupo. La base
#      limpia de egresos NO tiene códigos de 4 caracteres; la tabla por código
#      requiere un script aparte con los ZIP originales (no incluido en el paquete final).
#
# Ejecutar desde la carpeta raíz:  Rscript 02_codigo/05_frecuencias_codigos.R
# (con una configuración regional UTF-8; en Linux sin ella: LANG=C.UTF-8 Rscript ...)
# Paquetes: dplyr, tidyr, readr, flextable, officer. Probado con R 4.3.3.
# Tiempo aproximado: 1 minuto.
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(readr)
  library(flextable); library(officer)
})
source("02_codigo/00_funciones_cie10.R")
set.seed(20191001)                     # semilla fija: resultados reproducibles

SAL <- "04_resultados/frecuencias_codigos"
FIG <- file.path(SAL, "figuras_diagnostico")
dir.create(FIG, recursive = TRUE, showWarnings = FALSE)

# Fechas clave (primer mes de cada período)
F_GES      <- as.Date("2019-10-01")    # GES N°85 vigente desde el 1-oct-2019
F_PAND_INI <- as.Date("2020-03-01")    # pandemia según protocolo: mar-2020 a dic-2022
F_PAND_FIN <- as.Date("2022-12-01")

# =============================================================================
# 0. Datos
# =============================================================================
def <- readRDS("03_datos/defunciones_limpias.rds")
def40 <- def %>% filter(edad_40mas %in% TRUE)          # ≥40 años con edad conocida
cat("Defunciones totales:", nrow(def), " | ≥40 años:", nrow(def40), "\n")

# Control cruzado con la Etapa 1: el total anual de demencias debe coincidir.
qc1 <- read_csv("04_resultados/control_calidad/qc_defunciones_por_anio.csv", show_col_types = FALSE)
chk <- def40 %>% filter(grupo_causa %in% GRUPOS_DEMENCIA_DEF) %>% count(anio, name = "dem_etapa2")
print(chk)
cat("Columnas del QC de la Etapa 1:", paste(names(qc1), collapse = ", "), "\n")

# =============================================================================
# 1. TABLA ANUAL DE FRECUENCIAS POR CÓDIGO
# =============================================================================
# Códigos del protocolo (por prefijo) y códigos vecinos de contexto.
es_protocolo <- function(c4) {
  c3 <- substr(c4, 1, 3)
  c3 %in% c("F00", "F01", "F02", "F03", "G30", "I60", "I61", "I62", "I63", "I64",
            "R54", "G10") |
    c4 %in% c("G310", "G311", "G312", "G318", "G319", "I673",
              "F050", "F059", "F067", "F106", "F107", "A810")
}
es_contexto <- function(c4) {
  c3 <- substr(c4, 1, 3)
  !es_protocolo(c4) & (c3 %in% c("F04", "F05", "F06", "F07", "F09", "I67", "I69") |
                         substr(c4, 1, 3) == "G31")
}

# Descripciones abreviadas CIE-10 (OPS, versión en español).
desc4 <- c(
  F000 = "Demencia en EA de comienzo temprano", F001 = "Demencia en EA de comienzo tardío",
  F009 = "Demencia en EA, no especificada",
  F010 = "Demencia vascular de comienzo agudo", F011 = "Demencia vascular por infartos múltiples",
  F012 = "Demencia vascular subcortical", F013 = "Demencia vascular mixta, cortical y subcortical",
  F018 = "Otras demencias vasculares", F019 = "Demencia vascular, no especificada",
  F03X = "Demencia, no especificada",
  G300 = "EA de comienzo temprano", G301 = "EA de comienzo tardío", G308 = "Otros tipos de EA",
  G309 = "EA, no especificada",
  G310 = "Atrofia cerebral circunscrita (frontotemporal)",
  G311 = "Degeneración cerebral senil, NCOP",
  G312 = "Degeneración del sistema nervioso debida al alcohol",
  G318 = "Otras enf. degenerativas especificadas del SN (incl. Lewy)",
  G319 = "Degeneración del sistema nervioso, no especificada",
  F050 = "Delirium no superpuesto a demencia", F059 = "Delirium, no especificado",
  F067 = "Trastorno cognoscitivo leve",
  F106 = "Síndrome amnésico por alcohol", F107 = "Trastorno residual y de comienzo tardío por alcohol",
  A810 = "Enfermedad de Creutzfeldt-Jakob", G10X = "Enfermedad de Huntington",
  R54X = "Senilidad", I673 = "Leucoencefalopatía vascular progresiva (Binswanger)",
  I600 = "HSA de sifón y bifurcación carotídea", I601 = "HSA de arteria cerebral media",
  I602 = "HSA de arteria comunicante anterior", I603 = "HSA de arteria comunicante posterior",
  I604 = "HSA de arteria basilar", I605 = "HSA de arteria vertebral",
  I606 = "HSA de otras arterias intracraneales", I607 = "HSA de arteria intracraneal no especificada",
  I608 = "Otras hemorragias subaracnoideas", I609 = "HSA, no especificada",
  I610 = "Hemorragia intraencefálica hemisférica subcortical",
  I611 = "Hemorragia intraencefálica hemisférica cortical",
  I612 = "Hemorragia intraencefálica hemisférica, no especificada",
  I613 = "Hemorragia intraencefálica en tronco encefálico",
  I614 = "Hemorragia intraencefálica cerebelosa", I615 = "Hemorragia intraencefálica intraventricular",
  I616 = "Hemorragia intraencefálica de localización múltiple",
  I618 = "Otras hemorragias intraencefálicas", I619 = "Hemorragia intraencefálica, no especificada",
  I620 = "Hemorragia subdural no traumática", I621 = "Hemorragia extradural no traumática",
  I629 = "Hemorragia intracraneal no traumática, no especificada",
  I630 = "Infarto cerebral por trombosis de arterias precerebrales",
  I631 = "Infarto cerebral por embolia de arterias precerebrales",
  I632 = "Infarto cerebral por oclusión/estenosis no esp. de arterias precerebrales",
  I633 = "Infarto cerebral por trombosis de arterias cerebrales",
  I634 = "Infarto cerebral por embolia de arterias cerebrales",
  I635 = "Infarto cerebral por oclusión/estenosis no esp. de arterias cerebrales",
  I636 = "Infarto cerebral por trombosis de venas cerebrales, no piógeno",
  I638 = "Otros infartos cerebrales", I639 = "Infarto cerebral, no especificado",
  I64X = "ACV no especificado como hemorrágico o isquémico",
  I10X = "Hipertensión esencial (primaria)",
  I110 = "Enfermedad cardíaca hipertensiva con insuficiencia cardíaca",
  I119 = "Enfermedad cardíaca hipertensiva sin insuficiencia cardíaca",
  # Códigos marcadores del cambio general de codificación de 2014 (punto 2b)
  I48X = "Fibrilación y aleteo auricular (sin subcategoría)",
  I489 = "Fibrilación y aleteo auricular, no especificado",
  C97X = "Tumores malignos de sitios múltiples independientes (primarios)",
  I251 = "Enfermedad cardíaca aterosclerótica",
  I259 = "Enfermedad isquémica crónica del corazón, no especificada",
  E116 = "DM no insulinodependiente con otras complicaciones especificadas",
  E119 = "DM no insulinodependiente sin mención de complicación",
  E146 = "DM no especificada con otras complicaciones especificadas",
  E149 = "DM no especificada sin mención de complicación",
  I500 = "Insuficiencia cardíaca congestiva", I509 = "Insuficiencia cardíaca, no especificada",
  R98X = "Muerte sin asistencia")
desc3 <- c(F04 = "Síndrome amnésico orgánico (categoría F04)",
           F05 = "Delirium (categoría F05)",
           F06 = "Otros trastornos mentales por lesión o disfunción cerebral (categoría F06)",
           F07 = "Trastornos de personalidad por enf. cerebral (categoría F07)",
           F09 = "Trastorno mental orgánico, no especificado (categoría F09)",
           G31 = "Otras enf. degenerativas del SN (categoría G31)",
           I67 = "Otras enfermedades cerebrovasculares (categoría I67)",
           I69 = "Secuelas de enfermedad cerebrovascular (categoría I69)")
describir <- function(c4) {
  d <- unname(desc4[c4])
  falta <- is.na(d)
  d[falta] <- paste0(unname(desc3[substr(c4[falta], 1, 3)]), ", subcategoría ", c4[falta])
  d
}

# Grupo legible para la tabla del suplemento
etiqueta_grupo <- c(
  dem_alzheimer = "Demencia: Alzheimer", dem_vascular = "Demencia: vascular",
  dem_frontotemporal = "Demencia: frontotemporal",
  dem_lewy_otras_degenerativas = "Demencia: Lewy y otras degenerativas",
  dem_no_especificada = "Demencia: no especificada",
  dem_asterisco_revisar = "Demencia: código asterisco (no válido como causa básica)",
  acv_especificado = "ACV especificado (I60–I63)", acv_no_especificado = "ACV no especificado (I64)",
  sens_senilidad_R54 = "Sensibilidad: senilidad", sens_binswanger_I673 = "Sensibilidad: Binswanger",
  excluido_protocolo = "Excluido por protocolo", otra_causa = "Contexto (fuera del protocolo)",
  mal_definida_R = "Contexto (fuera del protocolo)")
orden_grupo <- names(etiqueta_grupo)

anios <- 2013:2025
frec_larga <- def40 %>%
  filter(!is.na(causa4), es_protocolo(causa4) | es_contexto(causa4)) %>%
  count(anio, causa4, grupo_causa, name = "n") %>%
  complete(nesting(causa4, grupo_causa), anio = anios, fill = list(n = 0L)) %>%
  mutate(seccion = ifelse(es_protocolo(causa4), "protocolo", "contexto"),
         descripcion = describir(causa4),
         grupo = unname(etiqueta_grupo[grupo_causa]))

# --- Etiqueta automática de patrón por código -------------------------------
# Reglas (se aplican en este orden; son una ayuda de lectura, no una prueba):
#   "escaso"         < 20 muertes en todo el período
#   "aparece"        ≤ 1 por año en 2013–2014 y ≥ 10 en algún año posterior
#   "desaparece"     ≥ 5 en 2013 o 2014 y 0 en todos los años desde 2016
#   "cambio brusco"  algún par de años consecutivos con razón ≥ 2 o ≤ 0,5 y
#                    una diferencia absoluta de al menos 15 muertes
#   "estable"        el resto
patron <- frec_larga %>% arrange(causa4, anio) %>% group_by(causa4) %>%
  summarise(
    total = sum(n),
    primer_anio_con_casos = suppressWarnings(min(anio[n > 0])),
    ultimo_anio_con_casos = suppressWarnings(max(anio[n > 0])),
    anios_en_cero = sum(n == 0),
    max_cambio = {  # mayor cambio relativo entre años consecutivos con diferencia ≥ 15
      a <- head(n, -1); b <- tail(n, -1); r <- (b + 0.5) / (a + 0.5)
      ok <- abs(b - a) >= 15
      if (any(ok)) { i <- which(ok)[which.max(abs(log(r[ok])))]
        sprintf("%d→%d: %d→%d", anios[i], anios[i + 1], a[i], b[i]) } else NA_character_ },
    brusco = { a <- head(n, -1); b <- tail(n, -1); r <- (b + 0.5) / (a + 0.5)
      any(abs(b - a) >= 15 & (r >= 2 | r <= 0.5)) },
    aparece = all(n[anio <= 2014] <= 1) & any(n[anio > 2014] >= 10),
    desaparece = any(n[anio <= 2014] >= 5) & all(n[anio >= 2016] == 0),
    .groups = "drop") %>%
  mutate(patron = case_when(total < 20 ~ "escaso", aparece ~ "aparece",
                            desaparece ~ "desaparece", brusco ~ "cambio brusco",
                            TRUE ~ "estable")) %>%
  select(-brusco, -aparece, -desaparece)

frec_ancha <- frec_larga %>%
  pivot_wider(id_cols = c(seccion, grupo_causa, grupo, causa4, descripcion),
              names_from = anio, values_from = n) %>%
  left_join(patron, by = "causa4") %>%
  mutate(o = match(grupo_causa, orden_grupo)) %>%
  arrange(seccion != "protocolo", o, causa4) %>% select(-o)

write_csv(frec_larga, file.path(SAL, "frecuencias_codigos_def_anual_larga.csv"))
write_csv(frec_ancha, file.path(SAL, "frecuencias_codigos_def_anual_ancha.csv"))

# Totales por grupo y año (para leer junto a la tabla)
tot_grupo <- def40 %>%
  mutate(grupo_causa = ifelse(causa4 %in% c("F059", "F067"), paste0("excl_", causa4), grupo_causa)) %>%
  count(anio, grupo_causa) %>% pivot_wider(names_from = anio, values_from = n, values_fill = 0)
write_csv(tot_grupo, file.path(SAL, "totales_por_grupo_def_anual.csv"))

# --- Versión para el suplemento (Word, tabla de tres líneas, sin grises) ----
sup <- frec_ancha %>% filter(seccion == "protocolo") %>%
  mutate(Código = ifelse(substr(causa4, 4, 4) == "X", substr(causa4, 1, 3),
                         paste0(substr(causa4, 1, 3), ".", substr(causa4, 4, 4)))) %>%
  select(Grupo = grupo, Código, Descripción = descripcion, all_of(as.character(anios)),
         Total = total, Patrón = patron)
set_flextable_defaults(big.mark = ".", decimal.mark = ",", font.family = "Arial")
ft <- flextable(sup) %>% colformat_int(big.mark = ".") %>% colformat_double(big.mark = ".", digits = 0) %>%
  merge_v(j = "Grupo") %>% valign(j = "Grupo", valign = "top") %>%
  border_remove() %>%
  hline_top(part = "header", border = fp_border(width = 1)) %>%
  hline_bottom(part = "header", border = fp_border(width = 1)) %>%
  hline_bottom(part = "body", border = fp_border(width = 1)) %>%
  font(fontname = "Arial", part = "all") %>% fontsize(size = 6.5, part = "all") %>%
  bold(part = "header") %>% align(j = 4:(ncol(sup) - 1), align = "right", part = "all") %>%
  align(j = "Patrón", align = "left", part = "all") %>% padding(j = "Patrón", padding.left = 6, part = "all") %>%
  padding(padding.top = 0, padding.bottom = 0, part = "all") %>% line_spacing(space = 1, part = "all") %>%
  width(j = "Grupo", width = 1.0) %>% width(j = "Código", width = 0.48) %>%
  width(j = "Descripción", width = 1.64) %>% width(j = as.character(anios), width = 0.4) %>%
  width(j = "Total", width = 0.5) %>% width(j = "Patrón", width = 0.68) %>%
  set_table_properties(layout = "fixed")
# Página horizontal (carta) con márgenes de 2 cm para que quepan los 13 años
seccion_h <- prop_section(page_size = page_size(orient = "landscape"),
                          page_margins = page_mar(top = 0.79, bottom = 0.79, left = 0.79, right = 0.79,
                                                         header = 0.3, footer = 0.3, gutter = 0))
doc <- read_docx() %>% body_set_default_section(seccion_h) %>%
  body_add_fpar(fpar(ftext("Tabla S2. Defunciones de personas de 40 años y más por código CIE-10 de causa básica (4 caracteres) y año. Chile, 2013–2025.",
                            fp_text(font.family = "Arial", font.size = 9, bold = TRUE)))) %>%
  body_add_flextable(ft) %>%
  body_add_fpar(fpar(ftext(paste0(
    "Fuente: elaboración propia a partir de los microdatos de defunciones del DEIS, MINSAL. ",
    "2024 y 2025 son cifras preliminares. Se muestran solo los códigos observados al menos una vez. ",
    "EA: enfermedad de Alzheimer; HSA: hemorragia subaracnoidea; SN: sistema nervioso; NCOP: no clasificada en otra parte. ",
    "Patrón: escaso (<20 en el período); aparece (≤1 por año en 2013–2014 y ≥10 en algún año posterior); desaparece (≥5 en 2013–2014 y 0 desde 2016); ",
    "cambio brusco (razón ≥2 o ≤0,5 entre años consecutivos y diferencia de ≥15 muertes). ",
    "Lugar de inserción: Material suplementario."), fp_text(font.family = "Arial", font.size = 7))))
print(doc, target = file.path(SAL, "Tabla_S2_frecuencias_codigos_borrador.docx"))

# =============================================================================
# Series mensuales (base común de los puntos 2 a 4)
# Se excluyen los registros sin mes o sin sexo, igual que la base mensual de la
# Etapa 1. Denominador: tiempo-persona mensual de la población ≥40 (offset).
# =============================================================================
pob <- read_csv("03_datos/poblacion_mensual_40mas.csv", show_col_types = FALSE) %>%
  group_by(mes = as.Date(mes)) %>% summarise(pt = sum(personas_anio), .groups = "drop")

dm <- def40 %>% filter(!is.na(mes), !is.na(sexo)) %>%
  mutate(fecha = as.Date(sprintf("%d-%02d-01", anio, mes)), c3 = substr(causa4, 1, 3))

serie <- dm %>% group_by(mes = fecha) %>% summarise(
  total40       = n(),
  dem_total     = sum(grupo_causa %in% GRUPOS_DEMENCIA_DEF),
  dem_especif   = sum(grupo_causa %in% GRUPOS_DEMENCIA_ESPECIFICA),
  alzheimer     = sum(grupo_causa == "dem_alzheimer"),
  vascular      = sum(grupo_causa == "dem_vascular"),
  frontotemporal = sum(grupo_causa == "dem_frontotemporal"),
  lewy_otras    = sum(grupo_causa == "dem_lewy_otras_degenerativas"),
  no_especificada = sum(grupo_causa == "dem_no_especificada"),
  acv_esp       = sum(grupo_causa == "acv_especificado"),
  acv_noesp     = sum(grupo_causa == "acv_no_especificado"),
  R54           = sum(causa4 %in% "R54X"),
  F067          = sum(causa4 %in% "F067"),
  F059          = sum(causa4 %in% "F059"),
  F069          = sum(causa4 %in% "F069"),
  mal_def_R     = sum(grupo_causa == "mal_definida_R"),
  covid         = sum(grupo_causa == "covid19"),
  .groups = "drop") %>%
  left_join(pob, by = "mes") %>%
  mutate(acv_total = acv_esp + acv_noesp,
         dem_sinF01 = dem_total - vascular, esp_sinF01 = dem_especif - vascular,
         idx_dem = dem_especif / dem_total, idx_acv = acv_esp / acv_total,
         prop_alz = alzheimer / dem_total,
         t = as.integer(round(as.numeric(difftime(mes, as.Date("2013-01-01"), units = "days")) / 30.4375)),
         m = as.integer(format(mes, "%m")))
stopifnot(nrow(serie) == 156, !anyNA(serie$pt))
write_csv(serie, "03_datos/series_mensuales_def_2013_2025.csv")   # base analítica (03_datos)

# Términos de estacionalidad (dos pares de Fourier, período 12 meses)
fourier <- function(m) cbind(s1 = sin(2 * pi * m / 12), c1 = cos(2 * pi * m / 12),
                             s2 = sin(4 * pi * m / 12), c2 = cos(4 * pi * m / 12))

# =============================================================================
# 2. QUIEBRE DE F01 (DEMENCIA VASCULAR) EN 2013
# =============================================================================
# 2a. F01 mes a mes por subcódigo, 2013–2015
f01_mes <- dm %>% filter(anio <= 2015, c3 == "F01") %>%
  count(mes = fecha, causa4) %>%
  pivot_wider(names_from = causa4, values_from = n, values_fill = 0) %>%
  right_join(tibble(mes = seq(as.Date("2013-01-01"), as.Date("2015-12-01"), "month")), by = "mes") %>%
  mutate(across(-mes, ~ replace_na(.x, 0L))) %>% arrange(mes) %>%
  mutate(F01_total = rowSums(across(starts_with("F01"))))
write_csv(f01_mes, file.path(SAL, "f01_mensual_2013_2015.csv"))

# Promedio mensual de F01 por período
f01_periodos <- f01_mes %>% mutate(periodo = case_when(
  mes <= as.Date("2013-09-01") ~ "1) ene–sep 2013",
  mes <= as.Date("2013-12-01") ~ "2) oct–dic 2013",
  mes <= as.Date("2014-12-01") ~ "3) 2014", TRUE ~ "4) 2015")) %>%
  group_by(periodo) %>% summarise(meses = n(), F01_prom_mes = round(mean(F01_total), 1),
                                  F012_prom_mes = round(mean(F012), 1),
                                  F019_prom_mes = round(mean(F019), 1), .groups = "drop")
write_csv(f01_periodos, file.path(SAL, "f01_promedios_por_periodo.csv"))
print(f01_periodos)

# 2b. ¿Fue un cambio solo de F01 o de toda la codificación? Códigos marcadores
# de un cambio general: fibrilación auricular (I48 sin subcategoría → I48.9),
# tumores primarios múltiples (C97), cardiopatía isquémica (I25.1 → I25.9),
# diabetes con complicaciones (E11.6 → E11.9).
marcadores <- c("I48X", "I489", "C97X", "I251", "I259", "E116", "E119")
marc_mes <- dm %>% filter(anio <= 2015, causa4 %in% marcadores) %>%
  count(mes = fecha, causa4) %>%
  pivot_wider(names_from = causa4, values_from = n, values_fill = 0) %>%
  left_join(select(f01_mes, mes, F01_total), by = "mes") %>% arrange(mes)
write_csv(marc_mes, file.path(SAL, "f01_codigos_marcadores_cambio_general_2013_2015.csv"))

# 2c. ¿Hacia dónde fueron? Comparación ene–sep 2013 con ene–sep 2014 (mismos
# meses, para no confundir con estacionalidad). Esperado 2014 = n 2013 ×
# (total de muertes ≥40 ene–sep 2014 / ene–sep 2013). Sin causas múltiples
# en la base abierta no se puede seguir a cada certificado: es una
# aproximación agregada.
dest <- dm %>% filter(anio %in% 2013:2014, mes <= 9) %>%
  count(anio, causa4) %>% pivot_wider(names_from = anio, values_from = n, values_fill = 0,
                                      names_prefix = "n_")
razon_tot <- with(dm %>% filter(anio %in% 2013:2014, mes <= 9) %>% count(anio),
                  n[anio == 2014] / n[anio == 2013])
dest <- dest %>% mutate(esperado_2014 = round(n_2013 * razon_tot, 1),
                        exceso_2014 = round(n_2014 - esperado_2014, 1),
                        z = round((n_2014 - esperado_2014) / sqrt(pmax(esperado_2014, 1)), 1),
                        descripcion = ifelse(causa4 %in% names(desc4) |
                                               substr(causa4, 1, 3) %in% names(desc3),
                                             describir(causa4), NA))
candidatos <- c("F03X", "G309", "G318", "G319", "F019", "F012", "R54X", "I64X", "I639",
                "I672", "I678", "I679", "I694", "I698", "I10X", "I110", "I119", "F069", "F09X")
dest_cand <- dest %>% filter(causa4 %in% candidatos | substr(causa4, 1, 3) %in% c("F01", "I67", "I69")) %>%
  arrange(exceso_2014)
dest_top <- bind_rows(
  dest %>% filter(n_2013 + n_2014 >= 50) %>% arrange(exceso_2014) %>% head(15) %>% mutate(lista = "mayores descensos"),
  dest %>% filter(n_2013 + n_2014 >= 50) %>% arrange(desc(exceso_2014)) %>% head(15) %>% mutate(lista = "mayores aumentos"))
write_csv(dest_cand, file.path(SAL, "f01_destinos_candidatos_ene_sep_2013_vs_2014.csv"))
write_csv(dest_top,  file.path(SAL, "f01_mayores_cambios_todas_causas_ene_sep_2013_vs_2014.csv"))
cat("Razón total de muertes ≥40, ene–sep 2014 / 2013:", round(razon_tot, 3), "\n")

# 2d. Efecto de cada opción sobre la tendencia del índice antes del GES.
# Modelo cuasi-binomial mensual: índice ~ tiempo + estacionalidad (+ escalón).
# La pendiente previa al GES es la que extrapola el contrafactual de la
# Figura 2; por eso interesa cuánto cambia según la opción.
pre <- serie %>% filter(mes < F_GES)
ajusta_pend <- function(dat, num, den, escalon = NULL) {
  X <- data.frame(t_anio = dat$t / 12, fourier(dat$m))
  if (!is.null(escalon)) X$escalon <- as.integer(dat$mes >= as.Date(escalon))
  y <- dat[[num]] / dat[[den]]
  fit <- glm(y ~ ., data = cbind(y = y, X), weights = dat[[den]], family = quasibinomial())
  est <- summary(fit)$coefficients
  out <- tibble(OR_anual = exp(est["t_anio", 1]),
                li = exp(est["t_anio", 1] - 1.96 * est["t_anio", 2]),
                ls = exp(est["t_anio", 1] + 1.96 * est["t_anio", 2]))
  if (!is.null(escalon)) out$OR_escalon <- exp(est["escalon", 1])
  out
}
opciones <- bind_rows(
  ajusta_pend(pre, "dem_especif", "dem_total") %>%
    mutate(opcion = "A. Serie completa desde ene-2013, sin ajuste"),
  ajusta_pend(pre, "dem_especif", "dem_total", "2013-10-01") %>%
    mutate(opcion = "B. Desde ene-2013 con escalón en oct-2013"),
  ajusta_pend(pre, "dem_especif", "dem_total", "2014-01-01") %>%
    mutate(opcion = "C. Desde ene-2013 con escalón en ene-2014"),
  ajusta_pend(filter(pre, mes >= as.Date("2014-01-01")), "dem_especif", "dem_total") %>%
    mutate(opcion = "D. Inicio en ene-2014"),
  ajusta_pend(pre, "esp_sinF01", "dem_sinF01") %>%
    mutate(opcion = "E. Índice sin F01 (numerador y denominador), desde ene-2013"),
  ajusta_pend(filter(pre, mes >= as.Date("2014-01-01")), "acv_esp", "acv_total") %>%
    mutate(opcion = "Control ACV, inicio en ene-2014"),
  ajusta_pend(pre, "acv_esp", "acv_total") %>%
    mutate(opcion = "Control ACV, desde ene-2013")) %>%
  select(opcion, everything()) %>% mutate(across(where(is.numeric), ~ round(.x, 3)))
write_csv(opciones, file.path(SAL, "f01_opciones_pendiente_pre_GES.csv"))
print(opciones)

# Índice anual con y sin F01
idx_anual <- serie %>% group_by(anio = as.integer(format(mes, "%Y"))) %>%
  summarise(dem_total = sum(dem_total), F01 = sum(vascular), R54 = sum(R54),
            F067_F059 = sum(F067 + F059),
            idx_dem = sum(dem_especif) / sum(dem_total),
            idx_dem_sinF01 = sum(esp_sinF01) / sum(dem_sinF01),
            # (aquí dem_total, R54 y F067_F059 ya son los totales anuales de arriba)
            idx_dem_con_R54 = sum(dem_especif) / (dem_total + R54),
            idx_dem_con_R54_F067_F059 = sum(dem_especif) / (dem_total + R54 + F067_F059),
            prop_alz = sum(alzheimer) / sum(dem_total),
            idx_acv = sum(acv_esp) / sum(acv_total), .groups = "drop") %>%
  mutate(across(starts_with(c("idx", "prop")), ~ round(.x, 3)))
write_csv(idx_anual, file.path(SAL, "indices_anuales_variantes.csv"))
print(idx_anual)

# =============================================================================
# 3. OTROS QUIEBRES EN LAS SERIES MENSUALES
# =============================================================================
# 3a. Barrido LOCAL de quiebres de nivel. Para cada mes candidato k
# (oct-2013 a abr-2025) se toma una ventana de 24 meses antes y 24 después
# (recortada en los extremos de la serie) y se ajusta
#     serie ~ tiempo + estacionalidad + escalón(k)
# (cuasi-Poisson con offset de tiempo-persona para conteos; cuasi-binomial
# para proporciones). F(k) = (devianza sin escalón − con escalón) / φ.
# Se usa una ventana local, y no la serie completa, porque con 13 años una
# sola tendencia lineal no describe bien series que se aceleran (p. ej., las
# demencias desde 2021) y cualquier curvatura aparecería como "quiebre".
# Como se prueban ~140 meses, se marca como quiebre un episodio de meses
# consecutivos con p < 0,05/140 (Bonferroni). Es exploración: no estima el
# efecto del GES (eso es la Etapa 4).
tipo_serie <- list(
  dem_total = c("conteo"), alzheimer = c("conteo"), vascular = c("conteo"),
  frontotemporal = c("conteo"), lewy_otras = c("conteo"), no_especificada = c("conteo"),
  acv_esp = c("conteo"), acv_noesp = c("conteo"), R54 = c("conteo"),
  F067 = c("conteo"), F059 = c("conteo"), mal_def_R = c("conteo"),
  idx_dem = c("prop", "dem_especif", "dem_total"), prop_alz = c("prop", "alzheimer", "dem_total"),
  idx_acv = c("prop", "acv_esp", "acv_total"))

VENT <- 24
cand <- which(serie$mes >= as.Date("2013-10-01") & serie$mes <= as.Date("2025-04-01"))
ALFA_BONF <- 0.05 / length(cand)
off <- log(serie$pt)

# Ajuste rápido con glm.fit; φ = estadístico de Pearson / grados de libertad.
ajusta <- function(y, n, X, tipo, of) {
  f <- if (tipo == "conteo") glm.fit(X, y, offset = of, family = poisson()) else
    glm.fit(X, y / n, weights = n, family = binomial())
  mu <- f$fitted.values
  r <- if (tipo == "conteo") (y - mu) / sqrt(mu) else (y / n - mu) * sqrt(n) / sqrt(mu * (1 - mu))
  list(dev = f$deviance, phi = max(sum(r^2) / (length(y) - ncol(X)), 1e-8), coef = f$coefficients)
}
barrido_local <- function(y, n, tipo) {
  bind_rows(lapply(cand, function(k) {
    w  <- max(1, k - VENT):min(length(y), k + VENT - 1)
    X0 <- cbind(1, t = serie$t[w] / 12, fourier(serie$m[w]))
    X1 <- cbind(X0, esc = as.integer(w >= k))
    nn <- if (is.null(n)) NULL else n[w]
    f0 <- suppressWarnings(ajusta(y[w], nn, X0, tipo, off[w]))
    f1 <- suppressWarnings(ajusta(y[w], nn, X1, tipo, off[w]))
    Fk <- max((f0$dev - f1$dev) / f1$phi, 0)
    antes <- w[w < k]; despues <- w[w >= k]
    m_antes <- if (tipo == "conteo") mean(y[antes]) else sum(y[antes]) / sum(n[antes])
    m_desp  <- if (tipo == "conteo") mean(y[despues]) else sum(y[despues]) / sum(n[despues])
    pk <- pf(Fk, 1, length(w) - ncol(X1), lower.tail = FALSE)
    # Conteos casi nulos a ambos lados (< 1 por mes): no se evalúa el quiebre
    if (tipo == "conteo" && max(m_antes, m_desp) < 1) { Fk <- NA; pk <- NA }
    tibble(mes = serie$mes[k], F = Fk, p = pk,
           promedio_antes = m_antes, promedio_despues = m_desp,
           # con conteos casi nulos el cambio relativo no es interpretable
           cambio_nivel = ifelse(tipo == "conteo" && min(m_antes, m_desp) < 1, NA,
                                 exp(f1$coef[["esc"]])))
  }))
}

perfil_F <- list()
for (s in names(tipo_serie)) {
  ti <- tipo_serie[[s]]
  if (ti[1] == "conteo") { y <- serie[[s]]; n <- NULL } else { y <- serie[[ti[2]]]; n <- serie[[ti[3]]] }
  perfil_F[[s]] <- barrido_local(y, n, ti[1]) %>% mutate(serie = s, medida = ifelse(ti[1] == "conteo", "RR", "OR"))
}
perfil <- bind_rows(perfil_F) %>% select(serie, medida, everything())
write_csv(perfil %>% mutate(across(c(F, promedio_antes, promedio_despues, cambio_nivel), ~ round(.x, 3))),
          file.path(SAL, "quiebres_perfil_local_por_mes.csv"))

# Episodios: meses consecutivos con p < Bonferroni; se informa el mes de F máximo.
episodios <- perfil %>% filter(p < ALFA_BONF) %>% arrange(serie, mes) %>% group_by(serie) %>%
  mutate(ep = cumsum(c(1, diff(as.numeric(format(mes, "%Y")) * 12 + as.numeric(format(mes, "%m"))) > 1))) %>%
  group_by(serie, medida, ep) %>%
  summarise(desde = format(min(mes), "%Y-%m"), hasta = format(max(mes), "%Y-%m"),
            mes_pico = format(mes[which.max(F)], "%Y-%m"), F_pico = round(max(F), 1),
            p_pico = signif(p[which.max(F)], 2),
            promedio_antes = round(promedio_antes[which.max(F)], 3),
            promedio_despues = round(promedio_despues[which.max(F)], 3),
            cambio_nivel = round(cambio_nivel[which.max(F)], 3), .groups = "drop") %>% select(-ep) %>%
  mutate(nota = ifelse(is.na(cambio_nivel), "aparición de un código casi ausente antes (< 1 muerte/mes)", ""))
write_csv(episodios, file.path(SAL, "quiebres_episodios_significativos.csv"))
print(as.data.frame(episodios))

# F y p en las fechas de interés, para todas las series
fechas_int <- as.Date(c("2014-01-01", "2018-01-01", "2019-10-01", "2020-03-01", "2024-01-01"))
en_fechas <- perfil %>% filter(mes %in% fechas_int) %>%
  transmute(serie, medida, mes = format(mes, "%Y-%m"), F = round(F, 1), p = signif(p, 2),
            bajo_bonferroni = p < ALFA_BONF, cambio_nivel = round(cambio_nivel, 3))
write_csv(en_fechas, file.path(SAL, "quiebres_barrido_local_en_fechas_clave.csv"))
cat("Umbral de Bonferroni: p <", signif(ALFA_BONF, 2), "\n")

# 3b. Cambio de nivel en fechas preespecificadas, con ventanas locales
# (tiempo + estacionalidad + escalón; solo meses de la ventana):
#   ene-2014  cambio general de codificación     ventana ene-2013 a dic-2015
#   ene-2018  segundo cambio de codificación     ventana ene-2016 a sep-2019
#   oct-2019  inicio del GES N°85 (salto)        ventana oct-2017 a feb-2020
#   ene-2024  inicio de datos preliminares       ventana ene-2023 a dic-2025
# La ventana del GES termina en feb-2020 para no mezclar con la pandemia; por
# eso solo detecta saltos inmediatos (el protocolo espera un cambio gradual).
ventanas <- tribble(
  ~evento, ~fecha, ~desde, ~hasta,
  "Cambio de codificación ene-2014", "2014-01-01", "2013-01-01", "2015-12-01",
  "Cambio de codificación ene-2018", "2018-01-01", "2016-01-01", "2019-09-01",
  "Inicio GES N°85 oct-2019 (salto inmediato)", "2019-10-01", "2017-10-01", "2020-02-01",
  "Datos preliminares ene-2024", "2024-01-01", "2023-01-01", "2025-12-01") %>%
  mutate(across(c(fecha, desde, hasta), as.Date))
series_v <- c("dem_total", "alzheimer", "vascular", "no_especificada", "frontotemporal",
              "lewy_otras", "acv_esp", "acv_noesp", "R54", "F067", "F059",
              "idx_dem", "prop_alz", "idx_acv")
series_p <- setdiff(series_v, c("F067", "F059"))     # sin línea de base útil para la pandemia
res_v <- list()
for (i in seq_len(nrow(ventanas))) for (s in series_v) {
  v <- ventanas[i, ]; ti <- tipo_serie[[s]]
  d <- serie %>% filter(mes >= v$desde, mes <= v$hasta)
  X <- data.frame(t_anio = d$t / 12, fourier(d$m), esc = as.integer(d$mes >= v$fecha))
  if (ti[1] == "conteo") {
    fit <- glm(d[[s]] ~ ., data = X, offset = log(d$pt), family = quasipoisson())
    obs_pre <- mean(d[[s]][X$esc == 0]); obs_post <- mean(d[[s]][X$esc == 1])
  } else {
    yy <- d[[ti[2]]] / d[[ti[3]]]
    fit <- glm(yy ~ ., data = X, weights = d[[ti[3]]], family = quasibinomial())
    obs_pre <- sum(d[[ti[2]]][X$esc == 0]) / sum(d[[ti[3]]][X$esc == 0])
    obs_post <- sum(d[[ti[2]]][X$esc == 1]) / sum(d[[ti[3]]][X$esc == 1])
  }
  cf <- summary(fit)$coefficients["esc", ]
  if (ti[1] == "conteo" && min(obs_pre, obs_post) < 1) cf[] <- NA   # conteos casi nulos: no interpretable
  res_v[[length(res_v) + 1]] <- tibble(
    evento = v$evento, serie = s, medida = ifelse(ti[1] == "conteo", "RR", "OR"),
    promedio_antes = round(obs_pre, 3), promedio_despues = round(obs_post, 3),
    cambio_nivel = round(exp(cf[1]), 3), li95 = round(exp(cf[1] - 1.96 * cf[2]), 3),
    ls95 = round(exp(cf[1] + 1.96 * cf[2]), 3), p = signif(cf[4], 2))
}
fechas_pre <- bind_rows(res_v)
write_csv(fechas_pre, file.path(SAL, "quiebres_fechas_preespecificadas.csv"))

# 3c. Pandemia: observado frente a esperado. Modelo ajustado en ene-2014 a
# feb-2020 (tiempo + estacionalidad + escalón ene-2018) y proyectado a
# mar-2020–dic-2022 y ene-2023–dic-2025.
base_p <- serie %>% mutate(e18 = as.integer(mes >= as.Date("2018-01-01")),
                           periodo = case_when(mes < as.Date("2014-01-01") ~ NA_character_,
                                               mes < F_PAND_INI ~ "base",
                                               mes <= F_PAND_FIN ~ "pandemia mar-2020–dic-2022",
                                               TRUE ~ "pospandemia 2023–2025")) %>%
  filter(!is.na(periodo))
res_p <- list()
for (s in series_p) {
  ti <- tipo_serie[[s]]
  X <- data.frame(t_anio = base_p$t / 12, fourier(base_p$m), e18 = base_p$e18)
  ent <- base_p$periodo == "base"
  if (ti[1] == "conteo") {
    Xo <- cbind(yy = base_p[[s]], X, lpt = log(base_p$pt))
    fit <- glm(yy ~ . - lpt + offset(lpt), data = Xo[ent, ], family = quasipoisson())
    # predict() con el offset en la fórmula devuelve el número esperado
    esp <- exp(predict(fit, newdata = Xo, type = "link"))
    o <- base_p[[s]]; num <- o; den <- esp
  } else {
    yy <- base_p[[ti[2]]] / base_p[[ti[3]]]
    fit <- glm(yy[ent] ~ ., data = X[ent, ], weights = base_p[[ti[3]]][ent], family = quasibinomial())
    p_esp <- predict(fit, newdata = X, type = "response")
    num <- base_p[[ti[2]]]; den <- p_esp * base_p[[ti[3]]]
  }
  res_p[[s]] <- tibble(serie = s, periodo = base_p$periodo, num = num, den = den) %>%
    filter(periodo != "base") %>% group_by(serie, periodo) %>%
    summarise(observado = round(sum(num)), esperado = round(sum(den)),
              razon_obs_esp = round(sum(num) / sum(den), 3), .groups = "drop")
}
pand <- bind_rows(res_p)
write_csv(pand, file.path(SAL, "pandemia_observado_vs_esperado.csv"))

# =============================================================================
# 4. R54, F06.7 y F05.9 FRENTE A LAS DEMENCIAS
# =============================================================================
# Anual: conteos, cambio respecto del promedio 2013–2015 y edad de los R54.
r54_anual <- dm %>% group_by(anio) %>% summarise(
  R54 = sum(causa4 %in% "R54X"), R54_pct_85mas = round(100 * mean(edad[causa4 %in% "R54X"] >= 85), 1),
  F067 = sum(causa4 %in% "F067"), F059 = sum(causa4 %in% "F059"), F069 = sum(causa4 %in% "F069"),
  dem_total = sum(grupo_causa %in% GRUPOS_DEMENCIA_DEF),
  dem_no_esp = sum(grupo_causa == "dem_no_especificada"),
  dem_pct_85mas = round(100 * mean(edad[grupo_causa %in% GRUPOS_DEMENCIA_DEF] >= 85), 1),
  .groups = "drop") %>%
  mutate(R54_menos_base = R54 - round(mean(R54[anio <= 2015])),
         dem_menos_base = dem_total - round(mean(dem_total[anio <= 2015])),
         pct_aumento_dem_explicable_por_R54 =
           ifelse(dem_menos_base > 0, round(100 * pmax(-R54_menos_base, 0) / dem_menos_base, 1), NA))
write_csv(r54_anual, file.path(SAL, "r54_f067_f059_vs_demencia_anual.csv"))
print(r54_anual, width = Inf)

# Momento de los cambios: episodios de quiebre del barrido local (3a) para
# R54, F067, F059 y las series de demencia.
momento <- episodios %>% filter(serie %in% c("R54", "F067", "F059", "dem_total", "no_especificada",
                                             "alzheimer", "vascular", "idx_dem", "prop_alz"))
write_csv(momento, file.path(SAL, "r54_f067_f059_momento_de_quiebres.csv"))

# =============================================================================
# 5. EGRESOS (diagnóstico principal, anual, ≥40 años) — resumen por grupo
# =============================================================================
egr <- read_csv("03_datos/egresos_anuales_40mas.csv", show_col_types = FALSE)
egr_g <- egr %>% group_by(anio, grupo_dx) %>% summarise(egresos = sum(egresos), .groups = "drop") %>%
  pivot_wider(names_from = anio, values_from = egresos, values_fill = 0)
egr_idx <- egr %>% group_by(anio) %>% summarise(
  dem_total = sum(egresos[grupo_dx %in% GRUPOS_DEMENCIA_EGR]),
  dem_especif = sum(egresos[grupo_dx %in% GRUPOS_DEMENCIA_ESPECIFICA]),
  alzheimer = sum(egresos[grupo_dx == "dem_alzheimer"]),
  vascular = sum(egresos[grupo_dx == "dem_vascular"]),
  no_especificada = sum(egresos[grupo_dx == "dem_no_especificada"]),
  acv_esp = sum(egresos[grupo_dx == "acv_especificado"]),
  acv_noesp = sum(egresos[grupo_dx == "acv_no_especificado"]),
  R54 = sum(egresos[grupo_dx == "sens_senilidad_R54"]),
  excluidos = sum(egresos[grupo_dx == "excluido_protocolo"]), .groups = "drop") %>%
  mutate(idx_dem = round(dem_especif / dem_total, 3),
         idx_acv = round(acv_esp / (acv_esp + acv_noesp), 3))
write_csv(egr_g, file.path(SAL, "egresos_grupos_anual.csv"))
write_csv(egr_idx, file.path(SAL, "egresos_indices_anual.csv"))
print(egr_idx, width = Inf)

# =============================================================================
# 6. FIGURAS DE DIAGNÓSTICO (uso interno; escala de grises)
# =============================================================================
marca_eventos <- function() {
  rect(F_PAND_INI, par("usr")[3], F_PAND_FIN + 31, par("usr")[4], col = "grey90", border = NA)
  abline(v = as.Date(c("2014-01-01", "2018-01-01")), lty = 3, col = "grey40")
  abline(v = F_GES, lty = 2)
}
png(file.path(FIG, "D1_subtipos_mensual.png"), width = 1800, height = 1500, res = 160)
par(mfrow = c(3, 2), mar = c(3, 4, 2, 1))
for (s in c("alzheimer", "no_especificada", "vascular", "frontotemporal", "lewy_otras", "R54")) {
  plot(serie$mes, serie[[s]], type = "n", xlab = "", ylab = "Muertes/mes", main = s, las = 1)
  marca_eventos(); lines(serie$mes, serie[[s]]); box()
}
dev.off()
png(file.path(FIG, "D2_indices_mensual.png"), width = 1800, height = 1100, res = 160)
par(mfrow = c(1, 2), mar = c(3, 4, 2, 1))
plot(serie$mes, serie$idx_dem, type = "n", ylim = c(0.3, 0.8), las = 1, xlab = "",
     ylab = "Proporción", main = "Especificidad demencia (–) y ACV (- -)")
marca_eventos(); lines(serie$mes, serie$idx_dem); lines(serie$mes, serie$idx_acv, lty = 2); box()
plot(serie$mes, serie$acv_noesp, type = "n", las = 1, xlab = "", ylab = "Muertes/mes",
     main = "ACV especificado (–) y no especificado (- -)",
     ylim = range(c(serie$acv_noesp, serie$acv_esp)))
marca_eventos(); lines(serie$mes, serie$acv_esp); lines(serie$mes, serie$acv_noesp, lty = 2); box()
dev.off()
png(file.path(FIG, "D3_F01_y_marcadores_2013_2015.png"), width = 1800, height = 900, res = 160)
par(mfrow = c(1, 2), mar = c(3, 4, 2, 1))
plot(f01_mes$mes, f01_mes$F01_total, type = "b", pch = 16, las = 1, xlab = "", ylab = "Muertes/mes",
     main = "F01 total (•), F01.2 (○), F01.9 (△)", ylim = c(0, max(f01_mes$F01_total)))
lines(f01_mes$mes, f01_mes$F012, type = "b", pch = 1, lty = 2)
lines(f01_mes$mes, f01_mes$F019, type = "b", pch = 2, lty = 3)
abline(v = as.Date(c("2013-10-01", "2014-01-01")), lty = 3)
plot(marc_mes$mes, marc_mes$I48X, type = "b", pch = 16, las = 1, xlab = "", ylab = "Muertes/mes",
     main = "I48 sin subcat. (•) → I48.9 (○)", ylim = c(0, max(marc_mes$I48X, marc_mes$I489)))
lines(marc_mes$mes, marc_mes$I489, type = "b", pch = 1, lty = 2)
abline(v = as.Date(c("2013-10-01", "2014-01-01")), lty = 3)
dev.off()
png(file.path(FIG, "D4_perfil_F_local.png"), width = 1800, height = 1500, res = 160)
pf <- perfil; sel <- c("idx_dem", "idx_acv", "dem_total", "acv_noesp", "R54", "vascular")
umbral_F <- qf(1 - ALFA_BONF, 1, 2 * VENT - 7)
par(mfrow = c(3, 2), mar = c(3, 4, 2, 1))
for (s in sel) { z <- pf[pf$serie == s, ]
  plot(z$mes, z$F, type = "l", las = 1, xlab = "", ylab = "F local (escalón)", main = s)
  abline(h = umbral_F, lty = 1, col = "grey60")
  abline(v = as.Date(c("2014-01-01", "2018-01-01")), lty = 3); abline(v = F_GES, lty = 2) }
dev.off()

cat("\nListo. Salidas en", SAL, ":\n"); print(list.files(SAL, recursive = TRUE))
