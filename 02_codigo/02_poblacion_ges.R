# =============================================================================
# 02_codigo/02_poblacion_ges.R  —  ETAPA 1 (parte A): población INE y casos GES N°85
#
# Proyecto: ¿Cambió la garantía explícita cómo Chile diagnostica la demencia?
#           Chile 2013–2025. Cuadernos Médico Sociales.
#
# Entradas (carpeta 03_datos/brutos/):
#   ine/ine_proyecciones_base2024_1992_2070.xlsx
#       INE, Estimaciones y proyecciones de población 1992–2070, base censo
#       2024, total país, por sexo y edad simple (hoja "Población al 30 de junio").
#   ine/censo2024_poblacion_sexo_edad_quinquenal.xlsx
#       INE, Censo 2024, población censada por sexo y grupo quinquenal
#       (solo se usa como control de coherencia; NO es denominador).
#   ges/supersalud_casos_ges_trimestral_dic2025.xlsx
#       Superintendencia de Salud, Estadística trimestral de casos GES,
#       jul-2005 a dic-2025 (hojas "Año 2019" … "Año 2025").
#
# Salidas (carpeta 03_datos/ y 04_resultados/control_calidad/):
#   poblacion_anual_30jun_40mas.csv     población al 30/jun por año, edad y sexo
#   poblacion_mensual_40mas.csv         producto (c): población mensual interpolada
#   ges85_trimestral.csv                serie trimestral de casos GES N°85
#   qc_poblacion.txt / qc_ges.txt       controles de calidad
#
# Ejecutar desde la carpeta raíz del proyecto:  Rscript 02_codigo/02_poblacion_ges.R
# =============================================================================

suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(tidyr)
  library(readr)
})
source("02_codigo/00_funciones_cie10.R")      # trae grupo_edad_quinquenal() y NIVELES_EDAD

dir.create("03_datos", showWarnings = FALSE, recursive = TRUE)
dir.create("04_resultados/control_calidad", showWarnings = FALSE, recursive = TRUE)

# Periodo de estudio (meses). Para interpolar ene–jun 2013 se necesita 2012
# y para jul–dic 2025 se necesita 2026; ambos existen en la base INE.
INICIO <- as.Date("2013-01-01")
FIN    <- as.Date("2025-12-01")

# =============================================================================
# 1. POBLACIÓN INE (base 2024), al 30 de junio
# =============================================================================
arch_ine <- "03_datos/brutos/ine/ine_proyecciones_base2024_1992_2070.xlsx"

# La hoja es un tabulado, no una tabla: fila 7 = años; luego tres bloques
# apilados ("Ambos sexos", "Hombres", "Mujeres"), cada uno con "Total" y edades
# 0, 1, …, 99, "100+". Se lee sin encabezados y se ubican los bloques por texto,
# no por número de fila, para que el código no dependa de la posición exacta.
# La hoja se busca por patrón ("30 de junio") para evitar problemas de
# codificación de tildes en sistemas que no usan UTF-8.
hoja_30jun <- grep("30 de junio", excel_sheets(arch_ine), value = TRUE)
stopifnot(length(hoja_30jun) == 1)
ine_raw <- read_excel(arch_ine, sheet = hoja_30jun,
                      col_names = FALSE, .name_repair = "minimal")
ine_raw <- as.data.frame(ine_raw)
names(ine_raw) <- paste0("c", seq_along(ine_raw))

fila_anios <- which(ine_raw$c1 == "Sexo / Edad")
stopifnot(length(fila_anios) == 1)
anios <- as.integer(unlist(ine_raw[fila_anios, -1]))

etiquetas  <- trimws(as.character(ine_raw$c1))
ini_bloque <- c(ambos = which(etiquetas == "Ambos sexos"),
                hombre = which(etiquetas == "Hombres"),
                mujer  = which(etiquetas == "Mujeres"))

leer_bloque <- function(sexo) {
  i0 <- ini_bloque[[sexo]]
  filas <- (i0 + 1):(i0 + 102)                     # "Total" + 0..99 + "100+"
  b <- ine_raw[filas, ]
  stopifnot(b$c1[1] == "Total", b$c1[102] == "100+")
  vals <- as.data.frame(lapply(b[, -1], function(v) as.numeric(v)))
  names(vals) <- anios
  vals$edad_txt <- b$c1
  vals$sexo <- sexo
  pivot_longer(vals, cols = as.character(anios),
               names_to = "anio", values_to = "pob") |>
    mutate(anio = as.integer(anio))
}
ine_largo <- bind_rows(lapply(names(ini_bloque), leer_bloque))

# --- Controles de coherencia interna del tabulado INE -----------------------
qc_pob <- c()
qc_pob <- c(qc_pob, sprintf("Años disponibles: %d–%d (%d años)",
                            min(anios), max(anios), length(anios)))
qc_pob <- c(qc_pob, sprintf("Celdas con valor faltante en los bloques de datos: %d",
                            sum(is.na(ine_largo$pob))))

edades <- ine_largo |>
  filter(edad_txt != "Total") |>
  mutate(edad = as.integer(sub("\\+", "", edad_txt)))

# (a) suma de edades = fila "Total"
chk_total <- edades |>
  group_by(sexo, anio) |> summarise(suma = sum(pob), .groups = "drop") |>
  inner_join(filter(ine_largo, edad_txt == "Total") |> select(sexo, anio, total = pob),
             by = c("sexo", "anio"))
qc_pob <- c(qc_pob, sprintf("Máx. |suma de edades − Total| (todas las combinaciones): %s",
                            max(abs(chk_total$suma - chk_total$total))))

# (b) hombres + mujeres = ambos sexos
chk_sexo <- edades |>
  select(sexo, anio, edad, pob) |>
  pivot_wider(names_from = sexo, values_from = pob)
qc_pob <- c(qc_pob, sprintf("Máx. |hombres + mujeres − ambos| por edad y año: %s",
                            max(abs(chk_sexo$hombre + chk_sexo$mujer - chk_sexo$ambos))))

# --- Agregar a grupos quinquenales ≥40 (solo hombres y mujeres) -------------
pob_anual <- edades |>
  filter(sexo != "ambos", edad >= 40) |>
  mutate(grupo_edad = grupo_edad_quinquenal(edad)) |>
  group_by(anio, sexo, grupo_edad) |>
  summarise(pob_30jun = sum(pob), .groups = "drop") |>
  arrange(anio, sexo, grupo_edad)

write_csv(filter(pob_anual, anio >= 2010, anio <= 2030),
          "03_datos/poblacion_anual_30jun_40mas.csv")

# Versión en tramos homologados de egresos (40–49, 50–59, 60–69, 70–79, 80+):
# la base abierta de egresos trae edad en tramos de 10 años, salvo 2021, que
# viene en tramos de 5 años con "85 A MAS"; el tramo común es 80+.
pob_anual_decenal <- edades |>
  filter(sexo != "ambos", edad >= 40, anio >= 2010, anio <= 2030) |>
  mutate(tramo_edad = cut(edad, breaks = c(40, 50, 60, 70, 80, Inf), right = FALSE,
                          labels = c("40 a 49", "50 a 59", "60 a 69", "70 a 79",
                                     "80 y más"))) |>
  group_by(anio, sexo, tramo_edad) |>
  summarise(pob_30jun = sum(pob), .groups = "drop")
write_csv(pob_anual_decenal, "03_datos/poblacion_anual_30jun_40mas_decenal.csv")

# =============================================================================
# 2. INTERPOLACIÓN LINEAL MENSUAL
# =============================================================================
# Cada valor anual corresponde al 30 de junio. Para cada mes se estima la
# población en el punto medio del mes (día 15), interpolando linealmente en
# días entre los dos 30 de junio que lo rodean. Ej.: 15-ene-2013 cae entre
# 30-jun-2012 y 30-jun-2013, por eso se necesita 2012.
#
# Además se calcula la población-tiempo del mes (personas-año), que es el
# denominador correcto para un modelo mensual de Poisson: un mes de 28 días
# aporta menos tiempo-persona que uno de 31.
meses <- seq(INICIO, FIN, by = "month")
punto_medio <- meses + 14                                  # día 15 de cada mes
dias_mes <- as.integer(seq(INICIO, by = "month", length.out = length(meses) + 1)[-1] - meses)

pob_mensual <- pob_anual |>
  filter(anio >= 2012, anio <= 2026) |>
  mutate(fecha_ref = as.Date(sprintf("%d-06-30", anio))) |>
  group_by(sexo, grupo_edad) |>
  reframe(
    mes        = meses,
    pob_mes    = approx(x = as.numeric(fecha_ref), y = pob_30jun,
                        xout = as.numeric(punto_medio), rule = 1)$y,
    dias_mes   = dias_mes
  ) |>
  mutate(
    anio          = as.integer(format(mes, "%Y")),
    mes_num       = as.integer(format(mes, "%m")),
    personas_anio = pob_mes * dias_mes / 365.25
  ) |>
  select(anio, mes_num, mes, sexo, grupo_edad, pob_mes, dias_mes, personas_anio) |>
  arrange(mes, sexo, grupo_edad)

# Controles: sin faltantes (approx con rule = 1 devuelve NA fuera de rango)
# y la interpolación reproduce exactamente el año en el punto de anclaje.
qc_pob <- c(qc_pob, sprintf("Meses interpolados: %s a %s (%d meses × %d estratos = %d filas)",
                            format(min(meses)), format(max(meses)), length(meses),
                            n_distinct(paste(pob_mensual$sexo, pob_mensual$grupo_edad)),
                            nrow(pob_mensual)))
qc_pob <- c(qc_pob, sprintf("Filas con población mensual faltante: %d",
                            sum(is.na(pob_mensual$pob_mes))))

chk_jun <- pob_mensual |>
  filter(mes_num %in% c(6, 7)) |>
  group_by(anio, sexo, grupo_edad) |>
  summarise(pob_jun_jul_prom = mean(pob_mes), .groups = "drop") |>
  inner_join(pob_anual, by = c("anio", "sexo", "grupo_edad")) |>
  mutate(dif_rel = (pob_jun_jul_prom - pob_30jun) / pob_30jun)
qc_pob <- c(qc_pob, sprintf("Promedio jun–jul vs valor 30-jun: diferencia relativa máx. = %.5f%%",
                            100 * max(abs(chk_jun$dif_rel))))

write_csv(pob_mensual, "03_datos/poblacion_mensual_40mas.csv")

# Resumen anual para el informe: población ≥40 por sexo y 65+, 85+
resumen_pob <- pob_anual |>
  filter(anio %in% c(2013, 2019, 2024, 2025)) |>
  group_by(anio, sexo) |>
  summarise(pob_40mas = sum(pob_30jun),
            pob_65mas = sum(pob_30jun[grupo_edad %in% NIVELES_EDAD[6:10]]),
            pob_85mas = sum(pob_30jun[grupo_edad == "85+"]), .groups = "drop")

# --- Contraste con el Censo 2024 (población censada, no residente) ----------
# Solo para verificar orden de magnitud. El censo no corrige la omisión
# censal, por eso se espera que sea algo menor que la estimación INE.
censo <- read_excel("03_datos/brutos/ine/censo2024_poblacion_sexo_edad_quinquenal.xlsx",
                    sheet = "3", skip = 3, .name_repair = "minimal")
names(censo) <- c("cod_region", "region", "grupo", "total", "hombre", "mujer", "razon")
censo_40 <- censo |>
  filter(cod_region == 0 | region == "País") |>
  filter(grepl("^[0-9]", grupo)) |>
  mutate(edad_ini = as.integer(sub(" .*", "", grupo))) |>
  filter(edad_ini >= 40) |>
  summarise(hombre = sum(as.numeric(hombre)), mujer = sum(as.numeric(mujer)))
proy_2024 <- pob_anual |> filter(anio == 2024) |> group_by(sexo) |>
  summarise(p = sum(pob_30jun))
qc_pob <- c(qc_pob,
  sprintf("Población ≥40 años 2024 — Censo (censada): H %s, M %s | INE proyección 30-jun: H %s, M %s | razón censo/INE: H %.3f, M %.3f",
          format(censo_40$hombre, big.mark = ".", decimal.mark = ","), format(censo_40$mujer, big.mark = ".", decimal.mark = ","),
          format(proy_2024$p[proy_2024$sexo == "hombre"], big.mark = ".", decimal.mark = ","),
          format(proy_2024$p[proy_2024$sexo == "mujer"],  big.mark = ".", decimal.mark = ","),
          censo_40$hombre / proy_2024$p[proy_2024$sexo == "hombre"],
          censo_40$mujer  / proy_2024$p[proy_2024$sexo == "mujer"]))

writeLines(c("CONTROL DE CALIDAD — POBLACIÓN INE", "", qc_pob, "",
             "Población al 30 de junio (≥40, 65+, 85+), años seleccionados:",
             capture.output(print(as.data.frame(resumen_pob), row.names = FALSE))),
           "04_resultados/control_calidad/qc_poblacion.txt")

# =============================================================================
# 3. CASOS GES N°85 (Superintendencia de Salud)
# =============================================================================
# Cada hoja "Año AAAA" trae, por problema de salud, el número ACUMULADO de
# casos desde jul-2005 al cierre de cada trimestre, para FONASA e ISAPRE
# (8 columnas) y los "Ingresos entre ene y dic" del año (2 columnas).
# El problema 85 parte el 1-oct-2019, así que la primera cifra es dic-2019.
arch_ges <- "03_datos/brutos/ges/supersalud_casos_ges_trimestral_dic2025.xlsx"

leer_ges_anio <- function(anio) {
  hoja <- grep(paste0("^A.o ", anio, "$"), excel_sheets(arch_ges), value = TRUE)
  stopifnot(length(hoja) == 1)
  h <- read_excel(arch_ges, sheet = hoja, col_names = FALSE,
                  .name_repair = "minimal")
  h <- as.data.frame(h)[, 1:12]
  names(h) <- paste0("c", 1:12)
  fila_seg <- which(trimws(as.character(h$c1)) == "N°")        # fila de títulos
  fila_fec <- fila_seg + 2                                       # fila de fechas de corte
  f85 <- which(suppressWarnings(as.integer(h$c1)) == 85)
  stopifnot(length(f85) == 1, grepl("lzheimer", h$c2[f85], ignore.case = TRUE))

  fechas <- suppressWarnings(as.Date(as.numeric(unlist(h[fila_fec, 3:10])),
                                     origin = "1899-12-30"))
  if (all(is.na(fechas))) fechas <- as.Date(unlist(h[fila_fec, 3:10]))
  vals <- suppressWarnings(as.numeric(unlist(h[f85, 3:12])))

  tibble(
    anio            = anio,
    trimestre       = 1:4,
    fecha_corte_fonasa = fechas[c(1, 3, 5, 7)],
    fecha_corte_isapre = fechas[c(2, 4, 6, 8)],
    acum_fonasa     = vals[c(1, 3, 5, 7)],
    acum_isapre     = vals[c(2, 4, 6, 8)],
    nuevos_anio_hoja_fonasa = vals[9],
    nuevos_anio_hoja_isapre = vals[10]
  )
}
ges <- bind_rows(lapply(2019:2025, leer_ges_anio))

# Antes del 1-oct-2019 el problema no existía: acumulado = 0 por definición.
ges <- ges |>
  mutate(antes_ges = anio == 2019 & trimestre < 4,
         acum_fonasa = ifelse(antes_ges, 0, acum_fonasa),
         acum_isapre = ifelse(antes_ges, 0, acum_isapre),
         acum_total  = acum_fonasa + acum_isapre) |>
  arrange(anio, trimestre) |>
  mutate(nuevos_trim_fonasa = acum_fonasa - lag(acum_fonasa, default = 0),
         nuevos_trim_isapre = acum_isapre - lag(acum_isapre, default = 0),
         nuevos_trim_total  = acum_total  - lag(acum_total,  default = 0),
         fin_trimestre = as.Date(sprintf("%d-%02d-01", anio + (trimestre == 4), (trimestre * 3) %% 12 + 1)) - 1)

# Controles: (1) acumulado nunca disminuye; (2) la suma de los nuevos
# trimestrales del año coincide con la columna "Ingresos ene–dic" de la hoja.
qc_ges <- c()
qc_ges <- c(qc_ges, sprintf("Trimestres con caída del acumulado (FONASA o ISAPRE): %d",
                            sum(ges$nuevos_trim_fonasa < 0 | ges$nuevos_trim_isapre < 0, na.rm = TRUE)))
chk_anual <- ges |>
  group_by(anio) |>
  summarise(suma_trim_fonasa = sum(nuevos_trim_fonasa),
            hoja_fonasa      = first(nuevos_anio_hoja_fonasa),
            suma_trim_isapre = sum(nuevos_trim_isapre),
            hoja_isapre      = first(nuevos_anio_hoja_isapre),
            nuevos_total     = sum(nuevos_trim_total),
            acum_dic_total   = last(acum_total), .groups = "drop") |>
  mutate(coincide = suma_trim_fonasa == hoja_fonasa & suma_trim_isapre == hoja_isapre)
qc_ges <- c(qc_ges, "Casos nuevos por año: suma de trimestres vs columna de la hoja",
            capture.output(print(as.data.frame(chk_anual), row.names = FALSE)))

write_csv(select(ges, anio, trimestre, fin_trimestre, fecha_corte_fonasa,
                 fecha_corte_isapre, acum_fonasa, acum_isapre, acum_total,
                 nuevos_trim_fonasa, nuevos_trim_isapre, nuevos_trim_total),
          "03_datos/ges85_trimestral.csv")
writeLines(c("CONTROL DE CALIDAD — CASOS GES N°85", "", qc_ges),
           "04_resultados/control_calidad/qc_ges.txt")

# =============================================================================
# 4. PRUEBA DE LAS FUNCIONES CIE-10 (antes de aplicarlas a los microdatos)
# =============================================================================
prueba <- c("G300", "G30.1", "g309", "G30", "F01.1", "F019", "G310", "G31.0",
            "G318", "F03", "F03X", "F039", "G311", "G319", "G312", "F000",
            "F020", "F023", "I60.9", "I634", "I64", "I64X", "U071", "U07.2",
            "R54", "R54X", "I673", "F059", "F067", "G10", "A810", "R99X",
            "J189", "", NA, "XYZ", "C34.10")
tabla_prueba <- tibble(
  original   = prueba,
  normalizado = normalizar_cie10(prueba),
  grupo_def  = clasificar_cie10(normalizar_cie10(prueba), "defunciones"),
  grupo_egr  = clasificar_cie10(normalizar_cie10(prueba), "egresos"),
  mal_def    = es_mal_definida(normalizar_cie10(prueba))
)
writeLines(c("PRUEBA DE CLASIFICACIÓN CIE-10 (casos sintéticos)", "",
             capture.output(print(as.data.frame(tabla_prueba), row.names = FALSE))),
           "04_resultados/control_calidad/qc_prueba_cie10.txt")

cat("Listo: población mensual, serie GES y prueba CIE-10 generadas.\n")
