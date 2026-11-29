# =============================================================================
# 02_codigo/14_analisis_dictamen.R
# Análisis pedidos en el dictamen de Cuadernos Médico Sociales (manuscrito
# N°2598, nov-2026). NO modifica el modelo principal: reutiliza sin cambios las
# funciones del script 08 (secciones 1 a 5) y las auxiliares del script 11.
#
#   D1. Contraste demencia / diabetes en todas las variantes de sensibilidad
#       (punto 2.1 y 2.6 del dictamen) y "efecto" de la diabetes en 2025.
#   D2. Resultado alternativo (punto 2.3): tasas de demencia especificada y no
#       especificada (binomial negativa con offset), y no especificada + R54.
#   D3. Composición del período previo (punto 2.3): muertes anuales por subtipo
#       y por senilidad (R54), 2013–2019.
#   D4. Cambios de codificación (punto 2.5): diabetes en 2017–2019 por código
#       de 4 caracteres (los de F01 en 2013–2014 ya están en el script 05).
#   D5. Datos preliminares (punto 2.6): resultados con y sin 2024–2025.
#   D6. Datos de reproducibilidad (punto 2.5): celdas, meses, rezago, Ljung–Box.
#
# Entradas: 03_datos/ (mismas bases que los scripts 08 y 11)
# Salidas : 04_resultados/dictamen/*.csv y log_14.txt
# Uso     : Rscript 02_codigo/14_analisis_dictamen.R  (desde la raíz del paquete)
# =============================================================================

suppressPackageStartupMessages({ library(dplyr); library(tidyr); library(readr) })
stopifnot(requireNamespace("MASS", quietly = TRUE), requireNamespace("sandwich", quietly = TRUE))

SAL <- "04_resultados/dictamen"
dir.create(SAL, showWarnings = FALSE, recursive = TRUE)
log_con <- file(file.path(SAL, "log_14.txt"), open = "wt", encoding = "UTF-8")
sink(log_con, split = TRUE)
on.exit({ sink(); close(log_con) }, add = TRUE)
options(width = 200, dplyr.summarise.inform = FALSE)

# --- 0. Funciones del script 08 (modelo idéntico) y auxiliares del 11 --------
src08 <- readLines("02_codigo/08_series_interrumpidas.R", encoding = "UTF-8")
i0 <- grep("^INICIO\\s*<-", src08); i1 <- grep("^# --- 6\\.", src08) - 1
stopifnot(length(i0) == 1, length(i1) == 1)
eval(parse(text = src08[i0:i1], encoding = "UTF-8"))
stopifnot(L_DK == 4)

src11 <- readLines("02_codigo/11_analisis_revision.R", encoding = "UTF-8")
# envoltorio ajustar_logit + formatos (líneas entre "# Envoltorio" y RHS_SIN_PAND)
k0 <- grep("^# Envoltorio de ajustar_logit", src11); k1 <- grep("^RHS_SIN_PAND", src11)
# funciones auxiliares (reintervenir, efectos, bloque, predecir_cf, mostrar)
k2 <- grep("^# --- 1\\. Funciones auxiliares", src11); k3 <- grep("^resumen <- list\\(\\)", src11) - 1
stopifnot(length(c(k0, k1, k2, k3)) == 4)
eval(parse(text = src11[c(k0:k1, k2:k3)], encoding = "UTF-8"))
set.seed(20191001)

# Contraste del modelo principal con el ACV: debe coincidir con el script 08
pr <- bloque(datos_bin(d_principal, "dem"), datos_bin(d_principal, "acv"), RHS, "Principal")
stopifnot(abs(filter(pr$ef, termino == "Cambio de pendiente (por año)")$est[1] - 1.0772975) < 1e-6)
cat("Modelo principal reconstruido: OK\n")

# --- 1. Celdas con diabetes (misma construcción que A5 del script 11) --------
mic <- readRDS("03_datos/defunciones_limpias.rds")
mic <- mic %>% filter(edad_40mas %in% TRUE, !is.na(sexo), !is.na(fecha_def)) %>%
  mutate(mes = as.Date(format(fecha_def, "%Y-%m-01")), anio = as.integer(format(fecha_def, "%Y")),
         c3 = substr(causa4, 1, 3), sexo = as.character(sexo), grupo_edad = as.character(grupo_edad)) %>%
  filter(mes >= as.Date("2013-01-01"), mes <= as.Date("2025-12-01"))
cel5 <- mic %>% group_by(mes, sexo, grupo_edad) %>%
  summarise(total_def = n(), mal_def = sum(substr(causa4, 1, 1) %in% "R"),
            dm_esp = sum(c3 %in% c("E10", "E11", "E12", "E13")), dm_noesp = sum(c3 %in% "E14"),
            .groups = "drop")
con_dm <- function(d) {   # agrega diabetes y causas bien definidas a cualquier ventana de celdas
  d %>% mutate(sexo = as.character(sexo), grupo_edad = as.character(grupo_edad)) %>%
    dplyr::select(-any_of(c("total_def", "mal_def", "dm_esp", "dm_noesp"))) %>%
    left_join(cel5, by = c("mes", "sexo", "grupo_edad")) %>%
    mutate(across(c(total_def, mal_def, dm_esp, dm_noesp), ~ coalesce(.x, 0L)),
           sexo = factor(sexo), grupo_edad = factor(grupo_edad, levels = edades),
           cod2018 = as.integer(mes >= as.Date("2018-01-01")))
}
bin_dm <- function(d) d %>% mutate(y_bin = dm_esp, n_bin = dm_esp + dm_noesp) %>% filter(n_bin > 0)
bin_bd <- function(d) d %>% mutate(y_bin = total_def - mal_def, n_bin = total_def) %>% filter(n_bin > 0)
d5 <- con_dm(d_principal)
desde <- function(ini) agregar_terminos(filter(celdas, mes >= as.Date(ini)) %>%
                                          mutate(sexo = as.character(sexo), grupo_edad = as.character(grupo_edad)),
                                        inicio = as.Date(ini))

# =============================================================================
# D1. CONTRASTE DEMENCIA / DIABETES EN LAS VARIANTES DE SENSIBILIDAD
# =============================================================================
cat("\n\n########## D1. CONTRASTE CON DIABETES EN SENSIBILIDAD ##########\n")
RHS_SEXO <- "tt + ges + tpost + pand + s1 + c1 + s2 + c2 + grupo_edad"
var_d1 <- list(
  list("Modelo principal (ene-2014 a dic-2025)", d5, RHS, "dem"),
  list("Sin 2024–2025 (preliminares)", filter(d5, anio <= 2023), RHS, "dem"),
  list("Sin 2020–2021 (pandemia)", filter(d5, !(anio %in% 2020:2021)), RHS, "dem"),
  list("Sin mar-2020 a dic-2022 (pandemia completa)", filter(d5, pand == 0), RHS_SIN_PAND, "dem"),
  list("Sin oct-2019 a feb-2020 (estallido social)",
       filter(d5, !(mes >= as.Date("2019-10-01") & mes <= as.Date("2020-02-01"))), RHS, "dem"),
  list("Intervención en ene-2020", reintervenir(d5, as.Date("2020-01-01")), RHS, "dem"),
  list("R54 en el denominador de la demencia", d5, RHS, "dem_r54"),
  list("Tendencia previa desde ene-2016", con_dm(desde("2016-01-01")), RHS, "dem"),
  list("Tendencia previa desde ene-2017", con_dm(desde("2017-01-01")), RHS, "dem"),
  list("Mujeres", filter(d5, sexo == "mujer"), RHS_SEXO, "dem"),
  list("Hombres", filter(d5, sexo == "hombre"), RHS_SEXO, "dem"))
d1 <- list(); modelos_d1 <- list()
for (v in var_d1) {
  b <- bloque(datos_bin(v[[2]], v[[4]]), bin_dm(v[[2]]), v[[3]], v[[1]], "diabetes especificada")
  d1[[v[[1]]]] <- b$ef; modelos_d1[[v[[1]]]] <- b
}
# Escalón de codificación en ene-2018 solo en la diabetes
b18 <- bloque(datos_bin(d5, "dem"), bin_dm(d5), RHS, "Diabetes con escalón en ene-2018",
              "diabetes especificada", extra_ctl = "cod2018")
d1[["esc2018"]] <- b18$ef
# Driscoll–Kraay con rezago 12
con_l12 <- function(m) { m$V <- vcov_dk(m$fit, m$df$t_mes, L = 12); m }
bp <- modelos_d1[[1]]
d1[["L12"]] <- bind_rows(
  efectos(con_l12(bp$m_dem)) %>% mutate(resultado = "Especificidad demencia", medida = "OR"),
  efectos(con_l12(bp$m_ctl)) %>% mutate(resultado = "Control: diabetes especificada", medida = "OR"),
  efectos(con_l12(bp$m_conj), pref = "grupodemencia:") %>%
    mutate(resultado = "Contraste demencia / diabetes especificada", medida = "Razón de OR")) %>%
  mutate(analisis = "Driscoll–Kraay con rezago de 12 meses")
d1 <- bind_rows(d1)
# Comprobación: el principal reproduce A5 del script 11
a5 <- read_csv("04_resultados/revision/A5_segundos_controles.csv", show_col_types = FALSE) %>%
  filter(analisis == "A5 diabetes", resultado == "Contraste demencia / diabetes especificada",
         termino == "Cambio de pendiente (por año)")
chk <- filter(d1, analisis == "Modelo principal (ene-2014 a dic-2025)",
              resultado == "Contraste demencia / diabetes especificada", termino == "Cambio de pendiente (por año)")
stopifnot(abs(chk$est - a5$est) < 1e-8)
cat("Contraste principal con diabetes = A5 del script 11: OK\n")
print(mostrar(filter(d1, termino == "Cambio de pendiente (por año)")), right = FALSE)
write_csv(d1, file.path(SAL, "D1_diabetes_sensibilidad.csv"))

# "Efecto" de la diabetes en 2025 frente a su contrafactual (misma lógica que la demencia)
set.seed(20191001)
dm_abs <- predecir(bp$m_ctl, "binom", por = "anio") %>% filter(anio == 2025)
set.seed(20191001)
dm_mes <- predecir(bp$m_ctl, "binom", por = "mes")
cat("Diabetes 2025, diferencia con su valor esperado sin GES:",
    ppt(dm_abs$diferencia, dm_abs$dif_li, dm_abs$dif_ls), "\n")
write_csv(dm_abs, file.path(SAL, "D1_diabetes_contrafactual_2025.csv"))
write_csv(dm_mes, file.path(SAL, "D1_diabetes_contrafactual_mensual.csv"))

# =============================================================================
# D2. RESULTADO ALTERNATIVO: TASAS DE DEMENCIA ESPECIFICADA Y NO ESPECIFICADA
# =============================================================================
cat("\n\n########## D2. TASAS DE DEMENCIA ESPECIFICADA Y NO ESPECIFICADA ##########\n")
dd <- mutate(d_principal, noesp_r54 = dem_noesp + r54)
stopifnot(all(dd$dem_esp + dd$dem_noesp == dd$dem_total))
mods_d2 <- list(
  "Demencia especificada (G30, F01, G31.0, G31.8)" = ajustar_nb(dd, "dem_esp"),
  "Demencia no especificada (F03, G31.1, G31.9)"   = ajustar_nb(dd, "dem_noesp"),
  "No especificada + senilidad (R54)"              = ajustar_nb(dd, "noesp_r54"),
  "Alzheimer (G30)"                                = ajustar_nb(dd, "alz"))
d2 <- bind_rows(lapply(names(mods_d2), function(n)
  efectos_sti(mods_d2[[n]]) %>% mutate(resultado = n, medida = "IRR", ventana = "Principal (2014–2025)")))
# Período previo más corto (inicio 2016 y 2017), como en la mortalidad total
for (ini in c("2016-01-01", "2017-01-01")) {
  dh <- desde(ini)
  d2 <- bind_rows(d2,
    efectos_sti(ajustar_nb(dh, "dem_esp")) %>% mutate(resultado = "Demencia especificada (G30, F01, G31.0, G31.8)"),
    efectos_sti(ajustar_nb(dh, "dem_noesp")) %>% mutate(resultado = "Demencia no especificada (F03, G31.1, G31.9)")) %>%
    mutate(medida = "IRR", ventana = ifelse(is.na(ventana), paste("Inicio en", substr(ini, 1, 4)), ventana))
}
print(as.data.frame(d2 %>% mutate(txt = ictx(est, li, ls, 3)) %>% dplyr::select(ventana, resultado, termino, txt)),
      right = FALSE)
write_csv(d2, file.path(SAL, "D2_tasas_especificada_no_especificada.csv"))
# Efecto absoluto en 2025 (muertes observadas ajustadas frente a esperadas sin GES)
set.seed(20191001)
d2_abs <- bind_rows(lapply(names(mods_d2)[1:2], function(n)
  predecir(mods_d2[[n]], "conteo", por = "anio") %>% filter(anio == 2025) %>% mutate(resultado = n)))
print(as.data.frame(d2_abs %>% dplyr::select(resultado, observado, ajustado, contrafactual, razon, razon_li, razon_ls) %>%
                      mutate(across(where(is.numeric), ~ round(.x, 3)))))
write_csv(d2_abs, file.path(SAL, "D2_contrafactual_2025.csv"))
d2_dg <- bind_rows(lapply(names(mods_d2), function(n)
  diag_resid(mods_d2[[n]]$fit, mods_d2[[n]]$df, "conteo") %>% mutate(resultado = n)))
write_csv(d2_dg, file.path(SAL, "D2_diagnostico.csv"))

# =============================================================================
# D3. COMPOSICIÓN DEL PERÍODO PREVIO: SUBTIPOS Y R54 POR AÑO, 2013–2025
# =============================================================================
cat("\n\n########## D3. MUERTES ANUALES POR SUBTIPO Y R54 ##########\n")
d3 <- celdas %>% group_by(anio) %>%
  summarise(demencia_total = sum(dem_total), especificada = sum(dem_esp), no_especificada = sum(dem_noesp),
            alzheimer = sum(alz), senilidad_R54 = sum(r54)) %>%
  mutate(pct_especificada = 100 * especificada / demencia_total,
         pct_especificada_con_R54 = 100 * especificada / (demencia_total + senilidad_R54))
print(as.data.frame(d3 %>% mutate(across(starts_with("pct"), ~ round(.x, 1)))))
write_csv(d3, file.path(SAL, "D3_subtipos_R54_anual.csv"))

# =============================================================================
# D4. CAMBIO DE CODIFICACIÓN DE LA DIABETES (2017–2019), CÓDIGOS DE 4 CARACTERES
# =============================================================================
cat("\n\n########## D4. DIABETES POR CÓDIGO, 2016–2019 ##########\n")
d4 <- mic %>% filter(c3 %in% c("E10", "E11", "E12", "E13", "E14"), anio %in% 2016:2019) %>%
  count(anio, causa4) %>% pivot_wider(names_from = anio, values_from = n, values_fill = 0) %>%
  mutate(cambio_2017_2018 = `2018` - `2017`) %>% arrange(desc(abs(cambio_2017_2018)))
print(as.data.frame(head(d4, 20)))
d4_c3 <- mic %>% filter(c3 %in% c("E10", "E11", "E12", "E13", "E14"), anio %in% 2016:2019) %>%
  count(anio, c3) %>% pivot_wider(names_from = anio, values_from = n, values_fill = 0)
print(as.data.frame(d4_c3))
write_csv(d4, file.path(SAL, "D4_diabetes_codigos_2016_2019.csv"))
write_csv(d4_c3, file.path(SAL, "D4_diabetes_c3_2016_2019.csv"))
rm(mic); invisible(gc())

# =============================================================================
# D5. DATOS PRELIMINARES: CON Y SIN 2024–2025
# =============================================================================
cat("\n\n########## D5. CON Y SIN 2024–2025 ##########\n")
d23 <- filter(d_principal, anio <= 2023)
m_esp23 <- ajustar_logit(datos_bin(d23, "dem"))
m_mor23 <- ajustar_nb(d23, "dem_total")
bd_full <- bloque(datos_bin(d5, "dem"), bin_bd(d5), RHS, "Con 2024–2025", "causas bien definidas")$ef
bd_23   <- bloque(datos_bin(filter(d5, anio <= 2023), "dem"), bin_bd(filter(d5, anio <= 2023)), RHS,
                  "Sin 2024–2025", "causas bien definidas")$ef
d5r <- bind_rows(
  efectos_sti(principal_dem <- ajustar_logit(datos_bin(d_principal, "dem"))) %>%
    mutate(resultado = "Especificidad demencia", ventana = "Con 2024–2025"),
  efectos_sti(m_esp23) %>% mutate(resultado = "Especificidad demencia", ventana = "Sin 2024–2025"),
  efectos_sti(ajustar_nb(d_principal, "dem_total")) %>% mutate(resultado = "Mortalidad por demencia", ventana = "Con 2024–2025"),
  efectos_sti(m_mor23) %>% mutate(resultado = "Mortalidad por demencia", ventana = "Sin 2024–2025"),
  bd_full %>% filter(resultado == "Control: causas bien definidas") %>% rename(ventana = analisis),
  bd_23 %>% filter(resultado == "Control: causas bien definidas") %>% rename(ventana = analisis),
  filter(d1, resultado == "Contraste demencia / diabetes especificada",
         analisis %in% c("Modelo principal (ene-2014 a dic-2025)", "Sin 2024–2025 (preliminares)")) %>%
    mutate(ventana = ifelse(grepl("principal", analisis), "Con 2024–2025", "Sin 2024–2025")))
print(as.data.frame(d5r %>% filter(termino == "Cambio de pendiente (por año)") %>%
                      mutate(txt = ictx(est, li, ls, 3)) %>% dplyr::select(resultado, ventana, txt)), right = FALSE)
write_csv(d5r, file.path(SAL, "D5_preliminares.csv"))

# =============================================================================
# D6. DATOS DE REPRODUCIBILIDAD
# =============================================================================
cat("\n\n########## D6. REPRODUCIBILIDAD ##########\n")
md <- pr$m_dem
d6 <- tibble(
  dato = c("Meses en el modelo", "Meses antes del GES", "Grupos de edad", "Celdas posibles (mes × sexo × edad)",
           "Celdas en el modelo de especificidad (con al menos una muerte por demencia)",
           "Celdas en el modelo de mortalidad", "Rezago de Driscoll–Kraay (floor(4·(T/100)^(2/9)))",
           "Ljung–Box (12 rezagos), residuos mensuales, especificidad: p",
           "Ljung–Box (12 rezagos), residuos mensuales, mortalidad: p",
           "Dispersión de Pearson, especificidad", "Grupos de edad (detalle)"),
  valor = c(length(unique(d_principal$mes)), length(unique(d_principal$mes[d_principal$ges == 0])),
            length(edades), length(unique(d_principal$mes)) * 2 * length(edades),
            nrow(md$df), nrow(d_principal), L_DK,
            diag_resid(md$fit, md$df, "binom")$p_lb,
            {mm <- ajustar_nb(d_principal, "dem_total"); diag_resid(mm$fit, mm$df, "conteo")$p_lb},
            diag_resid(md$fit, md$df, "binom")$dispersion_celdas,
            NA))
d6$valor_txt <- c(as.character(d6$valor[1:7]), formatC(d6$valor[8:10], format = "f", digits = 4), paste(edades, collapse = "; "))
print(as.data.frame(d6 %>% dplyr::select(dato, valor_txt)), right = FALSE)
write_csv(d6 %>% dplyr::select(dato, valor_txt), file.path(SAL, "D6_reproducibilidad.csv"))

cat("\n"); print(sessionInfo())
cat("\nFin del script 14.\n")
