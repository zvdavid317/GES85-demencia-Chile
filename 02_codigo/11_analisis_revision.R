# =============================================================================
# 02_codigo/11_analisis_revision.R
# Análisis adicionales pedidos en la revisión por pares (informe M1–M6, A1–A9).
# NO modifica el modelo principal ni sus salidas: reutiliza, sin cambios, las
# funciones del script 08 (secciones 1 a 5: lectura, términos, Driscoll–Kraay,
# ajuste y predicción) y las de tasas directas del script 07.
#
#   A1. Fechas placebo (oct-2016, oct-2017) con datos ene-2014 a sep-2019.
#   A2. Quiebre estimado desde los datos (strucchange y segmented).
#   A3. Especificados no-Alzheimer: (F01 + G31.0 + G31.8) / total de demencias.
#   A4. Confusores temporales: lavado oct-2019–feb-2020; sin mar-2020–dic-2022;
#       intervención en ene-2020.
#   A5. Segundo control (opcional): diabetes especificada (E10–E13)/(E10–E14) y
#       causas bien definidas (1 − R00–R99) entre todas las muertes ≥40.
#   A6. Contrafactual conservador con tendencia previa plana.
#   V.  Verificaciones: dispersión y quasi-binomial; Driscoll–Kraay rezago 12;
#       ACV con escalón en ene-2018; serie anual de R54; tasas brutas 2017–2022
#       con tres definiciones (comparación con Barría-Sandoval et al., 2024).
#
# Entradas: 03_datos/defunciones_mensuales_40mas.csv, poblacion_mensual_40mas.csv,
#           series_mensuales_def_2013_2025.csv, defunciones_limpias.rds
# Salidas : 04_resultados/revision/*.csv y log_11.txt
# Uso     : Rscript 02_codigo/11_analisis_revision.R  (desde la raíz del paquete)
# Paquetes: dplyr, tidyr, readr, sandwich, MASS, strucchange, segmented
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(readr)
  library(strucchange); library(segmented)
})
stopifnot(requireNamespace("MASS", quietly = TRUE),
          requireNamespace("sandwich", quietly = TRUE))

SAL <- "04_resultados/revision"
dir.create(SAL, showWarnings = FALSE, recursive = TRUE)
log_con <- file(file.path(SAL, "log_11.txt"), open = "wt", encoding = "UTF-8")
sink(log_con, split = TRUE)
on.exit({ sink(); close(log_con) }, add = TRUE)
options(width = 200, dplyr.summarise.inform = FALSE)

# --- 0. Cargar las funciones del script 08 sin ejecutar sus modelos ----------
# Se evalúan solo las líneas entre "INICIO <- ..." y "# --- 6." (constantes,
# lectura, celdas, términos, vcov_dk, razon, diag_resid, ajuste, predecir,
# correr_bloque). Así el modelo es exactamente el mismo.
src08 <- readLines("02_codigo/08_series_interrumpidas.R", encoding = "UTF-8")
i0 <- grep("^INICIO\\s*<-", src08); i1 <- grep("^# --- 6\\.", src08) - 1
stopifnot(length(i0) == 1, length(i1) == 1, i1 > i0)
eval(parse(text = src08[i0:i1], encoding = "UTF-8"))
stopifnot(exists("celdas"), exists("vcov_dk"), exists("predecir"), L_DK == 4)

# Funciones de tasas directas del script 07 (estándar OMS y Fay–Feuer)
src07 <- readLines("02_codigo/07_tasas_ajustadas.R", encoding = "UTF-8")
j0 <- grep("^# --- 2\\. Población estándar", src07)
j1 <- grep("^# --- 5\\. Tasas por año", src07) - 1
eval(parse(text = src07[c(j0:(grep("^# --- 3\\.", src07) - 1),
                          grep("^# --- 4\\.", src07):j1)], encoding = "UTF-8"))
stopifnot(exists("tasa_directa"), exists("estandar"))

# Envoltorio de ajustar_logit(): en ventanas cortas (p. ej., placebo ene-2014 a
# sep-2019) alguna interacción sexo × edad queda redundante (celdas 40–44 años
# casi vacías) y glm() la deja en NA. Su coeficiente se fija en 0 y su varianza
# en 0 (equivale a omitirla: la columna es combinación lineal de otras). Solo se
# permite en términos de ajuste sexo × edad, nunca en los de la STI. En el
# modelo principal no ocurre, así que no cambia nada.
ajustar_logit_08 <- ajustar_logit
ajustar_logit <- function(df, rhs = RHS) {
  m <- ajustar_logit_08(df, rhs = rhs)
  b <- coef(m$fit)
  if (anyNA(b)) {
    na <- names(b)[is.na(b)]
    stopifnot(all(grepl("sexo|grupo_edad", na)))
    V <- matrix(0, length(b), length(b), dimnames = list(names(b), names(b)))
    V[!is.na(b), !is.na(b)] <- m$V
    m$fit$coefficients[is.na(b)] <- 0; m$V <- V
    cat("  [aviso] término(s) de ajuste redundante(s) fijado(s) en 0:", paste(na, collapse = ", "), "\n")
  }
  m
}

set.seed(20191001)
fmt  <- function(x, d = 2) formatC(x, digits = d, format = "f", decimal.mark = ",")
ictx <- function(est, li, ls, d = 2) paste0(fmt(est, d), " (", fmt(li, d), "–", fmt(ls, d), ")")
ppt  <- function(est, li, ls, d = 1) paste0(ifelse(est >= 0, "+", ""), fmt(100 * est, d), " pp (",
                                             fmt(100 * li, d), " a ", fmt(100 * ls, d), ")")
d_principal <- filter(celdas, mes >= INICIO)
RHS_SIN_PAND <- "tt + ges + tpost + s1 + c1 + s2 + c2 + sexo * grupo_edad"

# --- 1. Funciones auxiliares (no cambian el modelo) ---------------------------
# Redefine nivel y pendiente para una fecha de intervención distinta
reintervenir <- function(df, f_int) {
  df %>% mutate(ges = as.integer(mes >= f_int),
                tpost = ges * meses_entre(f_int, mes) / 12)
}
# Efectos de la STI para los términos presentes (con o sin pandemia)
efectos <- function(m, pref = "") {
  b <- names(coef(m$fit)); out <- list(
    razon(m$fit, m$V, paste0(pref, "tt"))             %>% mutate(termino = "Tendencia previa (por año)"),
    razon(m$fit, m$V, paste0(pref, "ges"))            %>% mutate(termino = "Cambio de nivel"),
    razon(m$fit, m$V, paste0(pref, "tpost"))          %>% mutate(termino = "Cambio de pendiente (por año)"),
    razon(m$fit, m$V, paste0(pref, c("tt", "tpost"))) %>% mutate(termino = "Tendencia posterior (por año)"))
  if (paste0(pref, "pand") %in% b)
    out <- c(out, list(razon(m$fit, m$V, paste0(pref, "pand")) %>% mutate(termino = "Pandemia")))
  bind_rows(out) %>% relocate(termino)
}
# Demencia, control y contraste (modelo conjunto con interacción completa).
# d_dem y d_ctl ya traen y_bin y n_bin. extra_ctl: término que solo afecta al control.
bloque <- function(d_dem, d_ctl, rhs, etiqueta, ctl_nombre = "ACV", extra_ctl = NULL) {
  m_dem <- ajustar_logit(d_dem, rhs = rhs)
  m_ctl <- ajustar_logit(d_ctl, rhs = if (is.null(extra_ctl)) rhs else paste(rhs, "+", extra_ctl))
  dj <- bind_rows(d_dem %>% mutate(grupo = "demencia"), d_ctl %>% mutate(grupo = "control")) %>%
    mutate(grupo = factor(grupo, levels = c("control", "demencia")))
  rhs_j <- paste0("grupo * (", rhs, ")")
  if (!is.null(extra_ctl)) {
    dj[[paste0(extra_ctl, "_ctl")]] <- dj[[extra_ctl]] * (dj$grupo == "control")
    rhs_j <- paste0(rhs_j, " + ", extra_ctl, "_ctl")
  }
  m_conj <- ajustar_logit(dj, rhs = rhs_j)
  # Comprobación: sin término extra, el conjunto reproduce los modelos separados
  if (is.null(extra_ctl))
    stopifnot(abs(coef(m_conj$fit)["tpost"] + coef(m_conj$fit)["grupodemencia:tpost"] -
                  coef(m_dem$fit)["tpost"]) < 1e-6)
  ef <- bind_rows(
    efectos(m_dem) %>% mutate(resultado = "Especificidad demencia", medida = "OR"),
    efectos(m_ctl) %>% mutate(resultado = paste("Control:", ctl_nombre), medida = "OR"),
    efectos(m_conj, pref = "grupodemencia:") %>%
      mutate(resultado = paste("Contraste demencia /", ctl_nombre), medida = "Razón de OR")) %>%
    mutate(analisis = etiqueta)
  list(ef = ef, m_dem = m_dem, m_ctl = m_ctl, m_conj = m_conj)
}
# Predicción marginal con un contrafactual arbitrario (misma lógica que predecir)
predecir_cf <- function(m, df0, por = "anio") {
  fit <- m$fit; df <- m$df
  tt_obj <- delete.response(terms(fit))
  X1 <- model.matrix(tt_obj, df, xlev = fit$xlevels)
  X0 <- model.matrix(tt_obj, df0, xlev = fit$xlevels)
  B <- MASS::mvrnorm(N_SIM, coef(fit), m$V)
  w <- df$n_bin; g <- df[[por]]
  P1 <- rowsum(w * plogis(X1 %*% t(B)), g, reorder = TRUE)
  P0 <- rowsum(w * plogis(X0 %*% t(B)), g, reorder = TRUE)
  pt1 <- rowsum(w * plogis(X1 %*% coef(fit)), g, reorder = TRUE)[, 1]
  pt0 <- rowsum(w * plogis(X0 %*% coef(fit)), g, reorder = TRUE)[, 1]
  den <- rowsum(w, g, reorder = TRUE)[, 1]
  obs <- rowsum(df$y_bin, g, reorder = TRUE)[, 1]
  q <- function(M) apply(M, 1, quantile, c(.025, .975))
  tibble(!!por := sort(unique(g)), observado = obs / den, ajustado = pt1 / den,
         contrafactual = pt0 / den, contraf_li = q(P0 / den)[1, ], contraf_ls = q(P0 / den)[2, ],
         diferencia = (pt1 - pt0) / den,
         dif_li = q((P1 - P0) / den)[1, ], dif_ls = q((P1 - P0) / den)[2, ])
}
mostrar <- function(e) e %>%
  mutate(txt = paste0(ictx(est, li, ls, 3), ifelse(p < 0.001, " p<0,001", paste0(" p=", fmt(p, 3))))) %>%
  dplyr::select(any_of(c("analisis", "resultado", "termino", "txt"))) %>% as.data.frame()

resumen <- list()   # filas de la Tabla S6 ampliada

# Modelo principal (reconstruido con las mismas funciones; debe dar OR 1,077)
principal <- bloque(datos_bin(d_principal, "dem"), datos_bin(d_principal, "acv"), RHS,
                    "Principal (2014–2025)")
pend_princ <- filter(principal$ef, termino == "Cambio de pendiente (por año)")
stopifnot(abs(pend_princ$est[1] - 1.0772975) < 1e-6, abs(pend_princ$est[3] - 1.1701482) < 1e-6)
cat("Modelo principal reconstruido: OR pendiente demencia",
    fmt(pend_princ$est[1], 4), "; razón de OR", fmt(pend_princ$est[3], 4), "(coincide con el 08)\n")

# =============================================================================
# A1. FECHAS PLACEBO (solo ene-2014 a sep-2019; sin término de pandemia)
# =============================================================================
cat("\n\n########## A1. FECHAS PLACEBO ##########\n")
d_pre <- filter(d_principal, mes < F_GES)
stopifnot(length(unique(d_pre$mes)) == 69, all(d_pre$pand == 0))
a1 <- list()
for (fp in c("2016-10-01", "2017-10-01")) {
  dp <- reintervenir(d_pre, as.Date(fp))
  cat("Placebo", fp, ": meses antes =", length(unique(dp$mes[dp$ges == 0])),
      "; después =", length(unique(dp$mes[dp$ges == 1])), "\n")
  a1[[fp]] <- bloque(datos_bin(dp, "dem"), datos_bin(dp, "acv"), RHS_SIN_PAND,
                     paste("A1 placebo", format(as.Date(fp), "%m-%Y")))$ef
}
a1 <- bind_rows(a1); print(mostrar(a1), right = FALSE)
write_csv(a1, file.path(SAL, "A1_placebo.csv"))

# =============================================================================
# A2. QUIEBRE ESTIMADO DESDE LOS DATOS
# =============================================================================
cat("\n\n########## A2. QUIEBRE ESTIMADO ##########\n")
mens <- d_principal %>% group_by(mes, t_mes, tt, m, s1, c1, s2, c2, pand) %>%
  summarise(acv_tot = sum(acv_esp + acv_noesp),   # antes de resumir acv_esp
            dem_esp = sum(dem_esp), dem_tot = sum(dem_total),
            acv_esp = sum(acv_esp), .groups = "drop") %>%
  arrange(mes)
stopifnot(nrow(mens) == 144)
# Control: el índice mensual debe coincidir con la serie de la etapa 2
chk_m <- inner_join(mens, ser %>% transmute(mes = as.Date(mes), idx_dem, idx_acv), by = "mes")
stopifnot(nrow(chk_m) == 144, max(abs(chk_m$dem_esp / chk_m$dem_tot - chk_m$idx_dem)) < 1e-12,
          max(abs(chk_m$acv_esp / chk_m$acv_tot - chk_m$idx_acv)) < 1e-12)
fecha_de_tt <- function(tt) seq(INICIO, by = "month", length.out = 200)[round(tt * 12) + 1]
fmt_mes <- function(f) format(f, "%m-%Y")

a2_filas <- list(); a2_tabla_bic <- list()
for (serie in c("demencia", "ACV")) {
  y <- if (serie == "demencia") mens$dem_esp else mens$acv_esp
  n <- if (serie == "demencia") mens$dem_tot else mens$acv_tot
  for (variante in c("estacionalidad", "estacionalidad + pandemia")) {
    # (a) strucchange: tendencia segmentada (nivel y pendiente cambian) sobre el
    #     logit del índice mensual, después de quitar la estacionalidad (y la
    #     pandemia en la variante) estimadas junto con una tendencia lineal.
    z  <- qlogis(y / n)
    f1 <- if (variante == "estacionalidad") z ~ tt + s1 + c1 + s2 + c2 else z ~ tt + s1 + c1 + s2 + c2 + pand
    aux <- lm(f1, data = mens)
    quitar <- c("s1", "c1", "s2", "c2", if (variante != "estacionalidad") "pand")
    zz <- z - as.vector(as.matrix(mens[, quitar]) %*% coef(aux)[quitar])
    dz <- data.frame(zz = zz, tt = mens$tt)
    bp <- breakpoints(zz ~ tt, data = dz, h = 0.15)
    s  <- summary(bp)$RSS
    a2_tabla_bic[[paste(serie, variante)]] <- tibble(serie, variante, n_quiebres = as.integer(colnames(s)),
                                                     BIC = s["BIC", ], RSS = s["RSS", ])
    m_bic <- as.integer(colnames(s)[which.min(s["BIC", ])])
    for (k in sort(unique(c(1, m_bic)))) {
      if (k == 0) next
      ci <- confint(bp, breaks = k)$confint   # índices: último mes del segmento
      ci[ci < 1] <- 1; ci[ci > 143] <- 143
      for (r in seq_len(nrow(ci))) a2_filas[[length(a2_filas) + 1]] <- tibble(
        serie, variante, metodo = "strucchange (nivel + pendiente)",
        modelo = paste0(k, " quiebre(s)", ifelse(k == m_bic, " [óptimo BIC]", "")),
        quiebre = r, fecha = fmt_mes(mens$mes[ci[r, 2] + 1]),
        li = fmt_mes(mens$mes[ci[r, 1] + 1]), ls = fmt_mes(mens$mes[ci[r, 3] + 1]))
    }
    if (m_bic == 0) a2_filas[[length(a2_filas) + 1]] <- tibble(serie, variante,
      metodo = "strucchange (nivel + pendiente)", modelo = "0 quiebres [óptimo BIC]",
      quiebre = NA, fecha = "—", li = "—", ls = "—")
    # (b) segmented: quiebre de pendiente (continuo) en la logística quasi-binomial
    #     del índice mensual, con estacionalidad (y pandemia en la variante).
    # (proporción con pesos = n: es la misma logística que cbind(y, n − y))
    dm <- as.data.frame(mutate(mens, prop = y / n, n = n))
    f2 <- if (variante == "estacionalidad") prop ~ tt + s1 + c1 + s2 + c2 else
      prop ~ tt + s1 + c1 + s2 + c2 + pand
    g0 <- glm(f2, family = quasibinomial, data = dm, weights = n)
    dav <- davies.test(g0, seg.Z = ~ tt, k = 10)
    for (np in 1:2) {
      sg <- tryCatch(segmented(g0, seg.Z = ~ tt, npsi = np,
                               control = seg.control(n.boot = 50, seed = 20191001)),
                     error = function(e) NULL)
      if (is.null(sg) || is.null(sg$psi)) {
        a2_filas[[length(a2_filas) + 1]] <- tibble(serie, variante, metodo = "segmented (pendiente)",
          modelo = paste0(np, " quiebre(s): no converge"), quiebre = NA, fecha = "—", li = "—", ls = "—")
        next
      }
      ci <- confint(sg)
      for (r in seq_len(nrow(ci))) a2_filas[[length(a2_filas) + 1]] <- tibble(
        serie, variante, metodo = "segmented (pendiente)",
        modelo = paste0(np, " quiebre(s); Davies p=", fmt(dav$p.value, 3)),
        quiebre = r, fecha = fmt_mes(fecha_de_tt(ci[r, 1])),
        li = fmt_mes(fecha_de_tt(max(0, ci[r, 2]))), ls = fmt_mes(fecha_de_tt(min(143 / 12, ci[r, 3]))))
    }
  }
}
a2 <- bind_rows(a2_filas); print(as.data.frame(a2), right = FALSE)
cat("\nBIC por número de quiebres (strucchange):\n")
print(as.data.frame(bind_rows(a2_tabla_bic) %>% mutate(across(c(BIC, RSS), ~ round(.x, 2)))))
write_csv(a2, file.path(SAL, "A2_quiebres.csv"))
write_csv(bind_rows(a2_tabla_bic), file.path(SAL, "A2_quiebres_BIC.csv"))

# =============================================================================
# A3. ESPECIFICADOS NO-ALZHEIMER: (F01 + G31.0 + G31.8) / total de demencias
# =============================================================================
cat("\n\n########## A3. ESPECIFICADOS NO-ALZHEIMER ##########\n")
extra <- def %>%
  filter(grupo_causa %in% c("dem_vascular", "dem_frontotemporal", "dem_lewy_otras_degenerativas")) %>%
  mutate(mes = as.Date(mes_fecha)) %>%
  group_by(mes, sexo, grupo_edad, grupo_causa) %>% summarise(d = sum(defunciones), .groups = "drop") %>%
  pivot_wider(names_from = grupo_causa, values_from = d, values_fill = 0) %>%
  transmute(mes, sexo, grupo_edad, vasc = dem_vascular, ftd = dem_frontotemporal,
            lewy = dem_lewy_otras_degenerativas)
d3 <- d_principal %>% mutate(sexo = as.character(sexo), grupo_edad = as.character(grupo_edad)) %>%
  left_join(extra, by = c("mes", "sexo", "grupo_edad")) %>%
  mutate(sexo = factor(sexo), grupo_edad = factor(grupo_edad, levels = edades))
stopifnot(!anyNA(d3$vasc), all(d3$alz + d3$vasc + d3$ftd + d3$lewy == d3$dem_esp))

conteos_a3 <- def %>% filter(grepl("^dem_", grupo_causa), grupo_causa != "dem_asterisco_revisar") %>%
  group_by(anio, grupo_causa) %>% summarise(d = sum(defunciones), .groups = "drop") %>%
  pivot_wider(names_from = grupo_causa, values_from = d) %>%
  transmute(anio, G30 = dem_alzheimer, F01 = dem_vascular, G31.0 = dem_frontotemporal,
            G31.8 = dem_lewy_otras_degenerativas, no_especificada = dem_no_especificada,
            total = G30 + F01 + G31.0 + G31.8 + no_especificada,
            no_alz_especif = F01 + G31.0 + G31.8, prop_no_alz = no_alz_especif / total,
            G31.0_G31.8 = G31.0 + G31.8, prop_alz = G30 / total)
print(as.data.frame(conteos_a3 %>% mutate(across(starts_with("prop"), ~ round(100 * .x, 2)))))
write_csv(conteos_a3, file.path(SAL, "A3_conteos_anuales.csv"))

a3_res <- list(); a3_abs <- list()
defs_a3 <- list(
  "No-Alzheimer especificada (F01+G31.0+G31.8)" = function(d) mutate(d, y_bin = vasc + ftd + lewy, n_bin = dem_total),
  "Exploratorio: G31.0+G31.8 (sin F01)"         = function(d) mutate(d, y_bin = ftd + lewy, n_bin = dem_total),
  "Proporción de Alzheimer (G30), referencia"   = function(d) mutate(d, y_bin = alz, n_bin = dem_total))
for (nm in names(defs_a3)) {
  dd <- defs_a3[[nm]](d3) %>% filter(n_bin > 0)
  mm <- ajustar_logit(dd)
  a3_res[[nm]] <- efectos(mm) %>% mutate(resultado = nm, medida = "OR", analisis = "A3")
  set.seed(20191001)
  a3_abs[[nm]] <- predecir(mm, "binom", por = "anio") %>% filter(anio == 2025) %>% mutate(resultado = nm)
  # Contraste con el ACV (misma lógica que el principal)
  a3_res[[paste(nm, "contraste")]] <- bloque(dd, datos_bin(d_principal, "acv"), RHS, "A3")$ef %>%
    filter(grepl("^Contraste", resultado)) %>% mutate(resultado = paste(nm, "/ ACV"))
}
a3_res <- bind_rows(a3_res); a3_abs <- bind_rows(a3_abs)
print(mostrar(a3_res), right = FALSE)
print(as.data.frame(a3_abs %>% mutate(across(where(is.numeric), ~ signif(.x, 4)))))
write_csv(a3_res, file.path(SAL, "A3_no_alzheimer_efectos.csv"))
write_csv(a3_abs, file.path(SAL, "A3_no_alzheimer_contrafactual_2025.csv"))

# =============================================================================
# A4. CONFUSORES TEMPORALES
# =============================================================================
cat("\n\n########## A4. CONFUSORES TEMPORALES ##########\n")
a4 <- list()
# a) Lavado del estallido social: sin oct-2019 a feb-2020 (GES y pendiente igual)
da <- filter(d_principal, !(mes >= as.Date("2019-10-01") & mes <= as.Date("2020-02-01")))
stopifnot(length(unique(da$mes)) == 139)
a4$a <- bloque(datos_bin(da, "dem"), datos_bin(da, "acv"), RHS, "A4a lavado oct-2019–feb-2020")$ef
# b) Sin todo el período pandémico mar-2020 a dic-2022 (y sin término de pandemia)
db <- filter(d_principal, pand == 0)
stopifnot(length(unique(db$mes)) == 144 - 34)
a4$b <- bloque(datos_bin(db, "dem"), datos_bin(db, "acv"), RHS_SIN_PAND, "A4b sin mar-2020–dic-2022")$ef
# c) Intervención movida a ene-2020
dc <- reintervenir(d_principal, as.Date("2020-01-01"))
a4$c <- bloque(datos_bin(dc, "dem"), datos_bin(dc, "acv"), RHS, "A4c intervención ene-2020")$ef
a4 <- bind_rows(a4); print(mostrar(a4), right = FALSE)
write_csv(a4, file.path(SAL, "A4_confusores.csv"))

# =============================================================================
# A5. SEGUNDO CONTROL (microdatos limpios: causa básica a 4 caracteres)
# =============================================================================
cat("\n\n########## A5. SEGUNDOS CONTROLES ##########\n")
mic <- readRDS("03_datos/defunciones_limpias.rds")
stopifnot(all(c("anio", "mes", "sexo", "grupo_edad", "causa4", "edad_40mas", "grupo_causa") %in% names(mic)))
# Misma regla que la base mensual del script 03: ≥40 años, sexo conocido y mes
# según la FECHA DE DEFUNCIÓN (no el año del archivo), dentro de 2013–2025.
mic <- mic %>% filter(edad_40mas %in% TRUE, !is.na(sexo), !is.na(fecha_def)) %>%
  mutate(mes = as.Date(format(fecha_def, "%Y-%m-01")), anio = as.integer(format(fecha_def, "%Y")),
         c3 = substr(causa4, 1, 3), sexo = as.character(sexo), grupo_edad = as.character(grupo_edad)) %>%
  filter(mes >= as.Date("2013-01-01"), mes <= as.Date("2025-12-01"))
stopifnot(!anyNA(mic$grupo_edad), nrow(mic) == sum(def$defunciones))
cel5 <- mic %>% group_by(mes, sexo, grupo_edad) %>%
  summarise(total_def = n(),
            mal_def   = sum(substr(causa4, 1, 1) %in% "R"),   # %in%: NA cuenta como no-R
            dm_esp    = sum(c3 %in% c("E10", "E11", "E12", "E13")),
            dm_noesp  = sum(c3 %in% "E14"),
            dem_chk   = sum(grupo_causa %in% c("dem_alzheimer", "dem_vascular", "dem_frontotemporal",
                                               "dem_lewy_otras_degenerativas", "dem_no_especificada")),
            .groups = "drop")
d5 <- d_principal %>% mutate(sexo = as.character(sexo), grupo_edad = as.character(grupo_edad)) %>%
  left_join(cel5, by = c("mes", "sexo", "grupo_edad")) %>%
  mutate(across(c(total_def, mal_def, dm_esp, dm_noesp, dem_chk), ~ coalesce(.x, 0L)),   # celdas sin muertes
         sexo = factor(sexo), grupo_edad = factor(grupo_edad, levels = edades),
         cod2018 = as.integer(mes >= as.Date("2018-01-01")))
stopifnot(all(d5$dem_chk == d5$dem_total))   # los microdatos cuadran con la base del modelo
cat("Control: muertes por demencia de los microdatos = base del modelo en todas las celdas: OK\n")

conteos_a5 <- mic %>% group_by(anio) %>%
  summarise(total_def_40mas = n(), R00_R99 = sum(substr(causa4, 1, 1) %in% "R"), sin_causa = sum(is.na(causa4)),
            E10_E13 = sum(c3 %in% c("E10", "E11", "E12", "E13")), E14 = sum(c3 %in% "E14")) %>%
  mutate(pct_mal_definidas = 100 * R00_R99 / total_def_40mas,
         pct_diabetes_especificada = 100 * E10_E13 / (E10_E13 + E14))
# Control: R00–R99 = mal definidas (sin R54) + R54 de la serie de la etapa 2
chk_r <- ser %>% mutate(anio = as.integer(substr(mes, 1, 4))) %>% group_by(anio) %>%
  summarise(r_ser = sum(mal_def_R + R54), tot_ser = sum(total40))
chk_r <- inner_join(conteos_a5, chk_r, by = "anio")
stopifnot(all(chk_r$R00_R99 == chk_r$r_ser), all(chk_r$total_def_40mas == chk_r$tot_ser))
cat("Control: R00–R99 y total de muertes ≥40 cuadran con la serie de la etapa 2: OK\n")
print(as.data.frame(conteos_a5 %>% mutate(across(starts_with("pct"), ~ round(.x, 2)))))
write_csv(conteos_a5, file.path(SAL, "A5_conteos_anuales.csv"))

d_dm  <- d5 %>% mutate(y_bin = dm_esp, n_bin = dm_esp + dm_noesp) %>% filter(n_bin > 0)
d_bd  <- d5 %>% mutate(y_bin = total_def - mal_def, n_bin = total_def) %>% filter(n_bin > 0)
d_dem <- datos_bin(d5, "dem")
a5 <- bind_rows(
  bloque(d_dem, d_dm, RHS, "A5 diabetes", "diabetes especificada")$ef,
  bloque(d_dem, d_dm, RHS, "A5 diabetes + escalón ene-2018", "diabetes especificada",
         extra_ctl = "cod2018")$ef,
  bloque(d_dem, d_bd, RHS, "A5 causas bien definidas", "causas bien definidas")$ef) %>%
  filter(!grepl("^Especificidad demencia", resultado))
print(mostrar(a5), right = FALSE)
write_csv(a5, file.path(SAL, "A5_segundos_controles.csv"))
rm(mic); invisible(gc())

# =============================================================================
# A6. CONTRAFACTUAL CONSERVADOR: TENDENCIA PREVIA PLANA
# =============================================================================
cat("\n\n########## A6. CONTRAFACTUAL CON TENDENCIA PREVIA PLANA ##########\n")
TT_SEP19 <- meses_entre(INICIO, as.Date("2019-09-01")) / 12
m_dem <- principal$m_dem
df0_plano <- mutate(m_dem$df, ges = 0L, tpost = 0, tt = ifelse(mes >= F_GES, TT_SEP19, tt))
df0_lineal <- mutate(m_dem$df, ges = 0L, tpost = 0)
set.seed(20191001); a6_lin <- predecir_cf(m_dem, df0_lineal) %>% mutate(contrafactual_tipo = "Principal: tendencia previa extrapolada")
set.seed(20191001); a6_pla <- predecir_cf(m_dem, df0_plano)  %>% mutate(contrafactual_tipo = "A6: tendencia previa plana (nivel de sep-2019)")
a6 <- bind_rows(a6_lin, a6_pla)
stopifnot(abs(filter(a6_lin, anio == 2025)$diferencia - 0.0794045) < 1e-6)
print(as.data.frame(a6 %>% filter(anio >= 2019) %>% mutate(across(where(is.numeric) & !anio, ~ round(.x, 4)))))
write_csv(a6, file.path(SAL, "A6_contrafactual_plano.csv"))

# =============================================================================
# V. VERIFICACIONES
# =============================================================================
cat("\n\n########## V1. DISPERSIÓN Y QUASI-BINOMIAL ##########\n")
fit_b <- principal$m_dem$fit
phi_pearson <- sum(residuals(fit_b, type = "pearson")^2) / fit_b$df.residual
fit_q <- glm(formula(fit_b), family = quasibinomial, data = principal$m_dem$df)
stopifnot(all(abs(coef(fit_q) - coef(fit_b)) < 1e-8))
cat("Chi-cuadrado de Pearson / gl =", fmt(phi_pearson, 4), " (gl =", fit_b$df.residual,
    "; celdas =", nrow(principal$m_dem$df), "; celdas con n<5 =", sum(principal$m_dem$df$n_bin < 5), ")\n")
cat("Dispersión estimada por quasi-binomial =", fmt(summary(fit_q)$dispersion, 4), "\n")
v1 <- bind_rows(
  razon(fit_q, vcov(fit_q), "tpost") %>% mutate(termino = "Cambio de pendiente", ee = "quasi-binomial (modelo)"),
  razon(fit_q, vcov(fit_q), "ges")   %>% mutate(termino = "Cambio de nivel", ee = "quasi-binomial (modelo)"),
  razon(fit_b, vcov(fit_b), "tpost") %>% mutate(termino = "Cambio de pendiente", ee = "binomial sin corrección"),
  razon(fit_b, principal$m_dem$V, "tpost") %>% mutate(termino = "Cambio de pendiente", ee = "Driscoll–Kraay L=4 (principal)")) %>%
  mutate(phi = phi_pearson, resultado = "Especificidad demencia")
print(as.data.frame(v1 %>% mutate(txt = ictx(est, li, ls, 3)) %>% dplyr::select(termino, ee, txt, p)))

cat("\n\n########## V2. DRISCOLL–KRAAY CON REZAGO 12 ##########\n")
con_l12 <- function(m) { m$V <- vcov_dk(m$fit, m$df$t_mes, L = 12); m }
v2 <- bind_rows(
  efectos(con_l12(principal$m_dem)) %>% mutate(resultado = "Especificidad demencia", medida = "OR"),
  efectos(con_l12(principal$m_ctl)) %>% mutate(resultado = "Control: ACV", medida = "OR"),
  efectos(con_l12(principal$m_conj), pref = "grupodemencia:") %>%
    mutate(resultado = "Contraste demencia / ACV", medida = "Razón de OR")) %>%
  mutate(analisis = "V2 Driscoll–Kraay L = 12")
print(mostrar(v2), right = FALSE)

cat("\n\n########## V3. ACV CON ESCALÓN EN ENE-2018 ##########\n")
d18 <- mutate(d_principal, cod2018 = as.integer(mes >= as.Date("2018-01-01")))
b18 <- bloque(datos_bin(d18, "dem"), datos_bin(d18, "acv"), RHS, "V3 ACV + escalón ene-2018",
              extra_ctl = "cod2018")
v3 <- bind_rows(b18$ef %>% filter(resultado != "Especificidad demencia"),
                razon(b18$m_ctl$fit, b18$m_ctl$V, "cod2018") %>%
                  mutate(termino = "Escalón ene-2018", resultado = "Control: ACV", medida = "OR",
                         analisis = "V3 ACV + escalón ene-2018"))
set.seed(20191001)
v3_abs <- predecir(b18$m_ctl, "binom", por = "anio") %>% filter(anio == 2025)
print(mostrar(v3), right = FALSE)
cat("ACV 2025, diferencia con el contrafactual (con escalón 2018):",
    ppt(v3_abs$diferencia, v3_abs$dif_li, v3_abs$dif_ls), "\n")

verif <- bind_rows(v1 %>% mutate(analisis = "V1 quasi-binomial"), v2, v3)
write_csv(verif, file.path(SAL, "V1_V3_verificaciones.csv"))
write_csv(v3_abs, file.path(SAL, "V3_acv_2018_contrafactual_2025.csv"))

cat("\n\n########## V4. SENILIDAD (R54), 2013–2025 ##########\n")
pob_m <- pob %>% transmute(mes = as.Date(mes), anio = as.integer(format(mes, "%Y")), sexo, grupo_edad, personas_anio)
r54 <- def %>% filter(grupo_causa == "sens_senilidad_R54") %>%
  group_by(anio, grupo_edad) %>% summarise(d = sum(defunciones), .groups = "drop") %>%
  inner_join(pob_m %>% group_by(anio, grupo_edad) %>% summarise(n = sum(personas_anio), .groups = "drop"),
             by = c("anio", "grupo_edad")) %>%
  left_join(estandar, by = "grupo_edad") %>%
  group_by(anio) %>% group_modify(~ { stopifnot(nrow(.x) == 10); tasa_directa(.x$d, .x$n, .x$w) }) %>% ungroup()
ref07 <- read_csv("04_resultados/tasas_indices/tasas_anuales.csv", show_col_types = FALSE) %>%
  filter(indicador == "Senilidad (R54), sensibilidad", sexo == "ambos")
stopifnot(all(abs(r54$tasa_aj - ref07$tasa_aj[match(r54$anio, ref07$anio)]) < 0.001))
print(as.data.frame(r54 %>% mutate(across(c(tasa_cruda, tasa_aj, li, ls), ~ round(.x, 2)))))
write_csv(r54, file.path(SAL, "V4_R54_anual.csv"))

cat("\n\n########## V5. TASAS BRUTAS 2017–2022 (comparación con Barría-Sandoval) ##########\n")
mic <- readRDS("03_datos/defunciones_limpias.rds") %>%
  filter(edad_40mas %in% TRUE, !is.na(sexo), !is.na(fecha_def)) %>%
  mutate(anio = as.integer(format(fecha_def, "%Y"))) %>%       # año de la defunción
  filter(anio >= 2017, anio <= 2022) %>%
  mutate(c3 = substr(causa4, 1, 3), g60 = grupo_edad %in% c("60-64", "65-69", "70-74", "75-79", "80-84", "85+"))
v5_def <- mic %>% group_by(anio) %>% summarise(
  d_nuestra_40 = sum(grupo_causa %in% c("dem_alzheimer", "dem_vascular", "dem_frontotemporal",
                                        "dem_lewy_otras_degenerativas", "dem_no_especificada")),
  d_F00F03G30_40 = sum(c3 %in% c("F00", "F01", "F02", "F03", "G30")),
  d_barria_60 = sum(g60 & (c3 %in% c("G30", "F03") | causa4 %in% c("G310", "G311", "G318", "G319"))))
# Conteos 2017–2022 comparables con los totales que informa Barría-Sandoval et al.
# (G30–G31: 12.930; F03: 10.859; U07: 47.624). Se cuentan en TODAS las edades
# (sin filtro ≥40) y en ≥60, con la misma regla de fecha de defunción.
mic_all <- readRDS("03_datos/defunciones_limpias.rds") %>% filter(!is.na(fecha_def)) %>%
  mutate(anio = as.integer(format(fecha_def, "%Y"))) %>% filter(anio >= 2017, anio <= 2022) %>%
  mutate(c3 = substr(causa4, 1, 3), g60 = !is.na(edad) & edad >= 60)
v5_barria <- bind_rows(
  mic_all %>% summarise(G30_G31_barria = sum(c3 %in% "G30" | causa4 %in% c("G310", "G311", "G318", "G319")),
                        G30_G31_todos = sum(c3 %in% c("G30", "G31")),
                        F03 = sum(c3 %in% "F03"), U07 = sum(c3 %in% "U07")) %>% mutate(edades = "todas"),
  mic_all %>% filter(g60) %>%
    summarise(G30_G31_barria = sum(c3 %in% "G30" | causa4 %in% c("G310", "G311", "G318", "G319")),
              G30_G31_todos = sum(c3 %in% c("G30", "G31")),
              F03 = sum(c3 %in% "F03"), U07 = sum(c3 %in% "U07")) %>% mutate(edades = "≥60"),
  tibble(G30_G31_barria = 12930, G30_G31_todos = NA, F03 = 10859, U07 = 47624,
         edades = "Barría-Sandoval et al. 2024 (texto del artículo)"))
v5_barria_anual <- mic_all %>% filter(g60) %>% group_by(anio) %>%
  summarise(G30_G31_barria = sum(c3 %in% "G30" | causa4 %in% c("G310", "G311", "G318", "G319")),
            F03 = sum(c3 %in% "F03"), U07 = sum(c3 %in% "U07"))
rm(mic_all); invisible(gc())
cat("Conteos 2017–2022 frente a los informados por Barría-Sandoval et al.:\n")
print(as.data.frame(v5_barria)); print(as.data.frame(v5_barria_anual))
write_csv(v5_barria, file.path(SAL, "V5_conteos_vs_barria.csv"))
write_csv(v5_barria_anual, file.path(SAL, "V5_conteos_barria_60mas_anual.csv"))
rm(mic); invisible(gc())
chk5 <-inner_join(v5_def, ref07_dem <- read_csv("04_resultados/tasas_indices/tasas_anuales.csv", show_col_types = FALSE) %>%
                     filter(indicador == "Demencia, total", sexo == "ambos") %>% dplyr::select(anio, muertes), by = "anio")
stopifnot(nrow(chk5) == 6, all(chk5$d_nuestra_40 == chk5$muertes))
pob_anual <- pob_m %>% filter(anio >= 2017, anio <= 2022) %>% group_by(anio) %>%
  summarise(ap_40 = sum(personas_anio),
            ap_60 = sum(personas_anio[grupo_edad %in% c("60-64", "65-69", "70-74", "75-79", "80-84", "85+")]))
v5 <- v5_def %>% inner_join(pob_anual, by = "anio") %>%
  mutate(tasa_nuestra_40 = 1e5 * d_nuestra_40 / ap_40,
         tasa_F00F03G30_40 = 1e5 * d_F00F03G30_40 / ap_40,
         tasa_barria_60 = 1e5 * d_barria_60 / ap_60)
per <- v5 %>% mutate(periodo = ifelse(anio <= 2019, "2017–2019", "2020–2022")) %>% group_by(periodo) %>%
  summarise(across(c(d_nuestra_40, d_F00F03G30_40, d_barria_60, ap_40, ap_60), sum)) %>%
  mutate(tasa_nuestra_40 = 1e5 * d_nuestra_40 / ap_40, tasa_F00F03G30_40 = 1e5 * d_F00F03G30_40 / ap_40,
         tasa_barria_60 = 1e5 * d_barria_60 / ap_60)
cambio <- tibble(
  definicion = c("Nuestra (G30, F01, G31.0, G31.8, F03, G31.1, G31.9), ≥40",
                 "F00–F03 + G30, ≥40", "Barría-Sandoval (G30, G31.0/.1/.8/.9, F03), ≥60"),
  tasa_2017_2019 = c(per$tasa_nuestra_40[1], per$tasa_F00F03G30_40[1], per$tasa_barria_60[1]),
  tasa_2020_2022 = c(per$tasa_nuestra_40[2], per$tasa_F00F03G30_40[2], per$tasa_barria_60[2])) %>%
  mutate(cambio_pct = 100 * (tasa_2020_2022 / tasa_2017_2019 - 1))
stopifnot(per$periodo[1] == "2017–2019")
print(as.data.frame(v5 %>% dplyr::select(anio, starts_with("d_"), starts_with("tasa")) %>%
                      mutate(across(starts_with("tasa"), ~ round(.x, 2)))))
print(as.data.frame(cambio %>% mutate(across(where(is.numeric), ~ round(.x, 2)))))
write_csv(v5, file.path(SAL, "V5_tasas_brutas_2017_2022.csv"))
write_csv(cambio, file.path(SAL, "V5_cambio_pandemia.csv"))

# =============================================================================
# TABLA S6 AMPLIADA (borrador; la columna "¿cambia la conclusión?" se completa
# después de leer los resultados, no la decide el código)
# =============================================================================
sel <- function(e, an, res, ter = "Cambio de pendiente (por año)")
  filter(e, analisis == an, resultado == res, termino == ter)
fila <- function(analisis, resultado, r) tibble(analisis, resultado,
  estimacion = ictx(r$est, r$li, r$ls), p = ifelse(r$p < 0.001, "<0,001", fmt(r$p, 3)))
s6 <- bind_rows(
  fila("Principal", "Pendiente demencia, OR", sel(principal$ef, "Principal (2014–2025)", "Especificidad demencia")),
  fila("Principal", "Contraste demencia/ACV, razón de OR", sel(principal$ef, "Principal (2014–2025)", "Contraste demencia / ACV")),
  bind_rows(lapply(unique(a1$analisis), function(an) bind_rows(
    fila(an, "Pendiente demencia, OR", sel(a1, an, "Especificidad demencia")),
    fila(an, "Pendiente ACV, OR", sel(a1, an, "Control: ACV")),
    fila(an, "Contraste demencia/ACV, razón de OR", sel(a1, an, "Contraste demencia / ACV"))))),
  fila("A3", "No-Alzheimer especificada: pendiente, OR",
       filter(a3_res, resultado == "No-Alzheimer especificada (F01+G31.0+G31.8)", termino == "Cambio de pendiente (por año)")),
  fila("A3", "No-Alzheimer especificada: contraste con ACV, razón de OR",
       filter(a3_res, resultado == "No-Alzheimer especificada (F01+G31.0+G31.8) / ACV", termino == "Cambio de pendiente (por año)")),
  bind_rows(lapply(unique(a4$analisis), function(an) bind_rows(
    fila(an, "Pendiente demencia, OR", sel(a4, an, "Especificidad demencia")),
    fila(an, "Contraste demencia/ACV, razón de OR", sel(a4, an, "Contraste demencia / ACV"))))),
  bind_rows(lapply(unique(a5$analisis), function(an) {
    ctl <- unique(a5$resultado[a5$analisis == an & grepl("^Control", a5$resultado)])
    con <- unique(a5$resultado[a5$analisis == an & grepl("^Contraste", a5$resultado)])
    bind_rows(fila(an, paste0("Pendiente ", sub("Control: ", "", ctl), ", OR"), sel(a5, an, ctl)),
              fila(an, "Contraste demencia/control, razón de OR", sel(a5, an, con)))})),
  fila("V1 quasi-binomial", paste0("Pendiente demencia, OR (φ = ", fmt(phi_pearson, 3), ")"),
       filter(v1, ee == "quasi-binomial (modelo)", termino == "Cambio de pendiente")),
  fila("V2 Driscoll–Kraay L = 12", "Pendiente demencia, OR", sel(v2, "V2 Driscoll–Kraay L = 12", "Especificidad demencia")),
  fila("V2 Driscoll–Kraay L = 12", "Contraste demencia/ACV, razón de OR", sel(v2, "V2 Driscoll–Kraay L = 12", "Contraste demencia / ACV")),
  fila("V3 ACV + escalón ene-2018", "Pendiente ACV, OR", sel(v3, "V3 ACV + escalón ene-2018", "Control: ACV")),
  fila("V3 ACV + escalón ene-2018", "Contraste demencia/ACV, razón de OR", sel(v3, "V3 ACV + escalón ene-2018", "Contraste demencia / ACV")))
abs_rows <- bind_rows(
  tibble(analisis = "Principal", resultado = "Diferencia con contrafactual 2025",
         estimacion = with(filter(a6_lin, anio == 2025), ppt(diferencia, dif_li, dif_ls)), p = ""),
  tibble(analisis = "A6 tendencia previa plana", resultado = "Diferencia con contrafactual 2025",
         estimacion = with(filter(a6_pla, anio == 2025), ppt(diferencia, dif_li, dif_ls)), p = ""),
  tibble(analisis = "A3", resultado = "No-Alzheimer especificada: diferencia con contrafactual 2025",
         estimacion = with(filter(a3_abs, resultado == "No-Alzheimer especificada (F01+G31.0+G31.8)"),
                           ppt(diferencia, dif_li, dif_ls)), p = ""),
  tibble(analisis = "V3 ACV + escalón ene-2018", resultado = "ACV: diferencia con contrafactual 2025",
         estimacion = ppt(v3_abs$diferencia, v3_abs$dif_li, v3_abs$dif_ls), p = ""))
s6 <- bind_rows(s6, abs_rows)
cat("\n\n########## TABLA S6 AMPLIADA (borrador) ##########\n")
print(as.data.frame(s6), right = FALSE)
write_csv(s6, file.path(SAL, "Tabla_S6_ampliada_borrador.csv"))

cat("\n\nsessionInfo():\n"); print(sessionInfo())
cat("\nFin del script 11.\n")
