# =============================================================================
# 02_codigo/08_series_interrumpidas.R
# Etapa 4: serie de tiempo interrumpida (STI) del GES N°85 (oct-2019) sobre
#   (1) el índice de especificidad diagnóstica de demencia (logística, OR),
#   (2) la mortalidad por demencia (binomial negativa con offset, IRR), y
#   (3) el contraste con el control: especificidad del ACV (I60–I63 / I60–I64),
#       en un modelo conjunto con interacción grupo × GES.
#
# Entradas: 03_datos/defunciones_mensuales_40mas.csv   (etapa 1)
#           03_datos/poblacion_mensual_40mas.csv       (etapa 1)
#           03_datos/series_mensuales_def_2013_2025.csv (control de totales)
# Salidas : 04_resultados/modelos_ITS/*.csv, Tabla_2_borrador.docx, log_08.txt
#
# Diseño del modelo (decidido en las etapas 2 y 3):
#   - Ventana principal: ene-2014 a dic-2025 (144 meses; 69 antes del GES).
#     2013 queda fuera por el cambio de codificación de ene-2014 (verificación
#     con 2013 + escalón en ene-2014 en el suplemento).
#   - Términos: tiempo (años), GES (escalón desde oct-2019), tiempo desde el
#     GES (años; cambio de pendiente), pandemia (mar-2020 a dic-2022),
#     estacionalidad (2 pares de Fourier), sexo × grupo de edad (ajuste).
#   - Unidad de análisis: celda mes × sexo × grupo de edad (10 grupos ≥40).
#   - Errores estándar de Driscoll–Kraay: suman los escores de todas las celdas
#     de un mismo mes y aplican Newey–West entre meses. Corrigen a la vez la
#     sobredispersión, la correlación entre celdas del mismo mes y la
#     autocorrelación serial. Rezago L = floor(4·(T/100)^(2/9)) = 4.
#   - Contrafactual "sin GES": el mismo modelo con GES = 0 y tiempo desde el
#     GES = 0, manteniendo la pandemia y la estacionalidad observadas.
#   - Efectos absolutos: estandarización marginal sobre las celdas observadas;
#     IC 95 % por simulación (2.000 extracciones de N(β, V_DK)).
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(readr)
})
# MASS se usa con prefijo (MASS::glm.nb) para no tapar dplyr::select
stopifnot(requireNamespace("MASS", quietly = TRUE))

set.seed(20191001)
dir.create("04_resultados/modelos_ITS", showWarnings = FALSE, recursive = TRUE)
log_con <- file("04_resultados/modelos_ITS/log_08.txt", open = "wt", encoding = "UTF-8")
sink(log_con, split = TRUE)
on.exit({ sink(); close(log_con) }, add = TRUE)

INICIO   <- as.Date("2014-01-01")
F_GES    <- as.Date("2019-10-01")
PAND_INI <- as.Date("2020-03-01")
PAND_FIN <- as.Date("2022-12-01")
L_DK     <- 4      # rezago de Newey–West (regla NW1987 para T = 144)
N_SIM    <- 2000

# --- 1. Leer y verificar ------------------------------------------------------
def <- read_csv("03_datos/defunciones_mensuales_40mas.csv",
                show_col_types = FALSE)
pob <- read_csv("03_datos/poblacion_mensual_40mas.csv",
                show_col_types = FALSE)
ser <- read_csv("03_datos/series_mensuales_def_2013_2025.csv",
                show_col_types = FALSE)

stopifnot(all(c("mes_fecha", "grupo_causa", "sexo", "grupo_edad",
                "defunciones") %in% names(def)),
          all(c("mes", "sexo", "grupo_edad", "personas_anio") %in% names(pob)))

grupos_necesarios <- c("dem_alzheimer", "dem_vascular", "dem_frontotemporal",
                       "dem_lewy_otras_degenerativas", "dem_no_especificada",
                       "acv_especificado", "acv_no_especificado",
                       "sens_senilidad_R54")
stopifnot(all(grupos_necesarios %in% def$grupo_causa))

edades <- c("40-44", "45-49", "50-54", "55-59", "60-64", "65-69",
            "70-74", "75-79", "80-84", "85+")

# Celdas mes × sexo × edad en formato ancho
celdas <- def %>%
  filter(grupo_causa %in% grupos_necesarios) %>%
  mutate(mes = as.Date(mes_fecha)) %>%
  group_by(mes, sexo, grupo_edad, grupo_causa) %>%
  summarise(d = sum(defunciones), .groups = "drop") %>%
  pivot_wider(names_from = grupo_causa, values_from = d, values_fill = 0) %>%
  transmute(mes, sexo, grupo_edad,
            dem_esp   = dem_alzheimer + dem_vascular + dem_frontotemporal +
                        dem_lewy_otras_degenerativas,
            dem_noesp = dem_no_especificada,
            dem_total = dem_esp + dem_noesp,
            alz       = dem_alzheimer,
            acv_esp   = acv_especificado,
            acv_noesp = acv_no_especificado,
            r54       = sens_senilidad_R54) %>%
  left_join(pob %>% transmute(mes = as.Date(mes), sexo, grupo_edad,
                              personas_anio),
            by = c("mes", "sexo", "grupo_edad"))

stopifnot(nrow(celdas) == 156 * 2 * 10, !anyNA(celdas$personas_anio),
          setequal(unique(celdas$grupo_edad), edades))

# Control: los totales mensuales deben cuadrar con la serie de la etapa 2
chk <- celdas %>% group_by(mes) %>%
  summarise(across(c(dem_total, dem_esp, acv_esp, acv_noesp, r54), sum)) %>%
  inner_join(ser %>% transmute(mes = as.Date(mes), dem_total_r = dem_total,
                               dem_esp_r = dem_especif, acv_esp_r = acv_esp,
                               acv_noesp_r = acv_noesp, r54_r = R54),
             by = "mes")
stopifnot(nrow(chk) == 156,
          all(chk$dem_total == chk$dem_total_r), all(chk$dem_esp == chk$dem_esp_r),
          all(chk$acv_esp == chk$acv_esp_r), all(chk$acv_noesp == chk$acv_noesp_r),
          all(chk$r54 == chk$r54_r))
cat("Control de totales mensuales frente a la etapa 2: OK (156 meses)\n\n")

# --- 2. Variables del modelo --------------------------------------------------
meses_entre <- function(a, b) {   # meses enteros de a hasta b
  (as.integer(format(b, "%Y")) - as.integer(format(a, "%Y"))) * 12 +
    (as.integer(format(b, "%m")) - as.integer(format(a, "%m")))
}
agregar_terminos <- function(df, inicio = INICIO) {
  df %>% mutate(
    t_mes  = meses_entre(inicio, mes),
    tt     = t_mes / 12,                                    # años
    ges    = as.integer(mes >= F_GES),                      # cambio de nivel
    tpost  = ges * meses_entre(F_GES, mes) / 12,            # años desde GES
    pand   = as.integer(mes >= PAND_INI & mes <= PAND_FIN),
    m      = as.integer(format(mes, "%m")),
    s1 = sin(2 * pi * m / 12), c1 = cos(2 * pi * m / 12),
    s2 = sin(4 * pi * m / 12), c2 = cos(4 * pi * m / 12),
    sexo = factor(sexo), grupo_edad = factor(grupo_edad, levels = edades),
    anio = as.integer(format(mes, "%Y")))
}
celdas <- agregar_terminos(celdas)

RHS <- "tt + ges + tpost + pand + s1 + c1 + s2 + c2 + sexo * grupo_edad"

# --- 3. Errores estándar de Driscoll–Kraay ------------------------------------
# V = A⁻¹ S A⁻¹, con A⁻¹ = (X'WX)⁻¹ (cov.unscaled) y S = Newey–West sobre la
# serie de escores sumados por mes. Ajuste de muestra pequeña T/(T−1).
vcov_dk <- function(fit, tiempo, L = L_DK) {
  U  <- sandwich::estfun(fit)
  Ut <- rowsum(U, group = tiempo, reorder = TRUE)
  Tn <- nrow(Ut)
  S  <- crossprod(Ut)
  if (L > 0) for (l in seq_len(L)) {
    w  <- 1 - l / (L + 1)
    G  <- crossprod(Ut[(l + 1):Tn, , drop = FALSE], Ut[1:(Tn - l), , drop = FALSE])
    S  <- S + w * (G + t(G))
  }
  Ainv <- summary(fit)$cov.unscaled
  V <- Ainv %*% S %*% Ainv * Tn / (Tn - 1)
  dimnames(V) <- dimnames(Ainv)
  V
}

# Coeficiente o combinación lineal → razón (OR/IRR) con IC 95 %
razon <- function(fit, V, coefs, pesos = rep(1, length(coefs))) {
  b  <- coef(fit)
  a  <- setNames(rep(0, length(b)), names(b)); a[coefs] <- pesos
  est <- sum(a * b); se <- sqrt(drop(t(a) %*% V %*% a))
  b_lc <- est   # combinación lineal en escala log (no reutilizar el nombre)
  tibble(est = exp(b_lc), li = exp(b_lc - 1.96 * se), ls = exp(b_lc + 1.96 * se),
         p = 2 * pnorm(-abs(b_lc / se)))
}

# --- 4. Diagnóstico: sobredispersión y autocorrelación ------------------------
# Residuos de Pearson del total mensual (todas las celdas del mes sumadas).
diag_resid <- function(fit, df, tipo = c("binom", "conteo")) {
  tipo <- match.arg(tipo)
  mu <- fitted(fit)
  if (tipo == "binom") {
    n <- df$n_bin; o <- df$y_bin; e <- n * mu; v <- n * mu * (1 - mu)
  } else {
    th <- fit$theta; o <- df$y_cnt; e <- mu; v <- mu + mu^2 / th
  }
  agg <- tibble(mes = df$mes, o, e, v) %>% group_by(mes) %>%
    summarise(r = (sum(o) - sum(e)) / sqrt(sum(v)), .groups = "drop") %>%
    arrange(mes)
  ac <- acf(agg$r, lag.max = 12, plot = FALSE)$acf[-1]
  lb <- Box.test(agg$r, lag = 12, type = "Ljung-Box")
  disp <- sum(residuals(fit, type = "pearson")^2) / fit$df.residual
  tibble(dispersion_celdas = disp, var_resid_mensual = var(agg$r),
         acf1 = ac[1], acf2 = ac[2], acf3 = ac[3], acf12 = ac[12],
         ljung_box_12 = unname(lb$statistic), p_lb = lb$p.value)
}

# --- 5. Ajuste de los modelos -------------------------------------------------
datos_bin <- function(df, grupo = c("dem", "acv", "dem_r54")) {
  grupo <- match.arg(grupo)
  out <- switch(grupo,
    dem     = mutate(df, y_bin = dem_esp, n_bin = dem_esp + dem_noesp),
    acv     = mutate(df, y_bin = acv_esp, n_bin = acv_esp + acv_noesp),
    dem_r54 = mutate(df, y_bin = dem_esp, n_bin = dem_esp + dem_noesp + r54))
  filter(out, n_bin > 0)
}

ajustar_logit <- function(df, rhs = RHS) {
  f <- as.formula(paste("cbind(y_bin, n_bin - y_bin) ~", rhs))
  fit <- glm(f, family = binomial, data = df)
  list(fit = fit, V = vcov_dk(fit, df$t_mes), df = df)
}
ajustar_nb <- function(df, y = "dem_total", rhs = RHS) {
  df <- mutate(df, y_cnt = .data[[y]])
  f <- as.formula(paste("y_cnt ~", rhs, "+ offset(log(personas_anio))"))
  fit <- MASS::glm.nb(f, data = df, control = glm.control(maxit = 100))
  pois <- glm(f, family = poisson, data = df)
  list(fit = fit, V = vcov_dk(fit, df$t_mes), df = df,
       disp_poisson = sum(residuals(pois, type = "pearson")^2) / pois$df.residual)
}

# Efectos de la STI: tendencia previa, nivel, pendiente, tendencia posterior
efectos_sti <- function(m, pref = "") {
  bind_rows(
    razon(m$fit, m$V, paste0(pref, "tt"))              %>% mutate(termino = "Tendencia previa (por año)"),
    razon(m$fit, m$V, paste0(pref, "ges"))             %>% mutate(termino = "Cambio de nivel (oct-2019)"),
    razon(m$fit, m$V, paste0(pref, "tpost"))           %>% mutate(termino = "Cambio de pendiente (por año)"),
    razon(m$fit, m$V, paste0(pref, c("tt", "tpost")))  %>% mutate(termino = "Tendencia posterior (por año)"),
    razon(m$fit, m$V, paste0(pref, "pand"))            %>% mutate(termino = "Pandemia (mar-2020 a dic-2022)")
  ) %>% relocate(termino)
}

# Predicción marginal (observada vs. contrafactual) con simulación
# tipo "binom": proporción estandarizada = Σ n·p / Σ n   (por mes o período)
# tipo "conteo": muertes esperadas = Σ μ                 (por mes o período)
predecir <- function(m, tipo = c("binom", "conteo"), por = "mes") {
  tipo <- match.arg(tipo)
  fit <- m$fit; df <- m$df
  tt_obj <- delete.response(terms(fit))
  X1 <- model.matrix(tt_obj, df, xlev = fit$xlevels)
  df0 <- mutate(df, ges = 0L, tpost = 0)
  X0 <- model.matrix(tt_obj, df0, xlev = fit$xlevels)
  off <- if (tipo == "conteo") log(df$personas_anio) else 0
  B <- MASS::mvrnorm(N_SIM, coef(fit), m$V)
  inv <- if (tipo == "binom") plogis else exp
  eta1 <- X1 %*% t(B) + off; eta0 <- X0 %*% t(B) + off
  w <- if (tipo == "binom") df$n_bin else rep(1, nrow(df))
  g <- df[[por]]
  agrega <- function(eta) rowsum(w * inv(eta), g, reorder = TRUE)
  P1 <- agrega(eta1); P0 <- agrega(eta0)
  pt1 <- rowsum(w * inv(X1 %*% coef(fit) + off), g, reorder = TRUE)[, 1]
  pt0 <- rowsum(w * inv(X0 %*% coef(fit) + off), g, reorder = TRUE)[, 1]
  den <- if (tipo == "binom") rowsum(w, g, reorder = TRUE)[, 1] else 1
  obs <- rowsum(if (tipo == "binom") df$y_bin else df$y_cnt, g, reorder = TRUE)[, 1]
  q <- function(M) apply(M, 1, quantile, c(.025, .975))
  tibble(!!por := sort(unique(g)),
         observado = obs / den,
         ajustado = pt1 / den,
         contrafactual = pt0 / den,
         contraf_li = q(P0 / den)[1, ], contraf_ls = q(P0 / den)[2, ],
         diferencia = (pt1 - pt0) / den,
         dif_li = q((P1 - P0) / den)[1, ], dif_ls = q((P1 - P0) / den)[2, ],
         razon = pt1 / pt0,
         razon_li = q(P1 / P0)[1, ], razon_ls = q(P1 / P0)[2, ])
}

# Corre el bloque completo (demencia, ACV, contraste, mortalidad) en una ventana
correr_bloque <- function(df, etiqueta, ultimo_anio) {
  cat("\n==========", etiqueta, "==========\n")
  cat("Meses:", length(unique(df$mes)), " (antes del GES:",
      length(unique(df$mes[df$ges == 0])), ")\n")
  m_dem <- ajustar_logit(datos_bin(df, "dem"))
  m_acv <- ajustar_logit(datos_bin(df, "acv"))
  # Modelo conjunto: todos los términos interactúan con el grupo; ACV = referencia
  dj <- bind_rows(datos_bin(df, "dem") %>% mutate(grupo = "demencia"),
                  datos_bin(df, "acv") %>% mutate(grupo = "acv")) %>%
    mutate(grupo = factor(grupo, levels = c("acv", "demencia")))
  m_conj <- ajustar_logit(dj, rhs = paste0("grupo * (", RHS, ")"))
  m_mort <- ajustar_nb(df, "dem_total")

  # Comprobación: el modelo conjunto reproduce los coeficientes separados
  stopifnot(abs(coef(m_conj$fit)["ges"] - coef(m_acv$fit)["ges"]) < 1e-6,
            abs(coef(m_conj$fit)["ges"] + coef(m_conj$fit)["grupodemencia:ges"] -
                coef(m_dem$fit)["ges"]) < 1e-6)

  ef <- bind_rows(
    efectos_sti(m_dem)  %>% mutate(resultado = "Especificidad demencia", medida = "OR"),
    efectos_sti(m_acv)  %>% mutate(resultado = "Especificidad ACV (control)", medida = "OR"),
    efectos_sti(m_conj, pref = "grupodemencia:") %>%
      mutate(resultado = "Contraste demencia / ACV", medida = "Razón de OR"),
    efectos_sti(m_mort) %>% mutate(resultado = "Mortalidad por demencia", medida = "IRR")
  ) %>% mutate(ventana = etiqueta)

  dg <- bind_rows(
    diag_resid(m_dem$fit, m_dem$df, "binom")   %>% mutate(modelo = "Especificidad demencia"),
    diag_resid(m_acv$fit, m_acv$df, "binom")   %>% mutate(modelo = "Especificidad ACV"),
    diag_resid(m_mort$fit, m_mort$df, "conteo") %>%
      mutate(modelo = "Mortalidad demencia (BN)",
             dispersion_poisson = m_mort$disp_poisson, theta = m_mort$fit$theta)
  ) %>% mutate(ventana = etiqueta)

  # Efecto absoluto en el último año de la ventana
  abs_dem  <- predecir(m_dem,  "binom",  por = "anio") %>% filter(anio == ultimo_anio)
  abs_acv  <- predecir(m_acv,  "binom",  por = "anio") %>% filter(anio == ultimo_anio)
  abs_mort <- predecir(m_mort, "conteo", por = "anio") %>% filter(anio == ultimo_anio)
  absol <- bind_rows(abs_dem %>% mutate(resultado = "Especificidad demencia"),
                     abs_acv %>% mutate(resultado = "Especificidad ACV (control)"),
                     abs_mort %>% mutate(resultado = "Mortalidad por demencia")) %>%
    mutate(ventana = etiqueta)

  list(ef = ef, dg = dg, absol = absol, m_dem = m_dem, m_acv = m_acv,
       m_mort = m_mort, m_conj = m_conj)
}

# --- 6. Modelo principal y sensibilidad ---------------------------------------
d_principal <- filter(celdas, mes >= INICIO)
principal <- correr_bloque(d_principal, "Principal (2014–2025)", 2025)

sens_prelim <- correr_bloque(filter(d_principal, anio <= 2023),
                             "Sensibilidad: sin 2024–2025", 2023)
sens_pand   <- correr_bloque(filter(d_principal, !(anio %in% 2020:2021)),
                             "Sensibilidad: sin 2020–2021", 2025)

# --- 7. Verificaciones para el suplemento -------------------------------------
verif <- list()
# (a) Inicio en 2013 con escalón en ene-2014 (opción C de la etapa 2)
d13 <- agregar_terminos(filter(celdas, mes >= as.Date("2013-01-01")) %>%
                          mutate(sexo = as.character(sexo),
                                 grupo_edad = as.character(grupo_edad)),
                        inicio = as.Date("2013-01-01")) %>%
  mutate(cod2014 = as.integer(mes >= INICIO))
rhs13 <- paste(RHS, "+ cod2014")
v13 <- ajustar_logit(datos_bin(d13, "dem"), rhs = rhs13)
verif$c2013 <- efectos_sti(v13) %>% mutate(resultado = "Especificidad demencia",
  medida = "OR", ventana = "Verificación: desde 2013 + escalón ene-2014")
v13m <- ajustar_nb(d13, "dem_total", rhs = rhs13)
verif$c2013m <- efectos_sti(v13m) %>% mutate(resultado = "Mortalidad por demencia",
  medida = "IRR", ventana = "Verificación: desde 2013 + escalón ene-2014")
# (b) Índice con R54 en el denominador
vr54 <- ajustar_logit(datos_bin(d_principal, "dem_r54"))
verif$r54 <- efectos_sti(vr54) %>% mutate(resultado = "Especificidad demencia (R54 en denominador)",
  medida = "OR", ventana = "Verificación: definición con R54")
# (c) Mortalidad por demencia + R54
vr54m <- ajustar_nb(mutate(d_principal, dem_r54 = dem_total + r54), "dem_r54")
verif$r54m <- efectos_sti(vr54m) %>% mutate(resultado = "Mortalidad por demencia + R54",
  medida = "IRR", ventana = "Verificación: definición con R54")
# (d) Rezago de Newey–West 12 en lugar de 4
m_tmp <- principal$m_dem; m_tmp$V <- vcov_dk(m_tmp$fit, m_tmp$df$t_mes, L = 12)
verif$l12 <- efectos_sti(m_tmp) %>% mutate(resultado = "Especificidad demencia",
  medida = "OR", ventana = "Verificación: Driscoll–Kraay con L = 12")
m_tmp <- principal$m_mort; m_tmp$V <- vcov_dk(m_tmp$fit, m_tmp$df$t_mes, L = 12)
verif$l12m <- efectos_sti(m_tmp) %>% mutate(resultado = "Mortalidad por demencia",
  medida = "IRR", ventana = "Verificación: Driscoll–Kraay con L = 12")
# (e) Errores estándar ingenuos (modelo binomial sin corrección), para comparar
m_tmp <- principal$m_dem; m_tmp$V <- vcov(m_tmp$fit)
verif$naive <- efectos_sti(m_tmp) %>% mutate(resultado = "Especificidad demencia",
  medida = "OR", ventana = "Verificación: EE binomiales sin corrección")
# (f) Proporción de Alzheimer (secundario)
valz <- ajustar_logit(mutate(d_principal, y_bin = alz, n_bin = dem_total) %>%
                        filter(n_bin > 0))
verif$alz <- efectos_sti(valz) %>% mutate(resultado = "Proporción de Alzheimer",
  medida = "OR", ventana = "Secundario")
# (g) Estratificado por sexo (descriptivo)
for (s in c("mujer", "hombre")) {
  ds <- filter(d_principal, sexo == s)
  rhs_s <- "tt + ges + tpost + pand + s1 + c1 + s2 + c2 + grupo_edad"
  verif[[paste0("sexo_", s)]] <- bind_rows(
    efectos_sti(ajustar_logit(datos_bin(ds, "dem"), rhs = rhs_s)) %>%
      mutate(resultado = "Especificidad demencia", medida = "OR"),
    efectos_sti(ajustar_nb(ds, "dem_total", rhs = rhs_s)) %>%
      mutate(resultado = "Mortalidad por demencia", medida = "IRR")) %>%
    mutate(ventana = paste("Estratificado:", s))
}
stopifnot(all(c("mujer", "hombre") %in% levels(d_principal$sexo)))
# (h) Período previo más corto: inicio en 2016 y en 2017. La mortalidad empieza
#     a subir en 2017 (antes del GES, con la caída de R54); una tendencia previa
#     lineal desde 2014 queda casi plana y podría exagerar el cambio de pendiente.
for (ini in c("2016-01-01", "2017-01-01")) {
  dh <- agregar_terminos(filter(celdas, mes >= as.Date(ini)) %>%
                           mutate(sexo = as.character(sexo),
                                  grupo_edad = as.character(grupo_edad)),
                         inicio = as.Date(ini))
  verif[[paste0("ini_", ini)]] <- bind_rows(
    efectos_sti(ajustar_logit(datos_bin(dh, "dem"))) %>%
      mutate(resultado = "Especificidad demencia", medida = "OR"),
    efectos_sti(ajustar_logit(datos_bin(dh, "acv"))) %>%
      mutate(resultado = "Especificidad ACV (control)", medida = "OR"),
    efectos_sti(ajustar_nb(dh, "dem_total")) %>%
      mutate(resultado = "Mortalidad por demencia", medida = "IRR")) %>%
    mutate(ventana = paste("Verificación: inicio en", substr(ini, 1, 4)))
}

# --- 8. Guardar resultados ----------------------------------------------------
efectos <- bind_rows(principal$ef, sens_prelim$ef, sens_pand$ef)
write_csv(efectos, "04_resultados/modelos_ITS/sti_efectos_principal_y_sensibilidad.csv")
write_csv(bind_rows(verif), "04_resultados/modelos_ITS/sti_verificaciones_suplemento.csv")
write_csv(bind_rows(principal$dg, sens_prelim$dg, sens_pand$dg),
          "04_resultados/modelos_ITS/sti_diagnostico_residuos.csv")
write_csv(bind_rows(principal$absol, sens_prelim$absol, sens_pand$absol),
          "04_resultados/modelos_ITS/sti_efecto_absoluto_ultimo_anio.csv")

# Series mensuales para la Figura 2 (observado, ajustado, contrafactual)
fig2 <- bind_rows(
  predecir(principal$m_dem, "binom") %>% mutate(serie = "Especificidad demencia"),
  predecir(principal$m_acv, "binom") %>% mutate(serie = "Especificidad ACV"),
  predecir(principal$m_mort, "conteo") %>% mutate(serie = "Muertes por demencia")) %>%
  mutate(pandemia = mes >= PAND_INI & mes <= PAND_FIN)
write_csv(fig2, "04_resultados/modelos_ITS/sti_series_contrafactual_mensual.csv")

# Coeficientes completos del modelo principal (repositorio)
coefs <- function(m, nombre) {
  se <- sqrt(diag(m$V))
  tibble(modelo = nombre, termino = names(coef(m$fit)), beta = coef(m$fit),
         ee_dk = se, ee_ingenuo = sqrt(diag(vcov(m$fit))))
}
write_csv(bind_rows(coefs(principal$m_dem, "logit especificidad demencia"),
                    coefs(principal$m_acv, "logit especificidad ACV"),
                    coefs(principal$m_conj, "logit conjunto demencia × ACV"),
                    coefs(principal$m_mort, "BN mortalidad demencia")),
          "04_resultados/modelos_ITS/sti_coeficientes_modelo_principal.csv")

# --- 9. Mostrar en el log -----------------------------------------------------
fmt <- function(x, d = 2) formatC(x, digits = d, format = "f", decimal.mark = ",")
mostrar <- function(e) e %>%
  mutate(txt = paste0(fmt(est, 3), " (", fmt(li, 3), "–", fmt(ls, 3), ")",
                      ifelse(p < 0.001, " p<0,001", paste0(" p=", fmt(p, 3))))) %>%
  select(ventana, resultado, termino, txt) %>% as.data.frame()
options(width = 200)
cat("\n\n### EFECTOS (OR / IRR / razón de OR, IC 95 % Driscoll–Kraay)\n")
print(mostrar(efectos), right = FALSE)
cat("\n### VERIFICACIONES\n"); print(mostrar(bind_rows(verif)), right = FALSE)
cat("\n### DIAGNÓSTICO DE RESIDUOS\n")
print(as.data.frame(bind_rows(principal$dg, sens_prelim$dg, sens_pand$dg) %>%
                      mutate(across(where(is.numeric), ~ round(.x, 3)))))
cat("\n### EFECTO ABSOLUTO EN EL ÚLTIMO AÑO (observado según modelo vs. sin GES)\n")
print(as.data.frame(bind_rows(principal$absol, sens_prelim$absol, sens_pand$absol) %>%
                      mutate(across(where(is.numeric), ~ signif(.x, 4)))))

# --- 10. Tabla 2 (borrador) ---------------------------------------------------
ic <- function(est, li, ls, d = 2) paste0(fmt(est, d), " (", fmt(li, d), "–", fmt(ls, d), ")")
celda <- function(e, res, ter) {
  r <- filter(e, resultado == res, termino == ter); ic(r$est, r$li, r$ls)
}
ep <- principal$ef
resultados <- c("Especificidad demencia", "Especificidad ACV (control)",
                "Contraste demencia / ACV", "Mortalidad por demencia")
etiquetas <- c("Índice de especificidad de demencia, OR",
               "Especificidad del ACV (control), OR",
               "Contraste demencia frente a ACV, razón de OR",
               "Mortalidad por demencia, IRR")
ab <- principal$absol
abs_txt <- c(
  with(filter(ab, resultado == "Especificidad demencia"),
       paste0(fmt(100 * diferencia, 1), " pp (", fmt(100 * dif_li, 1), " a ", fmt(100 * dif_ls, 1), ")")),
  with(filter(ab, resultado == "Especificidad ACV (control)"),
       paste0(fmt(100 * diferencia, 1), " pp (", fmt(100 * dif_li, 1), " a ", fmt(100 * dif_ls, 1), ")")),
  "—",
  with(filter(ab, resultado == "Mortalidad por demencia"),
       paste0("+", fmt(100 * (razon - 1), 0), " % (", fmt(100 * (razon_li - 1), 0),
              " a ", fmt(100 * (razon_ls - 1), 0), ")")))
tabla2 <- tibble(
  Resultado = etiquetas,
  `Tendencia previa, por año` = sapply(resultados, celda, e = ep, ter = "Tendencia previa (por año)"),
  `Cambio de nivel, oct-2019` = sapply(resultados, celda, e = ep, ter = "Cambio de nivel (oct-2019)"),
  `Cambio de pendiente, por año` = sapply(resultados, celda, e = ep, ter = "Cambio de pendiente (por año)"),
  `Diferencia con el contrafactual, 2025` = abs_txt)
write_csv(tabla2, "04_resultados/modelos_ITS/Tabla_2_borrador.csv")
cat("\n### TABLA 2 (borrador)\n"); print(as.data.frame(tabla2), right = FALSE)

if (requireNamespace("flextable", quietly = TRUE) &&
    requireNamespace("officer", quietly = TRUE)) {
  suppressPackageStartupMessages({ library(flextable); library(officer) })
  borde <- fp_border(color = "black", width = 1)
  ft <- flextable(tabla2) %>%
    border_remove() %>%
    hline_top(part = "header", border = borde) %>%
    hline_bottom(part = "header", border = borde) %>%
    hline_bottom(part = "body", border = borde) %>%
    font(fontname = "Arial", part = "all") %>% fontsize(size = 9, part = "all") %>%
    bold(part = "header") %>% align(j = 2:5, align = "center", part = "all") %>%
    width(j = 1, width = 2.3) %>% width(j = 2:5, width = 1.55) %>%
    add_footer_lines(c(
      "OR: odds ratio de que una muerte por demencia (o ACV) tenga un código específico; IRR: razón de tasas de incidencia; IC 95 % de Driscoll–Kraay (Newey–West, rezago 4) entre paréntesis.",
      "Modelos mensuales ene-2014 a dic-2025 (69 meses antes y 75 después del GES), ajustados por sexo × grupo de edad, pandemia (mar-2020 a dic-2022) y estacionalidad. El cambio de pendiente compara la tendencia posterior con la previa. La razón de OR > 1 indica que la demencia cambió más que el ACV.",
      "Diferencia con el contrafactual: valor estimado por el modelo en 2025 frente al estimado sin GES (misma pandemia y estacionalidad), en puntos porcentuales (pp) para la especificidad y en % de muertes para la mortalidad; IC 95 % por simulación. Depende de extrapolar la tendencia previa. 2024–2025 son datos preliminares.",
      "Fuente: elaboración propia con defunciones DEIS y población INE.")) %>%
    font(fontname = "Arial", part = "footer") %>% fontsize(size = 8, part = "footer")
  doc <- read_docx() %>%
    body_add_fpar(fpar(ftext("Tabla 2. Serie de tiempo interrumpida: efecto del GES N°85 sobre la especificidad diagnóstica y la mortalidad por demencia, con el ACV como control. Chile, 2014–2025.",
                             fp_text(font.family = "Arial", font.size = 10, bold = TRUE)))) %>%
    body_add_flextable(ft) %>%
    body_end_section_landscape()
  print(doc, target = "04_resultados/modelos_ITS/Tabla_2_borrador.docx")
  cat("\nTabla 2 guardada en 04_resultados/modelos_ITS/Tabla_2_borrador.docx\n")
}
cat("\nFin del script 08.\n")
