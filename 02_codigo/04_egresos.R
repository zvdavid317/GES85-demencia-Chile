# =============================================================================
# 02_codigo/04_egresos.R  —  ETAPA 1 (parte C): limpieza de egresos hospitalarios DEIS
#
# Entrada: 03_datos/brutos/egresos/EGRESOS_AAAA.zip (ZIP del DEIS, uno por año).
#   El CSV se lee directamente desde el ZIP, sin descomprimirlo en disco
#   (cada CSV pesa ~300 MB). Separador ";", codificación Latin-1.
#   Estructura verificada en 2013–2025 y en el diccionario oficial
#   ("Diccionario BD egresos hospitalario.xlsx", idéntico en todos los ZIP):
#     SEXO              HOMBRE / MUJER / DESCONOCIDO / INTERSEX / "*"
#                       (2021: códigos 1 = hombre, 2 = mujer, 3, 9)
#     GRUPO_EDAD        tramos de 10 años: 40 a 49 … 80 a 89, 90 y más, "*"
#                       (2021: tramos de 5 años, 40 A 44 AÑOS … 85 A MAS)
#     PREVISION         1 FONASA, 2 ISAPRE, 3 CAPREDENA, 4 DIPRECA, 5 SISA,
#                       96 NINGUNA, 99 DESCONOCIDO, "*"
#     ANO_EGRESO        año (NO hay fecha ni mes de egreso)
#     DIAG1             diagnóstico principal CIE-10, 4 caracteres, sin punto
#     DIAG2             causa externa (V–Y), NO es un diagnóstico secundario
#     CONDICION_EGRESO  1 vivo, 2 fallecido
#     DIAS_ESTADA       días de estada
#     ERROR             solo 2025: 1 = registro con sexo y diagnóstico
#                       incompatibles (107 casos, ninguno de demencia) -> se excluye
#   "*" = registro con datos demográficos ocultos: ~2–3 % hasta 2022, ~7–8 %
#   desde 2023; 2021 no tiene ocultos.
#   Nombres que cambian: PERTENENCIA_ESTABLECIMIENTO_SALU(D); 2021 sin ETNIA;
#   2021, 2023–2025 sin INTERV_Q/PROCED. No se usan.
#   Codificación: Latin-1 (2025 viene en UTF-8 y 2024 con tildes dañadas);
#   la edad se reconoce por el número inicial, así que las tildes no importan.
#
# Consecuencias para el protocolo:
#   - Sin diagnósticos secundarios: cada egreso tiene un solo código, así que
#     contar egresos = contar diagnósticos principales (no hay doble conteo
#     posible de G30 y F00).
#   - Sin mes: solo análisis ANUAL (no mensual ni trimestral).
#   - Edad: el tramo común a todos los años es 40–49, 50–59, 60–69, 70–79 y
#     80+ (2021 no permite separar 80–89 de 90+).
#
# Salidas:
#   03_datos/egresos_anuales_40mas.csv   conteos anuales por grupo de
#        diagnóstico × tramo de edad × sexo × previsión, con fallecidos y días
#   04_resultados/control_calidad/qc_egresos_por_anio.csv        controles de calidad por año
#
# Ejecutar desde la carpeta raíz:  Rscript 02_codigo/04_egresos.R
# =============================================================================
suppressPackageStartupMessages({
  library(data.table)
})
source("02_codigo/00_funciones_cie10.R")
dir.create("03_datos", showWarnings = FALSE, recursive = TRUE)
dir.create("04_resultados/control_calidad", showWarnings = FALSE, recursive = TRUE)

archivos <- sort(list.files("03_datos/brutos/egresos", pattern = "^EGRESOS_[0-9]{4}\\.zip$",
                            full.names = TRUE))
stopifnot(length(archivos) > 0)

VARS_REQ <- c("SEXO", "GRUPO_EDAD", "PREVISION", "ANO_EGRESO",
              "DIAG1", "DIAG2", "DIAS_ESTADA", "CONDICION_EGRESO")
TRAMOS_HOMOLOGADOS <- c("40 a 49", "50 a 59", "60 a 69", "70 a 79", "80 y más")

# Tramo homologado a partir del texto original. Se toma el primer número del
# texto ("45 A 49 AÑOS" -> 45; "90 y más" -> 90). Los textos de menores de un
# año ("28 DIAS A 2 MES", "menor de un año") quedan como menores de 40.
homologar_tramo <- function(x) {
  n <- suppressWarnings(as.integer(sub("^([0-9]+).*", "\\1", x)))
  n[!grepl("^[0-9]+", x) | grepl("DIA|MES", x, ignore.case = TRUE)] <- NA
  cut(n, breaks = c(40, 50, 60, 70, 80, Inf), right = FALSE, labels = TRAMOS_HOMOLOGADOS)
}

procesar_anio <- function(arch) {
  anio_arch <- as.integer(sub(".*_([0-9]{4})\\.zip$", "\\1", arch))
  contenido <- unzip(arch, list = TRUE)$Name
  csv <- grep("\\.csv$", contenido, value = TRUE, ignore.case = TRUE)
  if (length(csv) != 1) stop(basename(arch), ": se esperaba 1 CSV y hay ", length(csv))
  d <- fread(cmd = sprintf("unzip -p '%s' '%s'", arch, csv), colClasses = "character",
             encoding = "Latin-1", showProgress = FALSE)
  faltan <- setdiff(VARS_REQ, names(d))
  if (length(faltan)) stop(basename(arch), ": faltan variables: ", paste(faltan, collapse = ", "))
  if (!"ERROR" %in% names(d)) d[, ERROR := "0"]
  d <- d[, c(VARS_REQ, "ERROR"), with = FALSE]

  d[, `:=`(
    anio        = anio_arch,                       # ANO_EGRESO es "*" en registros ocultos
    oculto      = SEXO == "*",
    error_flag  = ERROR == "1",
    sexo        = fcase(SEXO %in% c("HOMBRE", "1"), "hombre",
                        SEXO %in% c("MUJER", "2"),  "mujer", default = NA_character_),
    tramo_edad  = as.character(homologar_tramo(GRUPO_EDAD)),
    edad_desc   = GRUPO_EDAD == "*" | GRUPO_EDAD == "",
    prevision   = fcase(PREVISION == "1", "FONASA", PREVISION == "2", "ISAPRE",
                        PREVISION %in% c("3", "4", "5"), "FFAA_otras",
                        PREVISION == "96", "ninguna", default = "desconocida"),
    causa4      = normalizar_cie10(DIAG1),
    fallecido   = CONDICION_EGRESO == "2",
    dias        = suppressWarnings(as.integer(DIAS_ESTADA))
  )]
  d[, edad_40mas := !is.na(tramo_edad)]
  d[, grupo_dx := clasificar_cie10(causa4, "egresos")]

  qc <- d[, .(
    total_egresos        = .N,
    anio_declarado_otro  = sum(ANO_EGRESO != "*" & ANO_EGRESO != as.character(anio_arch)),
    ocultos_asterisco    = sum(oculto),
    pct_ocultos          = round(100 * mean(oculto), 2),
    error_1_excluidos    = sum(error_flag),
    sexo_faltante        = sum(is.na(sexo)),
    edad_desconocida     = sum(edad_desc),
    dx_invalido          = sum(is.na(causa4)),
    con_DIAG2            = sum(DIAG2 != ""),
    egresos_40mas        = sum(edad_40mas),
    demencias_40mas      = sum(edad_40mas & grupo_dx %in% GRUPOS_DEMENCIA_EGR),
    dem_especificas_40mas = sum(edad_40mas & grupo_dx %in% GRUPOS_DEMENCIA_ESPECIFICA),
    F00_F02_40mas        = sum(edad_40mas & substr(causa4, 1, 3) %in% c("F00", "F02")),
    demencias_edad_desconocida = sum(edad_desc & grupo_dx %in% GRUPOS_DEMENCIA_EGR),
    pct_dem_ocultas      = round(100 * sum(edad_desc & grupo_dx %in% GRUPOS_DEMENCIA_EGR) /
                                   sum(grupo_dx %in% GRUPOS_DEMENCIA_EGR), 1),
    fallecidos_dem_40mas = sum(edad_40mas & grupo_dx %in% GRUPOS_DEMENCIA_EGR & fallecido),
    acv_40mas            = sum(edad_40mas & grupo_dx %in% c("acv_especificado", "acv_no_especificado")),
    pct_mal_def_R_40mas  = round(100 * mean(es_mal_definida(causa4)[edad_40mas]), 2)
  ), by = anio]

  agr <- d[edad_40mas == TRUE & !is.na(sexo) & !error_flag,
           .(egresos = .N, fallecidos = sum(fallecido), dias_estada = sum(dias, na.rm = TRUE)),
           by = .(anio, grupo_dx, tramo_edad, sexo, prevision)]
  rm(d); gc()
  list(qc = qc, agr = agr)
}

res <- lapply(archivos, procesar_anio)
qc  <- rbindlist(lapply(res, `[[`, "qc"))
agr <- rbindlist(lapply(res, `[[`, "agr"))

# Solo se conservan los grupos de interés; el resto se resume en "otra_causa".
grupos_interes <- c(GRUPOS_DEMENCIA_EGR, "acv_especificado", "acv_no_especificado",
                    "covid19", "sens_senilidad_R54", "sens_binswanger_I673",
                    "excluido_protocolo", "mal_definida_R")
agr[!grupo_dx %in% grupos_interes, grupo_dx := "otra_causa"]
agr <- agr[, .(egresos = sum(egresos), fallecidos = sum(fallecidos),
               dias_estada = sum(dias_estada)),
           by = .(anio, grupo_dx, tramo_edad, sexo, prevision)]
setorder(agr, anio, grupo_dx, tramo_edad, sexo, prevision)

fwrite(agr, "03_datos/egresos_anuales_40mas.csv")
fwrite(qc,  "04_resultados/control_calidad/qc_egresos_por_anio.csv")

# Detalle de códigos de demencia ≥40 por año (diagnóstico principal)
print(qc)
cat("\nListo. Años de egresos procesados:", paste(qc$anio, collapse = ", "), "\n")
