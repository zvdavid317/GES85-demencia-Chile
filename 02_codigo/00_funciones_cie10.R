# =============================================================================
# 02_codigo/00_funciones_cie10.R
# Normalización y clasificación de códigos CIE-10 para el estudio
# "GES N°85 y especificidad diagnóstica de las demencias en Chile, 2013–2025".
#
# Estas funciones NO dependen de los nombres de variables de las bases DEIS:
# reciben un vector de códigos y devuelven un vector. Se usan igual en
# defunciones (causa básica) y en egresos (diagnóstico principal/secundarios).
# =============================================================================

# -----------------------------------------------------------------------------
# normalizar_cie10()
# Lleva cualquier código a 4 caracteres, sin punto, en mayúsculas.
#   "g30.1" -> "G301" | "F03" -> "F03X" | "F03.X" -> "F03X" | "I64 " -> "I64X"
#   ""/NA   -> NA
# Regla: los códigos de 3 caracteres se rellenan con "X" (convención DEIS).
# Los de 5 o más caracteres (extensiones nacionales) se truncan a 4.
# Los códigos que no tienen la forma letra + 2 dígitos se devuelven como NA
# y se cuentan aparte en el control de calidad (ver codigo_valido()).
# -----------------------------------------------------------------------------
normalizar_cie10 <- function(x) {
  x <- toupper(trimws(as.character(x)))
  x <- gsub("[^A-Z0-9]", "", x)          # quita punto, guiones, espacios, asteriscos, dagas
  x[x == ""] <- NA_character_
  x <- ifelse(!is.na(x) & nchar(x) == 3, paste0(x, "X"), x)
  x <- ifelse(!is.na(x) & nchar(x) > 4, substr(x, 1, 4), x)
  x[!is.na(x) & !grepl("^[A-Z][0-9]{2}[0-9X]$", x)] <- NA_character_
  x
}

# TRUE si el código original, una vez normalizado, tiene forma CIE-10 válida.
codigo_valido <- function(x) !is.na(normalizar_cie10(x))

# -----------------------------------------------------------------------------
# clasificar_cie10()
# Asigna cada código normalizado (4 caracteres) a UN grupo mutuamente
# excluyente, según las instrucciones del proyecto (edad ≥40 se filtra aparte).
#
# fuente = "defunciones": solo causa básica. F00 y F02 son códigos "asterisco"
#          (manifestación) y la OMS no permite usarlos como causa básica; si
#          aparecen, se marcan como "dem_asterisco_revisar" y NO entran al total
#          de demencias, para poder reportar cuántos son.
# fuente = "egresos": F00 se suma a Alzheimer, F02.0 a frontotemporal y
#          F02.1–F02.4/F02.8 forman "dem_en_otras_enf".
# -----------------------------------------------------------------------------
clasificar_cie10 <- function(cod4, fuente = c("defunciones", "egresos")) {
  fuente <- match.arg(fuente)
  c3 <- substr(cod4, 1, 3)
  g  <- rep("otra_causa", length(cod4))

  # --- Demencias ---------------------------------------------------------
  g[c3 == "G30"]                         <- "dem_alzheimer"
  g[c3 == "F01"]                         <- "dem_vascular"
  g[cod4 == "G310"]                      <- "dem_frontotemporal"
  g[cod4 == "G318"]                      <- "dem_lewy_otras_degenerativas"
  g[c3 == "F03" | cod4 %in% c("G311", "G319")] <- "dem_no_especificada"

  if (fuente == "egresos") {
    g[c3 == "F00"]                       <- "dem_alzheimer"
    g[cod4 == "F020"]                    <- "dem_frontotemporal"
    g[cod4 %in% c("F021", "F022", "F023", "F024", "F028")] <- "dem_en_otras_enf"
  } else {
    g[c3 == "F00" | c3 == "F02"]         <- "dem_asterisco_revisar"
  }

  # --- Control: ACV ------------------------------------------------------
  g[c3 %in% c("I60", "I61", "I62", "I63")] <- "acv_especificado"   # I60–I63
  g[c3 == "I64"]                         <- "acv_no_especificado"  # I64

  # --- Pandemia ----------------------------------------------------------
  g[cod4 %in% c("U071", "U072")]         <- "covid19"

  # --- Solo para análisis de sensibilidad ---------------------------------
  g[cod4 == "R54X" | c3 == "R54"]        <- "sens_senilidad_R54"
  g[cod4 == "I673"]                      <- "sens_binswanger_I673"

  # --- Causas mal definidas (R00–R99) salvo R54, que tiene grupo propio ---
  g[substr(cod4, 1, 1) == "R" & c3 != "R54"] <- "mal_definida_R"

  # --- Exclusiones explícitas (se etiquetan para documentarlas) -----------
  g[cod4 %in% c("F050", "F059", "F067", "G312", "F106", "F107", "A810") |
      c3 == "G10"]                       <- "excluido_protocolo"

  # --- Código faltante o inválido -----------------------------------------
  g[is.na(cod4)]                         <- "sin_codigo_valido"
  g
}

# Grupos que forman el total de demencias y el numerador de especificidad.
GRUPOS_DEMENCIA_DEF <- c("dem_alzheimer", "dem_vascular", "dem_frontotemporal",
                         "dem_lewy_otras_degenerativas", "dem_no_especificada")
GRUPOS_DEMENCIA_EGR <- c(GRUPOS_DEMENCIA_DEF, "dem_en_otras_enf")
GRUPOS_DEMENCIA_ESPECIFICA <- c("dem_alzheimer", "dem_vascular",
                                "dem_frontotemporal",
                                "dem_lewy_otras_degenerativas")

# Causa mal definida (capítulo XVIII, R00–R99). Incluye R54 a propósito:
# para el control de calidad interesa todo el capítulo.
es_mal_definida <- function(cod4) !is.na(cod4) & substr(cod4, 1, 1) == "R"

# -----------------------------------------------------------------------------
# grupo_edad_quinquenal(): 40–44 … 80–84, 85+. Menores de 40 -> NA.
# -----------------------------------------------------------------------------
NIVELES_EDAD <- c("40-44", "45-49", "50-54", "55-59", "60-64", "65-69",
                  "70-74", "75-79", "80-84", "85+")
grupo_edad_quinquenal <- function(edad) {
  cut(edad, breaks = c(40, 45, 50, 55, 60, 65, 70, 75, 80, 85, Inf),
      labels = NIVELES_EDAD, right = FALSE)
}
