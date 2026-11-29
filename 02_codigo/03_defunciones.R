# =============================================================================
# 02_codigo/03_defunciones.R  —  ETAPA 1 (parte B): limpieza de defunciones DEIS
#
# Entrada: 03_datos/brutos/defunciones/DEIS_def_AAAA.xlsx (un archivo por año).
#   Estructura verificada en 2013–2016 (02_codigo/01_inspeccionar_bases.R): 27 columnas
#   iguales en todos los años, una hoja con datos. Variables usadas:
#     AÑO                        año de defunción
#     FECHA_DEF                  fecha de defunción (número de serie de Excel)
#     SEXO_NOMBRE                Hombre / Mujer / Indeterminado
#     EDAD_TIPO, EDAD_CANT       unidad de la edad (1 = años; 2, 3, 4 = menos
#                                de un año) y cantidad
#     CODIGO_SUBCATEGORIA_DIAG1  causa básica CIE-10, 4 caracteres, sin punto,
#                                con X final en categorías de 3 caracteres
#     CODIGO_CATEGORIA_DIAG1     misma causa a 3 caracteres (control cruzado)
#     DIAG2                      causa externa (V01–Y98), solo en lesiones
#   La columna DIAG1 viene VACÍA en el 100 % de los registros 2013–2023 y
#   llena en 2025; por eso la causa se toma de CODIGO_SUBCATEGORIA_DIAG1 y,
#   solo si esta falta, de DIAG1 (ocurre en 2 registros de 2025).
#   Verificado en 2013–2023 y 2025 (falta el archivo 2024). Desde 2020 los
#   números vienen como "2020.0", "1.0"; as.integer() los lee bien.
#
# Salidas:
#   03_datos/defunciones_limpias.rds          microdatos limpios (todas las edades)
#   03_datos/defunciones_mensuales_40mas.csv  producto (b): conteos mensuales
#                                                  grupo × edad quinquenal × sexo
#   04_resultados/control_calidad/qc_defunciones_por_anio.csv         controles de calidad por año
#
# Ejecutar desde la carpeta raíz:  Rscript 02_codigo/03_defunciones.R
# =============================================================================

suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(tidyr)
  library(readr)
})
source("02_codigo/00_funciones_cie10.R")
dir.create("03_datos", showWarnings = FALSE, recursive = TRUE)
dir.create("04_resultados/control_calidad", showWarnings = FALSE, recursive = TRUE)

# -----------------------------------------------------------------------------
# 1. Lectura de todos los años disponibles
# -----------------------------------------------------------------------------
archivos <- sort(list.files("03_datos/brutos/defunciones",
                            pattern = "^DEIS_def_[0-9]{4}\\.xlsx$", full.names = TRUE))
stopifnot(length(archivos) > 0)

# Variables mínimas que debe traer cada archivo. Si un año nuevo las trae con
# otro nombre, el script se detiene y avisa, en vez de suponer.
VARS_REQ <- c("AÑO", "FECHA_DEF", "SEXO_NOMBRE", "EDAD_TIPO", "EDAD_CANT",
              "DIAG1", "CODIGO_CATEGORIA_DIAG1", "CODIGO_SUBCATEGORIA_DIAG1", "DIAG2",
              "CAPITULO_DIAG1", "LUGAR_DEFUNCION")

leer_def <- function(arch) {
  hojas <- excel_sheets(arch)
  d <- read_excel(arch, sheet = hojas[1], col_types = "text")   # 1.ª hoja = datos
  faltan <- setdiff(VARS_REQ, names(d))
  if (length(faltan)) stop(basename(arch), ": faltan variables: ",
                           paste(faltan, collapse = ", "))
  d |> select(all_of(VARS_REQ)) |> mutate(archivo = basename(arch))
}
def_raw <- bind_rows(lapply(archivos, leer_def))

# -----------------------------------------------------------------------------
# 2. Limpieza
# -----------------------------------------------------------------------------
# Fecha: en estos archivos es un número de serie de Excel (días desde
# 30-12-1899). Se acepta también texto aaaa-mm-dd o dd-mm-aaaa por si algún
# año posterior cambia el formato.
parsear_fecha <- function(x) {
  n <- suppressWarnings(as.numeric(x))
  f <- as.Date(n, origin = "1899-12-30")
  sin <- is.na(f) & !is.na(x)
  f[sin] <- as.Date(x[sin], tryFormats = c("%Y-%m-%d", "%d-%m-%Y", "%d/%m/%Y"),
                    optional = TRUE)
  f
}

def <- def_raw |>
  transmute(
    archivo,
    anio      = as.integer(`AÑO`),
    fecha_def = parsear_fecha(FECHA_DEF),
    mes       = as.integer(format(fecha_def, "%m")),

    # Sexo: "Indeterminado" se trata como faltante.
    sexo = case_when(SEXO_NOMBRE == "Hombre" ~ "hombre",
                     SEXO_NOMBRE == "Mujer"  ~ "mujer",
                     TRUE                    ~ NA_character_),

    # Edad en años cumplidos. EDAD_TIPO 2, 3 y 4 (meses, días, horas) = menor
    # de 1 año -> 0. EDAD_TIPO faltante -> edad faltante.
    edad_tipo = as.integer(EDAD_TIPO),
    edad_cant = as.integer(EDAD_CANT),
    # EDAD_TIPO = 0 (2 registros en 2021) no está en el diccionario -> faltante.
    edad = case_when(edad_tipo == 1           ~ edad_cant,
                     edad_tipo %in% c(2, 3, 4) ~ 0L,
                     TRUE                      ~ NA_integer_),

    # Causa básica normalizada a 4 caracteres y su categoría de 3.
    causa_orig = coalesce(CODIGO_SUBCATEGORIA_DIAG1, DIAG1),
    causa4     = normalizar_cie10(causa_orig),
    diag1_norm = normalizar_cie10(DIAG1),
    cat3_orig  = CODIGO_CATEGORIA_DIAG1,
    causa_ext  = normalizar_cie10(DIAG2),
    capitulo   = CAPITULO_DIAG1,
    lugar      = LUGAR_DEFUNCION
  ) |>
  mutate(
    grupo_causa = clasificar_cie10(causa4, "defunciones"),
    mal_definida = es_mal_definida(causa4),
    grupo_edad  = grupo_edad_quinquenal(edad),
    edad_40mas  = !is.na(edad) & edad >= 40
  )

# -----------------------------------------------------------------------------
# 3. Controles de calidad por año
# -----------------------------------------------------------------------------
qc <- def |>
  group_by(anio) |>
  summarise(
    total_defunciones   = n(),
    sin_fecha           = sum(is.na(fecha_def)),
    fecha_otro_anio     = sum(!is.na(fecha_def) & as.integer(format(fecha_def, "%Y")) != anio),
    sexo_faltante       = sum(is.na(sexo)),
    edad_faltante       = sum(is.na(edad)),
    edad_mayor_110      = sum(edad > 110, na.rm = TRUE),
    causa_invalida      = sum(is.na(causa4)),
    causa_vs_cat3_difiere = sum(!is.na(causa4) & substr(causa4, 1, 3) != cat3_orig, na.rm = TRUE),
    causa_vs_diag1_difiere = sum(!is.na(diag1_norm) & causa4 != diag1_norm, na.rm = TRUE),
    edad_tipo_fuera_dicc = sum(!is.na(edad_tipo) & !edad_tipo %in% 1:4),
    pct_mal_definidas_R = round(100 * mean(mal_definida), 2),
    def_40mas           = sum(edad_40mas),
    pct_mal_def_R_40mas = round(100 * mean(mal_definida[edad_40mas]), 2),
    demencias_40mas     = sum(edad_40mas & grupo_causa %in% GRUPOS_DEMENCIA_DEF),
    dem_especificas_40mas = sum(edad_40mas & grupo_causa %in% GRUPOS_DEMENCIA_ESPECIFICA),
    indice_especificidad_dem = round(dem_especificas_40mas / demencias_40mas, 3),
    asterisco_F00_F02   = sum(grupo_causa == "dem_asterisco_revisar"),
    acv_40mas           = sum(edad_40mas & grupo_causa %in% c("acv_especificado", "acv_no_especificado")),
    indice_especificidad_acv = round(sum(edad_40mas & grupo_causa == "acv_especificado") / acv_40mas, 3),
    r54_40mas           = sum(edad_40mas & grupo_causa == "sens_senilidad_R54"),
    excluidos_protocolo_40mas = sum(edad_40mas & grupo_causa == "excluido_protocolo"),
    .groups = "drop"
  )
write_csv(qc, "04_resultados/control_calidad/qc_defunciones_por_anio.csv")

# Detalle de demencias por subtipo y año (≥40), para revisar coherencia.
qc_sub <- def |>
  filter(edad_40mas, grepl("^dem_|^acv_|^sens_|^excluido", grupo_causa)) |>
  count(anio, grupo_causa) |>
  pivot_wider(names_from = anio, values_from = n, values_fill = 0)
write_csv(qc_sub, "04_resultados/control_calidad/qc_defunciones_subtipos_40mas.csv")

# -----------------------------------------------------------------------------
# 4. Guardar microdatos limpios (todas las edades; la etapa 2 los usa para la
#    tabla de frecuencias de códigos por año)
# -----------------------------------------------------------------------------
saveRDS(select(def, -cat3_orig, -diag1_norm), "03_datos/defunciones_limpias.rds")

# -----------------------------------------------------------------------------
# 5. Producto (b): conteos mensuales ≥40 por grupo × edad quinquenal × sexo
# -----------------------------------------------------------------------------
# Se excluyen del conteo mensual los registros sin fecha, sin sexo o sin edad
# (su número por año queda en el control de calidad). La grilla se completa
# con ceros para que cada combinación mes × grupo × edad × sexo exista.
agregada <- def |>
  filter(edad_40mas, !is.na(sexo), !is.na(fecha_def)) |>
  mutate(mes_fecha = as.Date(format(fecha_def, "%Y-%m-01"))) |>
  count(mes_fecha, grupo_causa, sexo, grupo_edad, name = "defunciones")

# Solo los años con archivo: un año ausente (p. ej., 2024) NO debe aparecer
# como meses con cero defunciones.
anios_presentes <- sort(unique(def$anio))
meses <- as.Date(sprintf("%d-%02d-01", rep(anios_presentes, each = 12), rep(1:12, length(anios_presentes))))
faltan_anios <- setdiff(min(anios_presentes):max(anios_presentes), anios_presentes)
if (length(faltan_anios)) warning("Años sin archivo de defunciones: ",
                                  paste(faltan_anios, collapse = ", "))
grupos <- sort(unique(c(GRUPOS_DEMENCIA_DEF, "dem_asterisco_revisar",
                        "acv_especificado", "acv_no_especificado", "covid19",
                        "sens_senilidad_R54", "sens_binswanger_I673",
                        "mal_definida_R", "excluido_protocolo",
                        "otra_causa", "sin_codigo_valido")))

agregada <- agregada |>
  mutate(grupo_edad = factor(grupo_edad, levels = NIVELES_EDAD)) |>
  complete(mes_fecha = meses, grupo_causa = grupos,
           sexo = c("hombre", "mujer"),
           grupo_edad = factor(NIVELES_EDAD, levels = NIVELES_EDAD),
           fill = list(defunciones = 0L)) |>
  mutate(anio = as.integer(format(mes_fecha, "%Y")),
         mes  = as.integer(format(mes_fecha, "%m"))) |>
  select(anio, mes, mes_fecha, grupo_causa, sexo, grupo_edad, defunciones) |>
  arrange(mes_fecha, grupo_causa, sexo, grupo_edad)

# Control: la base agregada debe sumar lo mismo que los microdatos filtrados.
stopifnot(sum(agregada$defunciones) ==
            sum(def$edad_40mas & !is.na(def$sexo) & !is.na(def$fecha_def)))

write_csv(agregada, "03_datos/defunciones_mensuales_40mas.csv")

print(as.data.frame(qc))
cat("\nListo. Años procesados:", paste(sort(unique(def$anio)), collapse = ", "), "\n")
