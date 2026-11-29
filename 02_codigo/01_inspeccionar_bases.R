# =============================================================================
# 02_codigo/01_inspeccionar_bases.R — Revisión de estructura de una base DEIS
#
# Uso:  Rscript 02_codigo/01_inspeccionar_bases.R ruta/al/archivo.csv [salida.txt]
#
# No supone ningún nombre de variable. Para cada columna informa: tipo,
# número y % de faltantes (incluye celdas vacías), número de valores
# distintos y ejemplos. Detecta columnas que parecen códigos CIE-10 y
# describe su formato (con/sin punto, largo, uso de "X" final), y columnas
# que parecen fechas o años, para saber qué años trae realmente la base.
# Si el archivo es muy pesado para subirlo al chat, se puede correr localmente
# y pegar el .txt resultante.
# =============================================================================
suppressPackageStartupMessages({ library(data.table) })

args <- commandArgs(trailingOnly = TRUE)
arch <- args[1]
salida <- if (length(args) >= 2) args[2] else
  file.path("04_resultados/control_calidad", paste0("estructura_", tools::file_path_sans_ext(basename(arch)), ".txt"))
dir.create(dirname(salida), showWarnings = FALSE, recursive = TRUE)

# Lectura: todo como texto, para ver el formato original sin conversiones.
ext <- tolower(tools::file_ext(arch))
if (ext %in% c("xlsx", "xls")) {
  d <- as.data.table(readxl::read_excel(arch, col_types = "text"))
} else {
  # fread detecta separador (; , | tab). Si la codificación es latin1, se indica.
  d <- fread(arch, colClasses = "character", encoding = "UTF-8", showProgress = FALSE)
  if (any(grepl("�", names(d)))) d <- fread(arch, colClasses = "character",
                                                 encoding = "Latin-1", showProgress = FALSE)
}

out <- c(sprintf("ARCHIVO: %s", basename(arch)),
         sprintf("Filas: %s | Columnas: %d", format(nrow(d), big.mark = ".", decimal.mark = ","), ncol(d)), "")

patron_cie <- "^[A-Za-z][0-9]{2}(\\.?[0-9Xx]{0,2})?$"
for (v in names(d)) {
  x <- d[[v]]
  vacio <- is.na(x) | trimws(x) == ""
  xx <- x[!vacio]
  num <- suppressWarnings(as.numeric(xx))
  tipo <- if (length(xx) && mean(!is.na(num)) > 0.99) "numérico (leído como texto)" else "texto"
  nd <- uniqueN(xx)
  out <- c(out, sprintf("== %s | %s | faltantes: %s (%.2f%%) | distintos: %s",
                        v, tipo, format(sum(vacio), big.mark = ".", decimal.mark = ","),
                        100 * mean(vacio), format(nd, big.mark = ".", decimal.mark = ",")))
  if (nd <= 25) {
    tb <- sort(table(xx, useNA = "no"), decreasing = TRUE)
    out <- c(out, paste0("   valores: ", paste(sprintf("%s=%s", names(tb), tb), collapse = "; ")))
  } else {
    out <- c(out, paste0("   ejemplos: ", paste(head(unique(xx), 12), collapse = " | ")))
    if (tipo != "texto") out <- c(out, sprintf("   rango: %s a %s", min(num, na.rm = TRUE), max(num, na.rm = TRUE)))
  }
  # ¿Parece código CIE-10?
  if (length(xx) && mean(grepl(patron_cie, trimws(xx))) > 0.8) {
    y <- trimws(xx)
    out <- c(out, sprintf("   >> parece CIE-10: con punto %.1f%% | largo %s | con X final %.1f%% | ej. demencia/ACV: %s",
                          100 * mean(grepl("\\.", y)),
                          paste(names(table(nchar(y))), table(nchar(y)), sep = ":", collapse = " "),
                          100 * mean(grepl("[Xx]$", y)),
                          paste(head(sort(unique(y[grepl("^(G30|F0[0-3]|G31|I6[0-4])", y)])), 25), collapse = " ")))
  }
  # ¿Parece fecha? (dd-mm-aaaa, aaaa-mm-dd, dd/mm/aaaa)
  if (length(xx) && mean(grepl("^[0-9]{1,4}[-/][0-9]{1,2}[-/][0-9]{1,4}", xx)) > 0.8) {
    anios <- regmatches(xx, regexpr("(19|20)[0-9]{2}", xx))
    out <- c(out, "   >> parece fecha; años encontrados:",
             paste0("      ", paste(sprintf("%s=%s", names(table(anios)), table(anios)), collapse = "; ")))
  }
}
writeLines(out, salida)
cat(out, sep = "\n")
