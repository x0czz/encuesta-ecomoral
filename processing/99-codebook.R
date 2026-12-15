# =============================================================================
# 99-codebook.R
# Genera el libro de códigos de la Encuesta Economía Moral en un solo Excel,
# en la raíz del repositorio:
#
#   Libro_de_codigos_Encuesta_Economia_Moral.xlsx
#
# Pestañas:
#   - Indice: lista de bases con su levantamiento, ola, filas y variables
#   - una pestaña por base procesada (8)
#   - atributos_vinetas: las 120 viñetas del módulo factorial
#
# Columnas de cada libro: variable, etiqueta, tipo, categorías de respuesta,
# casos válidos y porcentaje de casos perdidos.
#
# Requiere haber corrido antes los scripts e3-* y fs-*.
# =============================================================================

library(haven)
library(dplyr)
library(labelled)
library(openxlsx)

rm(list = ls())

out_file <- "Libro_de_codigos_Encuesta_Economia_Moral.xlsx"

# Bases procesadas -------------------------------------------------------------
bases <- tibble::tribble(
  ~base,                        ~levantamiento,          ~ola,                      ~descripcion,
  "db_proc_e3_w01",             "Panel 2019-2020",       "1",                       "Línea base",
  "db_proc_e3_w02",             "Panel 2019-2020",       "2",                       "Experimento de información",
  "db_proc_e3_w03",             "Panel 2019-2020",       "3",                       "Seguimiento",
  "ecomoral_e3_wide",           "Panel 2019-2020",       "1, 2 y 3 (ancho)",        "Una fila por persona; variables de cada ola con sufijo _w01, _w02, _w03",
  "ecomoral_e3_long",           "Panel 2019-2020",       "1, 2 y 3 (largo)",        "Una fila por persona y ola; variables armonizadas",
  "db_proc_fs_w01",             "Módulo factorial 2020", "1",                       "Experimento de información y viñetas",
  "db_proc_fs_w02",             "Módulo factorial 2020", "2",                       "Viñetas, meritocracia y atribuciones",
  "ecomoral_fs_vignettes_long", "Módulo factorial 2020", "1 y 2 (viñetas)",         "Una fila por persona, ola y viñeta respondida"
)

load_obj <- function(name) {
  e <- new.env()
  load(file.path("output/data", paste0(name, ".RData")), envir = e)
  get(name, envir = e)
}

codebook <- function(df) {
  data.frame(
    variable  = names(df),
    etiqueta  = vapply(df, function(x) {
      l <- var_label(x); if (is.null(l)) "" else gsub("\\s+", " ", l)
    }, character(1)),
    tipo      = vapply(df, function(x) class(zap_labels(x))[1], character(1)),
    categorias = vapply(df, function(x) {
      v <- val_labels(x)
      if (is.null(v)) "" else paste(paste0(v, " = ", names(v)), collapse = "; ")
    }, character(1)),
    casos_validos = vapply(df, function(x) sum(!is.na(x) & as.character(x) != ""), integer(1)),
    stringsAsFactors = FALSE
  ) %>%
    mutate(pct_perdidos = round(100 * (1 - casos_validos / nrow(df)), 1))
}

datos <- lapply(bases$base, load_obj)
names(datos) <- bases$base
bases$filas     <- vapply(datos, nrow, integer(1))
bases$variables <- vapply(datos, ncol, integer(1))

# Estilos ---------------------------------------------------------------------------
st_head  <- createStyle(fontName = "Arial", fontSize = 10, textDecoration = "bold",
                        fgFill = "#1F3864", fontColour = "#FFFFFF", wrapText = TRUE,
                        valign = "center", border = "bottom")
st_body  <- createStyle(fontName = "Arial", fontSize = 10, valign = "top", wrapText = TRUE)
st_num   <- createStyle(fontName = "Arial", fontSize = 10, valign = "top", numFmt = "#,##0")
st_pct   <- createStyle(fontName = "Arial", fontSize = 10, valign = "top", numFmt = "0.0")
st_title <- createStyle(fontName = "Arial", fontSize = 14, textDecoration = "bold")
st_note  <- createStyle(fontName = "Arial", fontSize = 10, fontColour = "#595959", wrapText = TRUE)

wb <- createWorkbook()

# Índice -------------------------------------------------------------------------------
addWorksheet(wb, "Indice", gridLines = FALSE)
writeData(wb, "Indice", "Libro de códigos - Encuesta Economía Moral", startRow = 1)
writeData(wb, "Indice",
          "Fondecyt 1160921. Una pestaña por base procesada; las bases están en output/data/ en formato .RData, .dta y .sav.",
          startRow = 2)
addStyle(wb, "Indice", st_title, rows = 1, cols = 1)
addStyle(wb, "Indice", st_note, rows = 2, cols = 1)

idx <- bases %>%
  transmute(`N.º` = row_number(), Base = base, Levantamiento = levantamiento, Ola = ola,
            Contenido = descripcion, Filas = filas, Variables = variables)
writeData(wb, "Indice", idx, startRow = 4, headerStyle = st_head)
addStyle(wb, "Indice", st_body, rows = 5:(4 + nrow(idx)), cols = 1:5, gridExpand = TRUE)
addStyle(wb, "Indice", st_num, rows = 5:(4 + nrow(idx)), cols = 6:7, gridExpand = TRUE)
for (i in seq_len(nrow(idx))) {
  writeFormula(wb, "Indice",
               x = sub("^=", "", makeHyperlinkString(sheet = idx$Base[i], row = 1, col = 1, text = idx$Base[i])),
               startCol = 2, startRow = 4 + i)
}
writeData(wb, "Indice", "atributos_vinetas: las 120 viñetas del módulo factorial y sus ocho atributos.",
          startRow = 6 + nrow(idx))
addStyle(wb, "Indice", st_note, rows = 6 + nrow(idx), cols = 1)
setColWidths(wb, "Indice", cols = 1:7, widths = c(6, 28, 22, 18, 60, 10, 10))

# Una pestaña por base -----------------------------------------------------------------
for (b in bases$base) {
  cb <- codebook(datos[[b]])
  addWorksheet(wb, b)
  writeData(wb, b, cb, headerStyle = st_head)
  n <- nrow(cb) + 1
  addStyle(wb, b, st_body, rows = 2:n, cols = 1:4, gridExpand = TRUE)
  addStyle(wb, b, st_num,  rows = 2:n, cols = 5, gridExpand = TRUE)
  addStyle(wb, b, st_pct,  rows = 2:n, cols = 6, gridExpand = TRUE)
  setColWidths(wb, b, cols = 1:6, widths = c(26, 70, 12, 60, 13, 13))
  freezePane(wb, b, firstRow = TRUE)
  addFilter(wb, b, rows = 1, cols = 1:6)
}

# Atributos de las viñetas -----------------------------------------------------------
vig <- read.csv("input/factorial-vinetas-atributos.csv", encoding = "UTF-8",
                colClasses = c(vig_id = "character"))
addWorksheet(wb, "atributos_vinetas")
writeData(wb, "atributos_vinetas", vig, headerStyle = st_head)
addStyle(wb, "atributos_vinetas", st_body, rows = 2:(nrow(vig) + 1), cols = 1:ncol(vig), gridExpand = TRUE)
setColWidths(wb, "atributos_vinetas", cols = 1:ncol(vig), widths = "auto")
freezePane(wb, "atributos_vinetas", firstRow = TRUE)
addFilter(wb, "atributos_vinetas", rows = 1, cols = 1:ncol(vig))

saveWorkbook(wb, out_file, overwrite = TRUE)

# Limpieza de referencias a partes vacías ---------------------------------------
# Algunas instalaciones de openxlsx declaran dibujos (drawings) que no llegan a
# escribir en el archivo, y Excel lo reporta como dañado. Esta función elimina
# esas referencias si las partes no existen; si existen, no cambia nada.
fix_dangling_parts <- function(path) {
  tmp <- tempfile("xlsx_")
  utils::unzip(path, exdir = tmp)
  ct_file <- file.path(tmp, "[Content_Types].xml")
  ct <- readLines(ct_file, warn = FALSE, encoding = "UTF-8")
  ct <- paste(ct, collapse = "")
  overrides <- regmatches(ct, gregexpr("<Override [^>]*/>", ct))[[1]]
  for (o in overrides) {
    part <- sub('.*PartName="/([^"]+)".*', "\\1", o)
    if (!file.exists(file.path(tmp, part))) ct <- sub(o, "", ct, fixed = TRUE)
  }
  writeLines(ct, ct_file, useBytes = TRUE)
  rels_dir <- file.path(tmp, "xl", "worksheets", "_rels")
  for (rf in list.files(rels_dir, full.names = TRUE)) {
    x <- paste(readLines(rf, warn = FALSE, encoding = "UTF-8"), collapse = "")
    rels <- regmatches(x, gregexpr("<Relationship [^>]*/>", x))[[1]]
    for (r in rels) {
      target <- sub('.*Target="([^"]+)".*', "\\1", r)
      if (!grepl("^https?:", target) &&
          !file.exists(file.path(tmp, "xl", "worksheets", target))) {
        x <- sub(r, "", x, fixed = TRUE)
      }
    }
    writeLines(x, rf, useBytes = TRUE)
  }
  old <- setwd(tmp)
  on.exit(setwd(old), add = TRUE)
  unlink(normalizePath(file.path(old, path)))
  zip::zipr(zipfile = file.path(old, path), files = list.files(tmp, all.files = FALSE),
            recurse = TRUE, include_directories = FALSE)
}
fix_dangling_parts(out_file)

message("Libro de códigos generado: ", out_file)
