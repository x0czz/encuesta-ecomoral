# =============================================================================
# fs-01-proc-data.R
# Encuesta factorial sobre impuestos: panel online de 2 olas
# (Netquest, sep. - oct. 2020)
#
# Para cada ola:
#   1. Importa la base original exportada desde Qualtrics.
#   2. Reemplaza el ticket de Netquest por el id anónimo (ver 00-ids.R).
#   3. Conserva solo los casos que aceptaron participar y completaron la
#      encuesta. Si un panelista respondió más de una vez, conserva su
#      primera respuesta completa.
#   4. Elimina datos personales y metadatos de Qualtrics.
#   5. Crea variables de diseño: grupo experimental (ola 1) y deck de
#      viñetas asignado (ambas olas).
#   6. Convierte las respuestas a las viñetas (texto con "$" y puntos) a
#      números.
#   7. Exporta en .RData, .dta y .sav a output/data/.
#
# Requiere haber corrido antes processing/00-ids.R
# =============================================================================

library(haven)
library(dplyr)
library(labelled)

rm(list = ls())

orig      <- "input/data/original/factorial"
crosswalk <- readRDS("input/data/private/crosswalk_ids.rds")
vig_attr  <- read.csv("input/factorial-vinetas-atributos.csv",
                      colClasses = c(vig_id = "character"), encoding = "UTF-8")

drop_vars <- c("Status", "IPAddress", "RecordedDate", "ResponseId",
               "RecipientLastName", "RecipientFirstName", "RecipientEmail",
               "ExternalReference", "LocationLatitude", "LocationLongitude",
               "DistributionChannel", "UserLanguage", "ticket")

panelist_id <- function(ticket) {
  ticket <- as.character(ticket)
  ok <- grepl("^[^_]+_[^_]+_[^_]+_[^_]+$", ticket)
  out <- sub("_.*$", "", ticket)
  out[!ok | out == "kysul3gr7hfixvdx"] <- NA_character_
  out
}

# "$1.200.000" -> 1200000 ; "$27.173,88" -> 27173.88 ; "$" -> NA
as_pesos <- function(x) {
  x <- gsub("[$[:space:]]", "", as.character(x))
  x <- gsub(".", "", x, fixed = TRUE)
  x <- sub(",", ".", x, fixed = TRUE)
  suppressWarnings(as.numeric(ifelse(x == "", NA, x)))
}

proc_wave <- function(file) {
  df <- read_sav(file)
  df$panelist <- panelist_id(df$ticket)

  df <- df %>%
    filter(consen %in% 1, Finished == 1, !is.na(ingresos), !is.na(panelist)) %>%
    arrange(StartDate) %>%
    distinct(panelist, .keep_all = TRUE) %>%
    left_join(crosswalk, by = "panelist") %>%
    select(id, everything(), -panelist, -any_of(drop_vars)) %>%
    rename(consentimiento = consen)

  # Respuestas a viñetas: p_a_* = impuesto percibido; p_b_* = impuesto justo
  vig <- grep("^p_[ab]_[0-9]+$", names(df), value = TRUE)
  for (v in vig) {
    lab <- var_label(df[[v]])
    df[[v]] <- as_pesos(df[[v]])
    var_label(df[[v]]) <- lab
  }

  # Deck asignado: se deduce de las viñetas respondidas, usando la tabla de
  # atributos (input/factorial-vinetas-atributos.csv: vig_id -> deck)
  pa <- grep("^p_a_[0-9]+$", names(df), value = TRUE)
  answered <- !is.na(as.matrix(df[pa])) | !is.na(as.matrix(df[sub("p_a_", "p_b_", pa)]))
  deck_by_code <- setNames(vig_attr$deck, vig_attr$vig_id)
  codes <- sub("p_a_", "", pa)
  df$deck <- apply(answered, 1, function(r) {
    m <- unique(deck_by_code[codes[r]])
    if (length(m) == 1) as.integer(m) else NA_integer_
  })
  var_label(df$deck) <- "Deck de 12 viñetas asignado al azar (1-10)"
  df$n_vinetas <- rowSums(answered)
  var_label(df$n_vinetas) <- "Número de viñetas respondidas (de 12)"
  df
}

# Ola 1: experimento de información + viñetas -----------------------------------
w01 <- proc_wave(file.path(orig, "factorial_ola1.sav"))

w01$tratamiento <- case_when(
  !is.na(w01$FL_551_DO_Control)                 ~ 1L,
  !is.na(w01$FL_551_DO_Tratamiento_pobreza)     ~ 2L,
  !is.na(w01$FL_551_DO_Tratamiento_desigualdad) ~ 3L
)
w01$tratamiento <- labelled(w01$tratamiento,
                            c("Control (cigarrillos)" = 1, "Pobreza" = 2, "Desigualdad" = 3),
                            label = "Grupo experimental (asignación aleatoria)")

# Ola 2: viñetas (nuevo deck al azar), meritocracia y atribuciones ----------------
w02 <- proc_wave(file.path(orig, "factorial_ola2.sav"))

# Quitar variables de flujo y cuotas de Qualtrics --------------------------------
w01 <- select(w01, -starts_with("FL_"), -starts_with("Q_"))
w02 <- select(w02, -starts_with("FL_"), -starts_with("Q_"))

var_label(w01$id) <- var_label(w02$id) <- "Identificador anónimo del encuestado"

# Exportar -------------------------------------------------------------------------
dir.create("output/data", showWarnings = FALSE, recursive = TRUE)
export <- function(df, name) {
  names(df) <- gsub(".", "_", names(df), fixed = TRUE)
  assign(name, df)
  save(list = name, file = file.path("output/data", paste0(name, ".RData")))
  write_dta(df, file.path("output/data", paste0(name, ".dta")))
  write_sav(df, file.path("output/data", paste0(name, ".sav")))
}
export(w01, "db_proc_fs_w01")
export(w02, "db_proc_fs_w02")

message("Ola 1: ", nrow(w01), " | Ola 2: ", nrow(w02))
