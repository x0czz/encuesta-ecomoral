# =============================================================================
# e3-01-proc-data.R
# Estudio 3: panel online de 3 olas (Netquest, nov. 2019 - mar. 2020)
#
# Para cada ola:
#   1. Importa la base original exportada desde Qualtrics.
#   2. Reemplaza el ticket de Netquest por el id anónimo (ver 00-ids.R).
#   3. Conserva solo los casos que aceptaron participar y completaron la
#      encuesta. Si un panelista respondió más de una vez, conserva su
#      primera respuesta completa.
#   4. Elimina datos personales y metadatos de Qualtrics (IP, ubicación,
#      correo, ticket, ResponseId, variables de cuotas).
#   5. Crea variables de diseño: versión de la escala de meritocracia
#      (ola 1) y grupo experimental (ola 2).
#   6. Exporta en .RData, .dta y .sav a output/data/.
#
# Requiere haber corrido antes processing/00-ids.R
# =============================================================================

library(haven)
library(dplyr)
library(labelled)

rm(list = ls())

orig      <- "input/data/original/estudio3"
crosswalk <- readRDS("input/data/private/crosswalk_ids.rds")

# Variables que se eliminan en todas las olas --------------------------------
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

# Paso común a las tres olas ---------------------------------------------------
# accept: variable de consentimiento (NULL si la ola no la tiene)
# last:   última pregunta del cuestionario; se usa para definir "completa"
proc_wave <- function(file, accept = NULL, last) {
  df <- read_sav(file)
  df$panelist <- panelist_id(df$ticket)

  ok_accept <- if (is.null(accept)) TRUE else df[[accept]] %in% 1
  df <- df %>%
    filter(ok_accept, Finished == 1, !is.na(.data[[last]]), !is.na(panelist)) %>%
    arrange(StartDate) %>%
    distinct(panelist, .keep_all = TRUE) %>%            # primera respuesta completa
    left_join(crosswalk, by = "panelist") %>%
    select(id, everything(), -panelist, -any_of(drop_vars))

  if (!is.null(accept)) df <- rename(df, consentimiento = all_of(accept))
  df
}

# Ola 1: línea base ------------------------------------------------------------
w01 <- proc_wave(file.path(orig, "Estudio_3_ola1.sav"), accept = "Intro", last = "edcep")

# Versión de la escala de meritocracia asignada al azar (bloques v01, v02, v03)
fl_merit <- grep("^FL_21_DO_merit_perc_pref_julio19v0[1-3]$", names(w01), value = TRUE)
w01$version_merit <- NA_integer_
for (v in fl_merit) w01$version_merit[!is.na(w01[[v]])] <- as.integer(sub(".*v0", "", v))
# Qualtrics repite el nombre merit_perc_scale en las tres versiones (.0 y .1);
# se renombran con el número de versión
w01 <- rename(w01,
              merit_perc_scale_v01 = merit_perc_scale,
              merit_perc_scale_v02 = merit_perc_scale.0,
              merit_perc_scale_v03 = merit_perc_scale.1)

w01$version_merit <- labelled(w01$version_merit,
                              c("Versión 1" = 1, "Versión 2" = 2, "Versión 3" = 3),
                              label = "Versión de la escala de meritocracia (asignación aleatoria)")

# Ola 2: experimento de información --------------------------------------------
w02 <- proc_wave(file.path(orig, "Estudio_3_ola2.sav"), accept = "Intro", last = "comuna")

w02$tratamiento <- case_when(
  !is.na(w02$FL_6_DO_Control)                 ~ 1L,
  !is.na(w02$FL_6_DO_Tratamiento)             ~ 2L,
  !is.na(w02$FL_6_DO_Tratamiento_desigualdad) ~ 3L
)
w02$tratamiento <- labelled(w02$tratamiento,
                            c("Control (cigarrillos)" = 1, "Pobreza" = 2, "Desigualdad" = 3),
                            label = "Grupo experimental (asignación aleatoria)")

# Ola 3: seguimiento -------------------------------------------------------------
w03 <- proc_wave(file.path(orig, "Estudio_3_ola3.sav"), accept = NULL, last = "nacion")

# Quitar variables de flujo y cuotas de Qualtrics (ya resumidas arriba) ---------
clean_qualtrics <- function(df) select(df, -starts_with("FL_"), -starts_with("Q_"))
w01 <- clean_qualtrics(w01)
w02 <- clean_qualtrics(w02)
w03 <- clean_qualtrics(w03)

# Etiqueta del id
var_label(w01$id) <- var_label(w02$id) <- var_label(w03$id) <- "Identificador anónimo del encuestado"

# Exportar ---------------------------------------------------------------------
dir.create("output/data", showWarnings = FALSE, recursive = TRUE)
export <- function(df, name) {
  names(df) <- gsub(".", "_", names(df), fixed = TRUE)   # Stata no acepta "."
  assign(name, df)
  save(list = name, file = file.path("output/data", paste0(name, ".RData")))
  write_dta(df, file.path("output/data", paste0(name, ".dta")))
  write_sav(df, file.path("output/data", paste0(name, ".sav")))
}
export(w01, "db_proc_e3_w01")
export(w02, "db_proc_e3_w02")
export(w03, "db_proc_e3_w03")

message("Ola 1: ", nrow(w01), " | Ola 2: ", nrow(w02), " | Ola 3: ", nrow(w03))
