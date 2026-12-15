# =============================================================================
# 00-ids.R
# Crea un identificador anónimo común para el Estudio 3 (panel) y la
# encuesta factorial.
#
# Las bases originales de Qualtrics traen la variable `ticket`, que entrega
# Netquest. Su primer bloque (antes del primer "_") es el identificador
# del panelista en Netquest y se mantiene entre encuestas. Este script lo
# reemplaza por un número correlativo (`id`), para que las bases procesadas
# no contengan el identificador de Netquest.
#
# La tabla de correspondencia queda en input/data/private/, carpeta excluida
# de git. NO subirla al repositorio.
# =============================================================================

library(haven)
library(dplyr)

rm(list = ls())

orig <- "input/data/original"

files <- c(
  e3_w01 = file.path(orig, "estudio3", "Estudio_3_ola1.sav"),
  e3_w02 = file.path(orig, "estudio3", "Estudio_3_ola2.sav"),
  e3_w03 = file.path(orig, "estudio3", "Estudio_3_ola3.sav"),
  fs_w01 = file.path(orig, "factorial", "factorial_ola1.sav"),
  fs_w02 = file.path(orig, "factorial", "factorial_ola2.sav")
)

# Primer bloque del ticket = identificador del panelista en Netquest
panelist_id <- function(ticket) {
  ticket <- as.character(ticket)
  ok <- grepl("^[^_]+_[^_]+_[^_]+_[^_]+$", ticket)
  out <- sub("_.*$", "", ticket)
  out[!ok] <- NA_character_
  # "kysul3gr7hfixvdx" aparece una vez por ola: es un caso de prueba
  out[out == "kysul3gr7hfixvdx"] <- NA_character_
  out
}

tickets <- lapply(names(files), function(k) {
  d <- read_sav(files[[k]], col_select = c("ticket", "StartDate"))
  tibble(fuente = k,
         panelist = panelist_id(d$ticket),
         StartDate = as.POSIXct(d$StartDate))
}) %>% bind_rows() %>% filter(!is.na(panelist))

# El id se asigna según la fecha de la primera participación, de modo que
# la numeración es reproducible
crosswalk <- tickets %>%
  group_by(panelist) %>%
  summarise(primera = min(StartDate, na.rm = TRUE), .groups = "drop") %>%
  arrange(primera, panelist) %>%
  mutate(id = row_number()) %>%
  select(panelist, id)

dir.create("input/data/private", showWarnings = FALSE, recursive = TRUE)
saveRDS(crosswalk, "input/data/private/crosswalk_ids.rds")

message("Identificadores creados: ", nrow(crosswalk))
