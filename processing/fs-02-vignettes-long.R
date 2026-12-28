# =============================================================================
# fs-02-vignettes-long.R
# Encuesta factorial: base de viñetas en formato largo.
#
# Una fila por encuestado x ola x viñeta respondida, con:
#   - los atributos de la viñeta (input/factorial-vinetas-atributos.csv)
#   - el impuesto a la renta que la persona cree que se paga (imp_percibido)
#     y el que cree que debería pagarse (imp_justo), en pesos
#   - el grupo experimental asignado en la ola 1
#
# Requiere haber corrido antes processing/fs-01-proc-data.R
# =============================================================================

library(haven)
library(dplyr)
library(tidyr)
library(labelled)

rm(list = ls())

load("output/data/db_proc_fs_w01.RData")
load("output/data/db_proc_fs_w02.RData")

vig_attr <- read.csv("input/factorial-vinetas-atributos.csv",
                     colClasses = c(vig_id = "character"), encoding = "UTF-8")

to_long <- function(df, ola) {
  df %>%
    select(id, deck, matches("^p_[ab]_[0-9]+$")) %>%
    zap_labels() %>%
    pivot_longer(-c(id, deck),
                 names_to = c("pregunta", "vig_id"),
                 names_pattern = "^p_([ab])_([0-9]+)$",
                 values_to = "valor") %>%
    pivot_wider(names_from = pregunta, values_from = valor) %>%
    rename(imp_percibido = a, imp_justo = b) %>%
    filter(!is.na(imp_percibido) | !is.na(imp_justo)) %>%
    mutate(ola = ola, .after = id)
}

fs_long <- bind_rows(to_long(db_proc_fs_w01, 1L), to_long(db_proc_fs_w02, 2L)) %>%
  select(-deck) %>%
  left_join(vig_attr %>% select(-campo_apellido, -campo_edad), by = "vig_id") %>%
  left_join(db_proc_fs_w01 %>% select(id, tratamiento) %>% zap_labels(), by = "id") %>%
  arrange(id, ola, deck, posicion)

var_label(fs_long) <- list(
  id = "Identificador anónimo del encuestado",
  ola = "Ola de la encuesta factorial",
  vig_id = "Código de la viñeta (<deck><posición>)",
  imp_percibido = "Impuesto a la renta que cree que paga la persona descrita (pesos)",
  imp_justo = "Impuesto a la renta que cree que debería pagar la persona descrita (pesos)",
  deck = "Deck de viñetas (1-10)",
  posicion = "Posición de la viñeta dentro del deck (1-12)",
  sexo = "Viñeta: sexo",
  apellido_origen = "Viñeta: origen del apellido",
  edad_tramo = "Viñeta: edad (35, 45 o 55 años, +-2 al azar)",
  dependencia_colegio = "Viñeta: dependencia del colegio",
  educacion = "Viñeta: nivel educacional",
  hijos = "Viñeta: número de hijos",
  educacion_madre = "Viñeta: nivel educacional de la madre",
  sueldo_bruto = "Viñeta: sueldo bruto mensual (pesos)",
  tratamiento = "Grupo experimental de la ola 1 (1 control, 2 pobreza, 3 desigualdad)"
)

export <- function(df, name) {
  assign(name, df)
  save(list = name, file = file.path("output/data", paste0(name, ".RData")))
  write_dta(df, file.path("output/data", paste0(name, ".dta")))
  write_sav(df, file.path("output/data", paste0(name, ".sav")))
}
export(fs_long, "ecomoral_fs_vignettes_long")

message("Viñetas en formato largo: ", nrow(fs_long), " filas")
