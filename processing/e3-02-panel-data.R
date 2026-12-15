# =============================================================================
# e3-02-panel-data.R
# Estudio 3: une las tres olas en formato ancho y largo.
#
#   - Ancho: una fila por encuestado; todas las variables de cada ola con
#     sufijo _w01, _w02, _w03. Incluye a todos los que completaron la ola 1.
#   - Largo: una fila por encuestado y ola; solo variables armonizadas
#     (medidas con el mismo texto en más de una ola).
#
# Advertencias de armonización (ver capítulo "Bases de datos"):
#   * get_ah_1, get_ah_3 y get_ah_5 tienen el MISMO nombre pero DISTINTO ítem
#     en la ola 1 y en las olas 2 y 3. En la base larga solo se incluyen las
#     olas 2 y 3 para estos ítems; en la ola 1 se renombran como get_ah_w1_*.
#   * La escala de meritocracia de la ola 1 tuvo 3 versiones aleatorias
#     (meritv01, meritv02, meritv03) con los mismos ítems; se combinan en un
#     solo set merit_*.
#   * La comuna tiene códigos distintos en la ola 1 y en las olas 2 y 3; en
#     la base larga se guarda como texto.
#   * El salario justo se llama sal_just_1/2 en la ola 1 y Q190_1/Q190_3 en
#     la ola 3.
#
# Requiere haber corrido antes processing/e3-01-proc-data.R
# =============================================================================

library(haven)
library(dplyr)
library(tidyr)
library(labelled)

rm(list = ls())

load("output/data/db_proc_e3_w01.RData")
load("output/data/db_proc_e3_w02.RData")
load("output/data/db_proc_e3_w03.RData")

w01 <- db_proc_e3_w01
w02 <- db_proc_e3_w02
w03 <- db_proc_e3_w03

# Ola 1: ítems get_ah distintos a los de las olas 2 y 3 ------------------------
w01 <- rename_with(w01, ~ sub("^get_ah_", "get_ah_w1_", .x), starts_with("get_ah_"))

# Ola 1: combinar las tres versiones de la escala de meritocracia -------------
items <- c("perc_effort", "perc_talent", "perc_wpart", "perc_netw",
           "pref_effort", "pref_talent", "pref_wpart", "pref_netw")
for (it in items) {
  v <- paste0("meritv0", 1:3, "_", it)
  w01[[paste0("merit_", it)]] <- coalesce(!!!lapply(v, function(x) zap_labels(w01[[x]])))
  val_labels(w01[[paste0("merit_", it)]]) <- val_labels(w01[[v[3]]])
  var_label(w01[[paste0("merit_", it)]])  <- var_label(w01[[v[3]]])
}
# En las olas 2 y 3 todos respondieron la versión 3
for (it in items) {
  w02[[paste0("merit_", it)]] <- w02[[paste0("meritv03_", it)]]
  w03[[paste0("merit_", it)]] <- w03[[paste0("meritv03_", it)]]
}

# Ola 3: nombre del salario justo ----------------------------------------------
w03 <- rename(w03, sal_just_1 = Q190_1, sal_just_2 = Q190_3)

# Base ancha ---------------------------------------------------------------------
suffix <- function(df, s) rename_with(df, ~ paste0(.x, s), -id)

e3_wide <- w01 %>% suffix("_w01") %>%
  left_join(suffix(w02, "_w02"), by = "id") %>%
  left_join(suffix(w03, "_w03"), by = "id")

e3_wide$participa_w02 <- as.integer(e3_wide$id %in% w02$id)
e3_wide$participa_w03 <- as.integer(e3_wide$id %in% w03$id)
var_label(e3_wide$participa_w02) <- "Completó la ola 2 (1 = sí)"
var_label(e3_wide$participa_w03) <- "Completó la ola 3 (1 = sí)"

# Ola 3 incluye 3 casos que no completaron la ola 2; quedan en la base ancha
# con NA en las variables _w02.

# Base larga (variables armonizadas) -------------------------------------------------
harm <- c("sexo", "edad", "comuna",
          paste0("egal_", c(1, 2, 5, 6)),
          paste0("merit_", items),
          "get_ah_estr", "get_ah_1", "get_ah_3", "get_ah_5", "get_ah_indv",
          "ess01_1", "ess02_1", "ess03_1",
          "sal_perc_1", "sal_perc_2", "sal_just_1", "sal_just_2")

# La comuna usa códigos distintos en la ola 1 (lista acotada, códigos 1065+)
# y en las olas 2 y 3 (lista nacional, códigos 1-346): se guarda como texto.
pick <- function(df, ola) {
  df %>%
    select(id, any_of(harm)) %>%
    mutate(ola = ola, .after = id,
           comuna = as.character(as_factor(comuna)))
}
tr <- select(w02, id, tratamiento)

e3_long <- bind_rows(pick(w01, 1L), pick(w02, 2L), pick(w03, 3L)) %>%
  left_join(tr, by = "id") %>%
  arrange(id, ola)

var_label(e3_long$ola) <- "Ola del panel"
var_label(e3_long$tratamiento) <- "Grupo experimental asignado en la ola 2"

# Exportar -----------------------------------------------------------------------
export <- function(df, name) {
  assign(name, df)
  save(list = name, file = file.path("output/data", paste0(name, ".RData")))
  write_dta(df, file.path("output/data", paste0(name, ".dta")))
  write_sav(df, file.path("output/data", paste0(name, ".sav")))
}
export(e3_wide, "ecomoral_e3_wide")
export(e3_long, "ecomoral_e3_long")

message("Ancha: ", nrow(e3_wide), " filas | Larga: ", nrow(e3_long), " filas")
