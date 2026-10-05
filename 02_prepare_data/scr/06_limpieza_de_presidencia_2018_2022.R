rm(list=ls())
source("00_packages.R")
dir.create("02_prepare_data/output/06_limpieza_de_presidencia_2018_2022", recursive = TRUE, showWarnings = FALSE)

# setup
#--------------------#
# Importar
#--------------------#
dane = import("01_import_data/output/04_dane_roceta_stone/dane.rds", setclass = "data.table")
mpio = import("01_import_data/input/geografia/db_sf_mpio.rds", setclass = "data.table") |>
  select(cod_dpto, cod_mpio, nom_dpto, nom_mpio)
p2018 = import("01_import_data/output/02_importar_datos_vueltas_2018/presidencia_2018.rds", setclass = "data.table")
p2022 = import("01_import_data/output/03_importar_datos_vueltas_2022/presidencia_2022.rds", setclass = "data.table")

n_antes_2018 <- nrow(p2018)
n_antes_2022 <- nrow(p2022)

#--------------------#
# Preparar datos
#--------------------#

#-------------------#
# 2018
# union con datos del dane
p2018[, cod2 := paste0(dep, case_when(str_count(mun) == 1 ~ paste0("00", mun),
                                      str_count(mun) == 2 ~ paste0("0", mun),
                                      .default = as.character(mun)
                                      )) |>
                                        as.numeric()]

p2018 = merge.data.table(x = p2018, y = dane, by = "cod2", all.x = T)

# corrigiendo codigos que no puedieron  pegados
tabyl(p2018$cod2[is.na(p2018$dane)])
p2018[, dane := case_when(cod2 == 50050 ~ 94343,
                          cod2 == 88320 ~ NA, # Consulado exterior
                          cod2 == 88405 ~ NA, # Consulado exterior
                          cod2 == 88415 ~ NA, # Consulado exterior
                          .default = dane)]


p2018 = p2018[!is.na(dane)]
p2018[, ":=" (cod2 = NULL,
              dep = NULL,
              mun = NULL)]

# pegando codigo dane actual
p2018 = merge.data.table(x = p2018, y = mpio, by.x = "dane", by.y = "cod_mpio", all.x = T) |>
        rename(cod_mpio = dane) |>
        relocate(.after = fecha, cod_dpto, cod_mpio, nom_dpto, nom_mpio)

# Removiendo votos en nulos, no marcados, ....
setDT(p2018)
p2018$candidato |>
  tabyl()
p2018 = p2018[candidato %no% c("Blancos", "No Marcados", "Nulos", "PROMOTORES VOTO EN BLANCO", "VOTOS EN BLANCO", "OTOS NO MARCADOS", "VOTOS NULOS", "VOTOS NO MARCADOS")]

# Organizando nombres
p2018[, candidato:= case_when(candidato %in% c("DUQUE", "IVAN DUQUE") ~ "IVAN DUQUE",
                              candidato %in% c("GUSTAVO PETRO", "PETRO") ~ "GUSTAVO PETRO",
                              .default = candidato)]


#-------------------#
# 2022
# union con datos del dane
p2022[, cod2 := paste0(dep, case_when(str_count(mun) == 1 ~ paste0("00", mun),
                                      str_count(mun) == 2 ~ paste0("0", mun),
                                      .default = as.character(mun)
                                      )) |>
                                        as.numeric()]

p2022 = merge.data.table(x = p2022, y = dane, by = "cod2", all.x = T)

# corrigiendo codigos que no puedieron  pegados
tabyl(p2022$cod2[is.na(p2022$dane)])
p2022[, dane := case_when(cod2 == 50050 ~ 94343,
                          cod2 == 88320 ~ NA, # Consulado exterior
                          cod2 == 88405 ~ NA, # Consulado exterior
                          cod2 == 88415 ~ NA, # Consulado exterior
                          .default = dane)]

p2022 = p2022[!is.na(dane)]
p2022[, ":=" (cod2 = NULL,
              dep = NULL,
              mun = NULL,
              depnombre = NULL,
              munnombre = NULL)]

# pegando codigo dane actual
p2022 = merge.data.table(x = p2022, y = mpio, by.x = "dane", by.y = "cod_mpio", all.x = T) |>
        rename(cod_mpio = dane) |>
        relocate(.after = fecha, cod_dpto, cod_mpio, nom_dpto, nom_mpio)


# Removiendo votos en nulos, no marcados, ....
setDT(p2022)
p2022$cannombre |>
  tabyl()
p2022 = p2022[cannombre %no% c("VOTOS NULOS .", "VOTOS NO MARCADOS .", "VOTOS EN BLANCO .")]

cat(
  "PRESIDENCIA 2018 |",
  "Antes:", format(n_antes_2018, big.mark = "."),
  "| Después:", format(nrow(p2018), big.mark = "."),
  "| Eliminados:", format(n_antes_2018 - nrow(p2018), big.mark = "."),
  "| Reducción:", paste0(
    round((n_antes_2018 - nrow(p2018)) / n_antes_2018 * 100, 2), "%"
  ),
  "| Conservados:", paste0(
    round(nrow(p2018) / n_antes_2018 * 100, 2), "%"
  ),
  "\n"
)

cat(
  "PRESIDENCIA 2022 |",
  "Antes:", format(n_antes_2022, big.mark = "."),
  "| Después:", format(nrow(p2022), big.mark = "."),
  "| Eliminados:", format(n_antes_2022 - nrow(p2022), big.mark = "."),
  "| Reducción:", paste0(
    round((n_antes_2022 - nrow(p2022)) / n_antes_2022 * 100, 2), "%"
  ),
  "| Conservados:", paste0(
    round(nrow(p2022) / n_antes_2022 * 100, 2), "%"
  ),
  "\n"
)


#--------------------#
# Export
#--------------------#
export(x = p2018, "02_prepare_data/output/06_limpieza_de_presidencia_2018_2022/06_presidencia_2018.rds")
export(x = p2022, "02_prepare_data/output/06_limpieza_de_presidencia_2018_2022/06_presidencia_2022.rds")
