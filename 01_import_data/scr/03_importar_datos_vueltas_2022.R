rm(list=ls())
source("00_packages.R")
dir.create("01_import_data/output/03_importar_datos_vueltas_2022", recursive = TRUE, showWarnings = FALSE)

# setup
#--------------------#
# Importar
#--------------------#


# vueltas
v1 = import("01_import_data/input/presidencia_2022/MMV_NACIONAL_PRESIDENTE_2022_1v.csv", encoding="Latin-1")
v2 = import("01_import_data/input/presidencia_2022/MMV_NACIONAL_PRESIDENTE_2022_2v.csv", encoding="Latin-1")


#--------------------#
# Preparar datos
#--------------------#
# agregar dia
v1 = v1 |>
          mutate(fecha = as.Date("2022-05-29"))

v2 = v2 |>
     mutate(fecha = as.Date("2022-06-19"))

# combinar
data = bind_rows(v1, v2) |>
       relocate(.before = everything(), fecha) |>
       clean_names()

#--------------------#
# export
#--------------------#
export(x = data, file = "01_import_data/output/03_importar_datos_vueltas_2022/presidencia_2022.rds")
