rm(list=ls())
source("00_packages.R")
dir.create("01_import_data/output/02_importar_datos_vueltas_2018", recursive = TRUE, showWarnings = FALSE)

# setup
#--------------------#
# Importar
#--------------------#


# vueltas
v1 = import("01_import_data/input/presidencia_2018/MMV_NACIONAL_PRESIDENTE_2018_1v.xlsx", sheet = "MMV ESCRUTINIO FINAL")
v2 = import("01_import_data/input/presidencia_2018/MMV_NACIONAL_PRESIDENTE_2018_2v.xlsx")

#--------------------#
# Preparar datos
#--------------------#
# Cambiar nombres
v2 = v2 |>
          rename(PSTO = PUESTO,
                 CODCAN = CAN)

# selecionar variables que esten en ambas bases de datos
v1 = v1 |>
          select(names(v2))

# agregar dia
v1 = v1 |>
          mutate(fecha = as.Date("2018-05-27"))

v2 = v2 |>
          mutate(fecha = as.Date("2018-06-17"))

# combinar
data = bind_rows(v1, v2) |>
       relocate(.before = everything(), fecha) |>
       clean_names()

#--------------------#
# export
#--------------------#
export(x = data, file = "01_import_data/output/02_importar_datos_vueltas_2018/presidencia_2018.rds")
