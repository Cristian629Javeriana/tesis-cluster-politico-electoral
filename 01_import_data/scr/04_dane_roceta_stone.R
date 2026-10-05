rm(list=ls())
source("00_packages.R")
dir.create("01_import_data/output/04_dane_roceta_stone", recursive = TRUE, showWarnings = FALSE)

# setup
#--------------------#
# Importar
#--------------------#
dane = import("01_import_data/input/catalogos/dane_antiguo_nuevo.csv")
dane = dane |>
       select(cod2, dane)


#--------------------#
# exportar
#--------------------#
export(dane, "01_import_data/output/04_dane_roceta_stone/dane.rds")
