rm(list=ls())
source("00_packages.R")
dir.create("01_import_data/output/01_importar_data", recursive = TRUE, showWarnings = FALSE)


# setup
#--------------------#
# Importar
#--------------------#

# alcaldia
f = list.files(path = "01_import_data/input/historicos/", recursive = T, full.names = T)
f = f[str_detect(string = f, pattern = "Alcaldia")]

alcaldia = import_list(f, rbind = T, setclass = "data.table", encoding="Latin-1")

# asamblea
f = list.files(path = "01_import_data/input/historicos/", recursive = T, full.names = T)
f = f[str_detect(string = f, pattern = "Asamblea")]

asamblea = import_list(f, rbind = T, setclass = "data.table", encoding = "Latin-1")


# camara
f = list.files(path = "01_import_data/input/historicos/", recursive = T, full.names = T)
f = f[str_detect(string = f, pattern = "Camara")]

camara = import_list(f, rbind = T, setclass = "data.table", encoding="Latin-1")

# consejo
f = list.files(path = "01_import_data/input/historicos/", recursive = T, full.names = T)
f = f[str_detect(string = f, pattern = "Conce")]

consejo = import_list(f, rbind = T, setclass = "data.table", encoding="Latin-1")


# gobernacion
f = list.files(path = "01_import_data/input/historicos/", recursive = T, full.names = T)
f = f[str_detect(string = f, pattern = "Goberna")]

gobernacion = import_list(f, rbind = T, setclass = "data.table", encoding="Latin-1")

# Presidencia
f = list.files(path = "01_import_data/input/historicos/", recursive = T, full.names = T)
f = f[str_detect(string = f, pattern = "Presiden")]

presidencia = import_list(f, rbind = T, setclass = "data.table", encoding="Latin-1")


# Senado
f = list.files(path = "01_import_data/input/historicos/", recursive = T, full.names = T)
f = f[str_detect(string = f, pattern = "Senado")]

senado = import_list(f, rbind = T, setclass = "data.table", encoding="Latin-1")


#--------------------#
# exportar
#--------------------#
export(x = alcaldia, "01_import_data/output/01_importar_data/alcaldia.rds")
export(x = asamblea, "01_import_data/output/01_importar_data/asamblea.rds")
export(x = camara, "01_import_data/output/01_importar_data/camara.rds")
export(x = consejo, "01_import_data/output/01_importar_data/consejo.rds")
export(x = gobernacion, "01_import_data/output/01_importar_data/gobernacion.rds")
export(x = presidencia, "01_import_data/output/01_importar_data/presidencia.rds")
export(x = senado, "01_import_data/output/01_importar_data/senado.rds")
