rm(list=ls())
source("00_packages.R")
dir.create("02_prepare_data/output/01_alcaldia", recursive = TRUE, showWarnings = FALSE)

# setup
#--------------------#
# Importar
#--------------------#
data = import("01_import_data/output/01_importar_data/alcaldia.rds", setclass = "data.table")
n_antes_limpieza <- nrow(data)
mpio = import("01_import_data/input/geografia/db_sf_mpio.rds") |>
       select(-c(geometry, cod_reg, nom_reg))

#--------------------#
# Prepare data
#--------------------#

# Removiendo columna
data[, `_file` := NULL]

# Quitando apellidos irelevantes
a = tabyl(data$primer_apellido)
data = data[primer_apellido %no% c("RESTO DE VOTACION", "TARJETAS NO MARCADAS", "VOTOS EN BLANCO", "VOTOS NULOS", "")]

# Cambiando a formato de fecha
data[, fecha_eleccion := str_replace(string = fecha_eleccion, pattern = "oct", replacement = "10")]
data[, fecha_eleccion := paste0(ano,"-",fecha_eleccion) |>
  as.Date()]
data[, ano := NULL]

# Removiendo observaciones sin caracteres por na
cols = names(data)
data[, cols] <- data[, map(.x = .SD, .f =  function(x){case_when(x == "" ~ NA,
                                                                 .default = x)}, .progress = T),
                     .SDcols=cols]

#-----------------------------#
#--- limpiando municipios
data[, ":=" (coddpto = NULL,
             departamento = NULL,
             municipio = NULL)]

data = merge.data.table(x = data, y = mpio, by.x = "codmpio", by.y = "cod_mpio", all.x = T)
data = data |>
       rename(cod_mpio = codmpio) |>
       relocate(.after = fecha_eleccion, cod_dpto, cod_mpio, nom_dpto, nom_mpio) |>
       filter(!is.na(cod_dpto))


#-----------------------------#
#--- Limpiando primer apellido

# Remplazando observaciones con  2 caracters o menos en primer apellido por las del segundo apellido
data$primer_apellido[str_length(data$primer_apellido)<=2]
data[,primer_apellido := ifelse(test = str_length(primer_apellido)<=2 | is.na(primer_apellido), yes = segundo_apellido, no = primer_apellido)]

# Separando apellidos compuestos
data$primer_apellido[str_detect(string = data$primer_apellido, pattern = " ")] |>
  unique()
data[, primer_apellido_compuesto := str_extract(string = primer_apellido, pattern = "^DE LA |^DE LAS |^DE LOS |^DEL |^DE |^EL |^LA |^D |^DI |^DA |^LAS ")]
data[, primer_apellido := str_remove(string = primer_apellido, pattern = "^DE LA |^DE LAS |^DE LOS |^DEL |^DE |^EL |^LA |^D |^DI |^DA |^LAS ")]

# Removiendo apellido que tienen menos de 2 letras
data$primer_apellido[str_length(data$primer_apellido)<=2]
data = data[str_length(data$primer_apellido)>2]

# organizando columnas
data = data |>
       relocate(primer_apellido_compuesto, .before = primer_apellido)

#-----------------------------#
#--- Limpiando segundo apellido

# Separando apellidos compuestos
data$segundo_apellido[str_detect(string = data$segundo_apellido, pattern = " ")] |>
  unique()
data[, segundo_apellido_compuesto := str_extract(string = segundo_apellido, pattern = "^DE LA |^DE LAS |^DE LOS |^DEL |^DE |^EL |^LA |^D |^DI |^DA |^LAS ")]
data[, segundo_apellido := str_remove(string = segundo_apellido, pattern = "^DE LA |^DE LAS |^DE LOS |^DEL |^DE |^EL |^LA |^D |^DI |^DA |^LAS |^LOS ")]

# Remplazando observaciones con  2 caracters o menos por na
data$segundo_apellido[str_length(data$segundo_apellido)<=2] |>
  unique()
data[,segundo_apellido := ifelse(test = str_length(segundo_apellido)<=2, yes = NA, no = segundo_apellido)]

# organizando columnas
data = data |>
       relocate(segundo_apellido_compuesto, .before = segundo_apellido)

# si columna de segundo_apellido no tiene observacion se retira el apellido compuesto
data[, segundo_apellido_compuesto := ifelse(test = is.na(segundo_apellido), yes = NA, no = segundo_apellido_compuesto)]


####

data[, segundo_apellido_compuesto := ifelse( test = is.na(segundo_apellido), yes = NA, no = segundo_apellido_compuesto )]

cat("Datos antes de la limpieza:", n_antes_limpieza,
    "\nDatos después de la limpieza:", nrow(data),
    "\nDatos eliminados:", n_antes_limpieza - nrow(data),
    "\nPorcentaje conservado:", round(nrow(data) / n_antes_limpieza * 100, 2), "%\n")


#--------------------#
# Export
#--------------------#
export(data, "02_prepare_data/output/01_alcaldia/01_alcaldia.rds")
