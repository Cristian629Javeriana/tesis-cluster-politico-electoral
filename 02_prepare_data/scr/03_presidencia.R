rm(list=ls())
source("00_packages.R")
dir.create("02_prepare_data/output/03_presidencia", recursive = TRUE, showWarnings = FALSE)

# setup
#--------------------#
# Importar
#--------------------#
data = import("01_import_data/output/01_importar_data/presidencia.rds", setclass = "data.table")
n_antes_limpieza <- nrow(data)
mpio = import("01_import_data/input/geografia/db_sf_mpio.rds") |>
       select(-c(geometry, cod_reg, nom_reg))

#--------------------#
# Prepare data
#--------------------#

# Removiendo columna
data[, `_file` := NULL]

# Quitando apellidos irelevantes
data = data[primer_apellido %no% c("VOTOS EN BLANCO", "VOTOS NULOS", "TARJETAS NO MARCADAS", "LISTAS NO INSCRITAS", "OTROS")]
a = tabyl(data$primer_apellido)
a$`data$primer_apellido`[str_detect(string = tolower(a$`data$primer_apellido`), pattern = "otros")]


# Removiendo observaciones sin caracteres por na
cols = names(data)
data[, cols] <- data[, map(.x = .SD, .f =  function(x){case_when(x == "" ~ NA,
                                                                 .default = x)}, .progress = T),
                     .SDcols=cols]

## a los formatos que no tengamos fecha impoderemos el dia con mayor observaciones
data[, fecha_eleccion := case_when(str_detect(string = fecha_eleccion, pattern = "feb") ~ str_replace(string = fecha_eleccion, pattern = "feb" , replacement = "02"),
                                   str_detect(string = fecha_eleccion, pattern = "mar") ~ str_replace(string = fecha_eleccion, pattern = "mar" , replacement = "03"),
                                   str_detect(string = fecha_eleccion, pattern = "abr") ~ str_replace(string = fecha_eleccion, pattern = "abr" , replacement = "04"),
                                   str_detect(string = fecha_eleccion, pattern = "may") ~ str_replace(string = fecha_eleccion, pattern = "may" , replacement = "05"),
                                   str_detect(string = fecha_eleccion, pattern = "jun") ~ str_replace(string = fecha_eleccion, pattern = "jun" , replacement = "06"),
                                   .default = fecha_eleccion)]

data[, fecha_eleccion := paste0(ano,"-",fecha_eleccion) |>
  as.Date()]
data[, ano := NULL]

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
#--- Limpiando segundo apellido

# Separando apellidos compuestos
data$segundo_apellido[str_detect(string = data$segundo_apellido, pattern = " ")] |>
  unique()
data[, segundo_apellido_compuesto := str_extract(string = segundo_apellido, pattern = "^DE ")]
data[, segundo_apellido := str_remove(string = segundo_apellido, pattern = "^DE ")]

# Remplazando observaciones con  2 caracters o menos por na
data$segundo_apellido[str_length(data$segundo_apellido)<=3] |>
  unique()
data[,segundo_apellido := ifelse(test = str_length(segundo_apellido)<=2, yes = NA, no = segundo_apellido)]

# organizando columnas
data = data |>
       relocate(segundo_apellido_compuesto, .before = segundo_apellido)

# si columna de segundo_apellido no tiene observacion se retira el apellido compuesto
data[, segundo_apellido_compuesto := ifelse(test = is.na(segundo_apellido), yes = NA, no = segundo_apellido_compuesto)]


cat(
  "Datos antes de la limpieza:", format(n_antes_limpieza, big.mark = "."),
  "| Datos después de la limpieza:", format(nrow(data), big.mark = "."),
  "| Datos eliminados:", format(n_antes_limpieza - nrow(data), big.mark = "."),
  "| Reducción:", paste0(
    round((n_antes_limpieza - nrow(data)) / n_antes_limpieza * 100, 2),
    "%"
  ),
  "| Datos conservados:", paste0(
    round(nrow(data) / n_antes_limpieza * 100, 2),
    "%"
  ),
  "\n"
)

#--------------------#
# Export
#--------------------#
export(data, "02_prepare_data/output/03_presidencia/03_presidencia.rds")
