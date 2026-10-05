rm(list=ls())
source("00_packages.R")
dir.create("02_prepare_data/output/05_camara", recursive = TRUE, showWarnings = FALSE)

# setup
#--------------------#
# Importar
#--------------------#
data = import("01_import_data/output/01_importar_data/camara.rds", setclass = "data.table")
n_antes_limpieza <- nrow(data)
mpio = import("01_import_data/input/geografia/db_sf_mpio.rds") |>
       select(-c(geometry, cod_reg, nom_reg))

#--------------------#
# Prepare data
#--------------------#

# Removiendo columna
data[, `_file` := NULL]

# Quitando apellidos irelevantes
data = data[primer_apellido %no% c("VOTOS EN BLANCO", "VOTOS NULOS", "VOTOS EN BLANCO INDIGENAS", "TARJETAS NO MARCADAS", "LISTAS NO INSCRITAS", "OTROS",
                                   "VOTOS EN BLANCO AFRODESCENDIENTES", "VOTOS EN BLANCO NEGRITUDES", "VOTOS NO MARCADOS", "OTROS NO INSCRITOS")]
a = tabyl(data$primer_apellido)
a$`data$primer_apellido`[str_detect(string = tolower(a$`data$primer_apellido`), pattern = "otros")]


# Removiendo observaciones sin caracteres por na
cols = names(data)
data[, cols] <- data[, map(.x = .SD, .f =  function(x){case_when(x == "" ~ NA,
                                                                 .default = x)}, .progress = T),
                     .SDcols=cols]

## a los formatos que no tengamos fecha impoderemos el dia con mayor observaciones
data[, fecha_eleccion := case_when(str_detect(string = fecha_eleccion, pattern = "feb\\-") ~ str_replace(string = fecha_eleccion, pattern = "feb\\-" , replacement = "02\\-"),
                                   str_detect(string = fecha_eleccion, pattern = "mar\\-") ~ str_replace(string = fecha_eleccion, pattern = "mar\\-" , replacement = "03\\-"),
                                   str_detect(string = fecha_eleccion, pattern = "abr\\-") ~ str_replace(string = fecha_eleccion, pattern = "abr\\-" , replacement = "04\\-"),
                                   str_detect(string = fecha_eleccion, pattern = "may\\-") ~ str_replace(string = fecha_eleccion, pattern = "may\\-" , replacement = "05\\-"),
                                   str_detect(string = fecha_eleccion, pattern = "oct\\-") ~ str_replace(string = fecha_eleccion, pattern = "oct\\-" , replacement = "10\\-"),
                                   .default = fecha_eleccion)]

data[, fecha_eleccion := case_when(fecha_eleccion == "17-mar" ~ "03-17",
                                   fecha_eleccion == "Marzo 12" ~ "03-12",
                                   .default = fecha_eleccion)]

data[, fecha_eleccion := paste0(ano,"-",fecha_eleccion) |>
  as.Date()]
data[, ano := NULL]
data = data[!is.na(fecha_eleccion)]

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

copy_data = copy(data)

# Separando apellidos compuestos
copy_data$primer_apellido[str_detect(string = copy_data$primer_apellido, pattern = " ")] |>
  unique()
p = "^DE DEL |^DE LA |^DE LOS |^DE LAS |^DE |^DEL |^Y | A$| DE LA$|^D |^LA "
copy_data[, primer_apellido_compuesto := str_extract(string = primer_apellido, pattern = p)]
copy_data[, primer_apellido := str_remove(string = primer_apellido, pattern = p)]


# Remplazando observaciones con  2 caracters o menos por na
copy_data$primer_apellido[str_length(copy_data$primer_apellido)<=3] |>
  unique()
copy_data[,primer_apellido := ifelse(test = str_length(primer_apellido)<=2, yes = NA, no = primer_apellido)]

# organizando columnas
copy_data = copy_data |>
            relocate(primer_apellido_compuesto, .before = primer_apellido)

# si columna de primer_apellido no tiene observacion se retira el apellido compuesto
copy_data[, primer_apellido_compuesto := ifelse(test = is.na(primer_apellido), yes = NA, no = primer_apellido_compuesto)]


#-----------------------------#
#--- Limpiando segundo apellido

# Separando apellidos compuestos
copy_data$segundo_apellido[str_detect(string = copy_data$segundo_apellido, pattern = " ")] |>
  unique()
p = "^DE DEL |^DE LA |^DE LOS |^DE LAS |^DE |^DEL |^Y | A$|^D |^O |^M | Z$| G$| "
copy_data[, segundo_apellido_compuesto := str_extract(string = segundo_apellido, pattern = p)]
copy_data[, segundo_apellido := str_remove(string = segundo_apellido, pattern = p)]

# Remplazando observaciones con  2 caracters o menos por na
copy_data$segundo_apellido[str_length(copy_data$segundo_apellido)<=3] |>
  unique()
copy_data[,segundo_apellido := ifelse(test = str_length(segundo_apellido)<=2, yes = NA, no = segundo_apellido)]

# organizando columnas
copy_data = copy_data |>
            relocate(segundo_apellido_compuesto, .before = segundo_apellido)

# si columna de segundo_apellido no tiene observacion se retira el apellido compuesto
copy_data[, segundo_apellido_compuesto := ifelse(test = is.na(segundo_apellido), yes = NA, no = segundo_apellido_compuesto)]

#-----------------------------#
#--- capturando carreras cerradas & partidos

# rellenando curules
copy_data[, curules := ifelse(test = is.na(curules), yes = 0, no = curules)]

# encontrando si la observacion es un partido
copy_data[, partido := ifelse(test = is.na(primer_apellido) & is.na(segundo_apellido), yes = 1, no = 0)]

# encontrando lista cerrada
copy_data[, by = .(fecha_eleccion, cod_mpio, codigo_partido, codigo_lista)
          ,":=" (n = .N,
                 p = max(votos/sum(votos)))]


copy_data[, lista_cerrada := ifelse((n > 1 & p== 1), yes = 1, no = 0)]
copy_data[, lista_cerrada := ifelse(is.na(lista_cerrada), yes = 0, no = lista_cerrada)]

copy_data[, ":=" (n = NULL,
                  p = NULL)]
#-----------------------------#
#--- unificando nombre de partidos
a = copy_data |>
    filter(partido == 1) |>
    select(codigo_partido, nombres) |>
    distinct_at(.vars = c("codigo_partido"), .keep_all = T)

a$nombres[str_detect(string = a$nombre_partido, "OTRO") & !is.na(a$nombres)]
a = a |>
    mutate(nombres = ifelse(test = str_detect(string = nombres, pattern = "OTRO"), yes = "OTRO", no = nombres)) |>
    rename(nombre_partido = nombres)

copy_data = merge.data.table(x = copy_data , y = a, by = "codigo_partido", all.x = T)

copy_data[, nombre_partido := ifelse(test = is.na(nombre_partido), yes = "SIN IDENTIFICAR", no = nombre_partido)]


data = copy_data
rm(copy_data)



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
export(data, "02_prepare_data/output/05_camara/05_camara.rds")
