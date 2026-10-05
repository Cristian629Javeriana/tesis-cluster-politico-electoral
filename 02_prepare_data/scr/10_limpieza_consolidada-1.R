rm(list=ls())
source("00_packages.R")
dir.create("02_prepare_data/output/10_limpieza_consolidada", recursive=TRUE, showWarnings=FALSE)

#============================#
# setup
#============================#
salida <- "02_prepare_data/output/10_limpieza_consolidada"
if (file.exists(file.path(salida, "trazabilidad.csv"))) file.remove(file.path(salida, "trazabilidad.csv"))
columnas_estandar <- c("id_electoral", "tipo_eleccion", "fecha_eleccion", "cod_dpto", "nom_dpto", "cod_mpio", "nom_mpio", "codigo_partido", "primer_apellido", "segundo_apellido", "nombres", "votos", "curules", "tipo_cargo")
candidatos_excluir <- c("", "NULO", "NULOS", "VOTO NULO", "VOTOS NULOS", "EN BLANCO", "VOTO EN BLANCO", "VOTOS EN BLANCO", "NO MARCADO", "NO MARCADOS", "VOTO NO MARCADO", "VOTOS NO MARCADOS", "TARJETA NO MARCADA", "TARJETAS NO MARCADAS", "PROMOTORES VOTO EN BLANCO", "LISTAS NO INSCRITAS", "OTROS")

limpiar_texto <- function(x) {
  original <- as.character(x)
  valores <- unique(original)
  limpios <- stringi::stri_trans_general(valores, "Latin-ASCII") |>
    stringr::str_to_upper() |>
    stringr::str_squish()
  limpios[match(original, valores)]
}

extraer_primer_apellido <- function(x) {
  x <- limpiar_texto(x)
  vapply(strsplit(x, "\\s+"), function(partes) {
    partes <- partes[!is.na(partes) & partes != ""]
    n <- length(partes)
    if (n == 0) return(NA_character_)
    if (n <= 2) return(partes[n])
    partes[n-1]
  }, character(1))
}

normalizar_apellido <- function(x) {
  x <- limpiar_texto(x)
  # CORRECCION 3a: apellidos compuestos con la misma grafia en todas las fuentes
  # (p. ej. Senado 2018 traia DIAZ GRANADOS y Camara/asamblea DIAZGRANADOS)
  x <- dplyr::case_when(
    x == "DIAZ GRANADOS" ~ "DIAZGRANADOS",
    x == "GARCIA HERREROS" ~ "GARCIAHERREROS",
    x == "SAN JUAN" ~ "SANJUAN",
    x == "DE LUQUE" ~ "DELUQUE",
    TRUE ~ x
  )
  # CORRECCION 3b: particulas iniciales (DE, DEL, DE LA, DE LAS, DE LOS). La asamblea historica
  # conserva "DE LA ESPRIELLA", mientras alcaldia, gobernacion, Camara, Senado y 2023 registran
  # "ESPRIELLA"; se deja el nucleo del apellido para que el mismo apellido no quede partido.
  x <- stringr::str_replace(x, "^(DE LAS|DE LOS|DE LA|DEL|DE)\\s+(?=\\S)", "")
  dplyr::case_when(x == "GUSTAVO" ~ "PETRO", x == "RODOLFO" ~ "HERNANDEZ", x == "INGRID" ~ "BETANCOURT", x == "FEDERICO" ~ "GUTIERREZ", x == "SERGIO" ~ "FAJARDO", x == "BETANCOUR" ~ "BETANCOURT", TRUE ~ x)
}

parsear_fecha <- function(x, ano=NA_integer_) {
  if (inherits(x, "Date")) return(x)
  texto <- as.character(x)
  meses <- c(ene="01", feb="02", mar="03", abr="04", may="05", jun="06", jul="07", ago="08", sep="09", oct="10", nov="11", dic="12")
  texto <- stringi::stri_trans_general(tolower(texto), "Latin-ASCII")
  texto <- sub("^marzo 12$", "mar-12", texto)
  fecha_directa <- suppressWarnings(as.Date(texto, format="%Y-%m-%d"))
  piezas <- strsplit(texto, "-", fixed=TRUE)
  fecha_historica <- vapply(seq_along(piezas), function(i) {
    p <- piezas[[i]]
    if (length(p) < 2 || is.na(ano[i])) return(NA_character_)
    mes <- if (p[1] %in% names(meses)) meses[p[1]] else if (p[2] %in% names(meses)) meses[p[2]] else NA_character_
    dia <- if (p[1] %in% names(meses)) p[2] else p[1]
    if (is.na(mes)) return(NA_character_)
    sprintf("%04d-%02d-%02d", as.integer(ano[i]), as.integer(mes), as.integer(dia))
  }, character(1))
  dplyr::coalesce(fecha_directa, suppressWarnings(as.Date(fecha_historica)))
}

asignar_region <- function(cod_dpto) {
  dplyr::case_when(
    cod_dpto %in% c(8, 13, 20, 23, 44, 47, 70, 88) ~ "caribe",
    cod_dpto %in% c(5, 17, 63, 66) ~ "antioquia_eje_cafetero",
    cod_dpto %in% c(11, 15, 25, 41, 54, 68, 73) ~ "andina_centro",
    cod_dpto %in% c(19, 27, 52, 76) ~ "pacifico",
    cod_dpto %in% c(50, 81, 85, 99) ~ "llanos",
    cod_dpto %in% c(18, 86, 91, 94, 95, 97) ~ "amazonia",
    TRUE ~ "otros"
  )
}

resumir_registros <- function(datos) {
  x <- data.table::as.data.table(datos)
  if (!"tipo_cargo" %in% names(x)) x[, tipo_cargo := "sin_definir"]
  if (!"fecha_eleccion" %in% names(x)) x[, fecha_eleccion := as.Date(NA)]
  if (!"votos" %in% names(x)) x[, votos := NA_real_]
  if (!"n_origen" %in% names(x)) x[, n_origen := 1]
  ano_fuente <- if ("ano" %in% names(x)) x$ano else rep(NA_integer_, nrow(x))
  x[, ano := suppressWarnings(as.integer(format(parsear_fecha(fecha_eleccion, ano_fuente), "%Y")))]
  x[, .(filas=.N, registros_origen=sum(n_origen, na.rm=TRUE), votos=sum(as.numeric(votos), na.rm=TRUE)), by=.(tipo_cargo, ano)]
}

registrar_paso <- function(antes, despues, paso, motivo, naturaleza="filtro") {
  entrada <- resumir_registros(antes)
  salida_paso <- resumir_registros(despues)
  registro <- merge(entrada, salida_paso, by=c("tipo_cargo", "ano"), all=TRUE, suffixes=c("_entrada", "_salida"))
  columnas_numericas <- setdiff(names(registro), c("tipo_cargo", "ano"))
  for (columna in columnas_numericas) data.table::set(registro, which(is.na(registro[[columna]])), columna, 0)
  registro[, `:=`(paso=paso, motivo=motivo, naturaleza=naturaleza, diferencia_filas=filas_entrada-filas_salida, script="10_limpieza_consolidada", etapa="02_prepare_data")]
  ruta <- file.path(salida, "trazabilidad.csv")
  data.table::fwrite(registro, ruta, append=file.exists(ruta), bom=!file.exists(ruta))
  if (naturaleza == "agregacion" && any(abs(registro$votos_entrada-registro$votos_salida) > 0.001)) stop("La agregación cambió votos en ", paso)
  invisible(registro)
}

filtrar_con_traza <- function(datos, conservar, paso, motivo) {
  conservar[is.na(conservar)] <- FALSE
  resultado <- datos[conservar, , drop=FALSE]
  registrar_paso(datos, resultado, paso, motivo)
  excluidos <- datos[!conservar, , drop=FALSE]
  excluidos$motivo_exclusion <- motivo
  saveRDS(excluidos, file.path(salida, paste0("excluidos_", paso, ".rds")))
  resultado
}

normalizar_base <- function(datos, cargo, nombre) {
  registrar_paso(datos, datos, paste0(cargo, "_datos_recibidos_", nombre), "Registros recibidos del productor correspondiente", "entrada")
  x <- tibble::as_tibble(datos)
  for (columna in setdiff(columnas_estandar, names(x))) x[[columna]] <- NA
  if (!"n_origen" %in% names(x)) x$n_origen <- 1
  x <- x |>
    dplyr::mutate(
      id_electoral=as.character(id_electoral), tipo_eleccion=as.character(tipo_eleccion), fecha_eleccion=parsear_fecha(fecha_eleccion),
      cod_dpto=suppressWarnings(as.integer(cod_dpto)), nom_dpto=limpiar_texto(nom_dpto), cod_mpio=suppressWarnings(as.integer(cod_mpio)), nom_mpio=limpiar_texto(nom_mpio),
      codigo_partido=as.character(codigo_partido), primer_apellido=normalizar_apellido(primer_apellido), segundo_apellido=limpiar_texto(segundo_apellido), nombres=limpiar_texto(nombres),
      votos=suppressWarnings(as.numeric(votos)), curules=suppressWarnings(as.numeric(curules)), tipo_cargo=cargo, n_origen=suppressWarnings(as.numeric(n_origen))
    ) |>
    dplyr::select(dplyr::all_of(columnas_estandar), n_origen)
  registrar_paso(datos, x, paste0(cargo, "_homologacion_", nombre), "Homologación al contrato de 13 columnas electorales más tipo_cargo", "homologacion")
  x
}

deduplicar_votos <- function(datos, cargo) {
  llaves <- setdiff(columnas_estandar, "votos")
  resultado <- datos |>
    dplyr::group_by(dplyr::across(dplyr::all_of(llaves))) |>
    dplyr::summarise(votos=sum(votos, na.rm=TRUE), n_origen=sum(n_origen, na.rm=TRUE), .groups="drop") |>
    dplyr::select(dplyr::all_of(columnas_estandar), n_origen)
  registrar_paso(datos, resultado, paste0(cargo, "_duplicados"), "Filas que colapsan a la misma candidatura, elección y municipio; se suman votos sin perderlos", "agregacion")
  resultado
}

limpiar_cargo <- function(historica, nueva, cargo) {
  fechas_nuevas <- unique(nueva$fecha_eleccion)
  historica_sin_reemplazo <- historica |>
    dplyr::filter(!(fecha_eleccion %in% fechas_nuevas))
  registrar_paso(historica, historica_sin_reemplazo, paste0(cargo, "_reemplazo_fuente_nueva"), "La fuente nueva sustituye la misma elección y evita doble carga")
  x <- dplyr::bind_rows(historica_sin_reemplazo, nueva)
  registrar_paso(dplyr::bind_rows(historica_sin_reemplazo, nueva), x, paste0(cargo, "_consolidacion"), "Unión de historia y fuente nueva", "union")
  etiqueta <- dplyr::coalesce(x$primer_apellido, x$nombres)
  x <- filtrar_con_traza(x, !is.na(etiqueta) & !etiqueta %in% candidatos_excluir, paste0(cargo, "_categorias_no_candidatura"), "Eliminación de nulos, blancos, no marcados y categorías sin candidatura")
  x <- filtrar_con_traza(x, !is.na(x$primer_apellido) & x$primer_apellido != "", paste0(cargo, "_apellido"), "Sin primer apellido individual utilizable")
  x <- filtrar_con_traza(x, !is.na(x$fecha_eleccion), paste0(cargo, "_fecha"), "Fecha electoral ausente o inválida")
  x <- filtrar_con_traza(x, !is.na(x$cod_mpio) & !is.na(x$cod_dpto), paste0(cargo, "_geografia"), "DIVIPOLA municipal o departamental ausente")
  x <- filtrar_con_traza(x, !is.na(x$votos) & is.finite(x$votos) & x$votos >= 0, paste0(cargo, "_votos"), "Votos ausentes, no numéricos o negativos; se conservan los ceros")
  x <- deduplicar_votos(x, cargo)
  x$region <- asignar_region(x$cod_dpto)
  x
}

#============================#
# import data
#============================#
alcaldia_historica <- rio::import("02_prepare_data/output/01_alcaldia/01_alcaldia.rds") |>
  normalizar_base("alcaldia", "historica")
gobernacion_historica <- rio::import("02_prepare_data/output/02_gobierno/02_gobierno.rds") |>
  normalizar_base("gobernacion", "historica")
presidencia_historica <- rio::import("02_prepare_data/output/03_presidencia/03_presidencia.rds") |>
  normalizar_base("presidencia", "historica")
senado_historica <- rio::import("02_prepare_data/output/04_senado/04_senado.rds") |>
  normalizar_base("senado", "historica")
camara_historica <- rio::import("02_prepare_data/output/05_camara/05_camara.rds") |>
  normalizar_base("camara", "historica")

asamblea_raw <- rio::import("01_import_data/output/01_importar_data/asamblea.rds") |>
  dplyr::mutate(fecha_eleccion=parsear_fecha(fecha_eleccion, ano), cod_dpto=coddpto, nom_dpto=departamento, cod_mpio=codmpio, nom_mpio=municipio) |>
  normalizar_base("asamblea", "historica")

senado_2022 <- rio::import("02_prepare_data/output/07_construccion_2022_senado/senado2022.rds") |>
  normalizar_base("senado", "mmv_2022")
camara_2022 <- rio::import("02_prepare_data/output/08_construccion_2022_camara/camara2022_territorial.rds") |>
  normalizar_base("camara", "mmv_2022")
alcaldia_2023 <- rio::import("02_prepare_data/output/09_analisis_territorial_2023_final_2/alcaldia 2023.rds") |>
  normalizar_base("alcaldia", "mmv_2023")
gobernacion_2023 <- rio::import("02_prepare_data/output/09_analisis_territorial_2023_final_2/gobernacion 2023.rds") |>
  normalizar_base("gobernacion", "mmv_2023")
asamblea_2023 <- rio::import("02_prepare_data/output/09_analisis_territorial_2023_final_2/asamblea 2023.rds") |>
  dplyr::mutate(cod_dpto=coddpto, nom_dpto=departamento, cod_mpio=codmpio, nom_mpio=municipio) |>
  normalizar_base("asamblea", "mmv_2023")

presidencia_2022_raw <- rio::import("02_prepare_data/output/06_limpieza_de_presidencia_2018_2022/06_presidencia_2022.rds")
presidencia_2022 <- presidencia_2022_raw |>
  dplyr::mutate(
    id_electoral=NA_character_, tipo_eleccion="PRESIDENCIA", fecha_eleccion=parsear_fecha(fecha), codigo_partido=as.character(can),
    primer_apellido=extraer_primer_apellido(cannombre), segundo_apellido=NA_character_, nombres=limpiar_texto(cannombre), curules=NA_real_, tipo_cargo="presidencia"
  ) |>
  normalizar_base("presidencia", "mmv_2022")

#============================#
# process data
#============================#
alcaldia <- limpiar_cargo(alcaldia_historica, alcaldia_2023, "alcaldia")
gobernacion <- limpiar_cargo(gobernacion_historica, gobernacion_2023, "gobernacion")
asamblea <- limpiar_cargo(asamblea_raw, asamblea_2023, "asamblea")
camara <- limpiar_cargo(camara_historica, camara_2022, "camara")
senado_diagnostico_listas <- dplyr::bind_rows(senado_historica, senado_2022) |>
  dplyr::mutate(ano=as.integer(format(fecha_eleccion, "%Y"))) |>
  dplyr::group_by(tipo_cargo, ano) |>
  dplyr::summarise(filas=dplyr::n(), con_apellido=sum(!is.na(primer_apellido)), elegidos=sum(curules==1, na.rm=TRUE), elegidos_apellido_cero=sum(curules==1 & !is.na(primer_apellido) & votos==0, na.rm=TRUE), elegidos_apellido_positivos=sum(curules==1 & !is.na(primer_apellido) & votos>0, na.rm=TRUE), votos_sin_apellido=sum(votos[is.na(primer_apellido)], na.rm=TRUE), .groups="drop")
senado <- limpiar_cargo(senado_historica, senado_2022, "senado")

presidencia <- limpiar_cargo(presidencia_historica |> dplyr::filter(!fecha_eleccion %in% unique(presidencia_2022$fecha_eleccion)), presidencia_2022, "presidencia")
presidencia_antes_vuelta <- presidencia
presidencia <- presidencia |>
  dplyr::group_by(ano_vuelta=as.integer(format(fecha_eleccion, "%Y"))) |>
  dplyr::filter(fecha_eleccion == max(fecha_eleccion, na.rm=TRUE)) |>
  dplyr::ungroup() |>
  dplyr::select(-ano_vuelta)
registrar_paso(presidencia_antes_vuelta, presidencia, "presidencia_segunda_vuelta", "Para años con dos vueltas se conserva exclusivamente la fecha final")

territorial <- dplyr::bind_rows(alcaldia, gobernacion, asamblea, camara)

#============================#
# export data
#============================#
for (nombre in c("alcaldia", "gobernacion", "asamblea", "camara", "senado", "presidencia", "territorial")) saveRDS(get(nombre), file.path(salida, paste0(nombre, ".rds")))
data.table::fwrite(senado_diagnostico_listas, file.path(salida, "senado_diagnostico_listas.csv"), bom=TRUE)
esquema <- data.table::data.table(orden=seq_along(columnas_estandar), columna=columnas_estandar)
data.table::fwrite(esquema, file.path(salida, "esquema_estandar.csv"), bom=TRUE)
