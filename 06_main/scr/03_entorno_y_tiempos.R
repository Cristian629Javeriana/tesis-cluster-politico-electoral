rm(list=ls())
source("00_packages.R")
#============================#
# 06_main/scr/03_entorno_y_tiempos.R
#============================#

#============================#
# setup
#============================#
salida <- "06_main/output/03_entorno_y_tiempos"
carpeta_graficas <- file.path(salida, "graficas")
carpeta_cache <- file.path(salida, "cache")
unlink(salida, recursive = TRUE)
dir.create(carpeta_graficas, recursive = TRUE, showWarnings = FALSE)
dir.create(carpeta_cache, recursive = TRUE, showWarnings = FALSE)
source("00_funciones_correcciones.R")

#============================#
# import data
#============================#
rutas_estado <- "06_main/output/02_pipeline_robustez/estado.csv"
if (!file.exists(rutas_estado)) stop("Falta ", rutas_estado)

#============================#
# run
#============================#
consultar_windows <- function(comando) paste(trimws(system2("powershell", c("-NoProfile", "-NonInteractive", "-Command", comando), stdout = TRUE, timeout = 60)), collapse = " ")
entorno <- tibble::tribble(
  ~variable,                ~valor,
  "Versión de R",           R.version.string,
  "Sistema operativo",      paste(Sys.info()[["sysname"]], Sys.info()[["release"]]),
  "Versión de Windows",     consultar_windows("(Get-CimInstance Win32_OperatingSystem).Caption"),
  "Procesador",             consultar_windows("(Get-CimInstance Win32_Processor).Name"),
  "Núcleos físicos",        as.character(parallel::detectCores(logical = FALSE)),
  "Núcleos lógicos",        as.character(parallel::detectCores(logical = TRUE)),
  "Memoria RAM (GB)",       as.character(round(as.numeric(consultar_windows("(Get-CimInstance Win32_ComputerSystem).TotalPhysicalMemory")) / 1024^3, 1)),
  "Hilos de data.table",    as.character(data.table::getDTthreads()),
  "Fecha de esta corrida",  format(Sys.time())
)
exportar(entorno, "01_entorno_computacional")
paquetes <- c("data.table", "dplyr", "tidyr", "purrr", "tibble", "stringr", "stringi", "readxl", "rio", "janitor", "lubridate", "sf", "ggplot2", "ggrepel", "factoextra", "patchwork", "scales", "psych", "cluster", "fpc", "NbClust", "clValid", "dunn.test")
exportar(tibble::tibble(paquete = c("R", paquetes), version = c(paste(R.version$major, R.version$minor, sep = "."), vapply(paquetes, function(p) as.character(utils::packageVersion(p)), character(1)))), "02_versiones_paquetes")
writeLines(utils::capture.output(utils::sessionInfo()), file.path(salida, "03_sessionInfo.txt"))
archivos_input <- list.files("01_import_data/input", recursive = TRUE, full.names = TRUE)
peso_insumos <- tibble::tibble(archivo = archivos_input, bytes = file.size(archivos_input)) |>
  dplyr::mutate(carpeta = sub("^01_import_data/input/([^/]+(/[^/]+)?)/.*$", "\\1", archivo)) |>
  dplyr::group_by(carpeta) |>
  dplyr::summarise(n_archivos = dplyr::n(), megabytes = round(sum(bytes) / 1024^2, 1), .groups = "drop") |>
  dplyr::arrange(dplyr::desc(megabytes))
exportar(dplyr::bind_rows(peso_insumos, tibble::tibble(carpeta = "TOTAL", n_archivos = sum(peso_insumos$n_archivos), megabytes = sum(peso_insumos$megabytes))), "04_peso_insumos")
estado_pipeline <- data.table::fread(rutas_estado) |> dplyr::mutate(fuente = "06_main/02_pipeline_robustez")
tiempos_pipeline <- estado_pipeline |>
  dplyr::mutate(etapa = sub("/.*$", "", script)) |>
  dplyr::group_by(fuente, corrida, etapa) |>
  dplyr::summarise(n_scripts = dplyr::n(), minutos = round(sum(segundos, na.rm = TRUE) / 60, 1), .groups = "drop")
exportar(dplyr::bind_rows(
  tiempos_pipeline,
  tiempos_pipeline |>
    dplyr::group_by(fuente, corrida) |>
    dplyr::summarise(etapa = "TOTAL", n_scripts = sum(n_scripts), minutos = sum(minutos), .groups = "drop")
), "05_tiempos_pipeline_por_etapa")
exportar(estado_pipeline |> dplyr::mutate(minutos = round(segundos / 60, 2)), "06_tiempos_pipeline_por_script")

unlink(carpeta_cache, recursive = TRUE)
message("Resultados en ", salida)
