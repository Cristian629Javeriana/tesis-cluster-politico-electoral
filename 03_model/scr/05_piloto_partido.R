rm(list=ls())
source("00_packages.R")
#============================#
# 03_model/scr/05_piloto_partido.R
#============================#

#============================#
# setup
#============================#
salida <- "03_model/output/05_piloto_partido"
carpeta_graficas <- file.path(salida, "graficas")
carpeta_cache <- file.path(salida, "cache")
unlink(salida, recursive = TRUE)
dir.create(carpeta_graficas, recursive = TRUE, showWarnings = FALSE)
dir.create(carpeta_cache, recursive = TRUE, showWarnings = FALSE)
source("00_funciones_correcciones.R")

#============================#
# import data
#============================#
cargar_modelos()
cargar_caribe_sf()
partidos <- readxl::read_excel("01_import_data/input/catalogos/Partidos_Electorales.xlsx") |>
  dplyr::transmute(codigo_partido = as.character(codigo_partido), nombre_partido)
if (anyDuplicated(partidos$codigo_partido) > 0) stop("El catálogo de partidos tiene códigos duplicados")

#============================#
# process data
#============================#
res_caribe <- env_terr$resultados_regionales[["caribe"]]
referencia_caribe <- tibble::tibble(id = res_caribe$km_df$primer_apellido, cluster = as.integer(res_caribe$km_obj$cluster))
senado_caribe <- env_sen$resultados_senado$Caribe
base_caribe <- en_cache("base_caribe", env_terr$base_total |>
  dplyr::filter(region == "caribe") |>
  dplyr::select(dplyr::all_of(columnas_base)) |>
  consolidar_personas())
ganadores_caribe <- en_cache("ganadores_caribe", ganadores_persona(base_caribe))

#============================#
# run
#============================#
partidos_modelo <- ganadores_caribe |>
  dplyr::filter(!is.na(codigo_partido)) |>
  dplyr::group_by(codigo_partido) |>
  dplyr::summarise(n_victorias = dplyr::n(), n_tipos_cargo = dplyr::n_distinct(tipo_cargo), cargos = paste(sort(unique(tipo_cargo)), collapse = " + "), .groups = "drop") |>
  dplyr::filter(n_tipos_cargo >= 2)
datos_partidos <- base_caribe |>
  dplyr::filter(votos > 0, codigo_partido %in% partidos_modelo$codigo_partido) |>
  filtrar_territorio_ganado(ganadores_caribe, "codigo_partido") |>
  dplyr::group_by(id = codigo_partido, fecha_eleccion, tipo_cargo, cod_dpto, cod_mpio) |>
  dplyr::summarise(votos = sum(votos, na.rm = TRUE), votos_total_mpio = dplyr::first(votos_total_mpio), .groups = "drop") |>
  dplyr::mutate(prop_votacion = votos / votos_total_mpio)
modelo_partidos <- modelar_matriz(construir_matriz(datos_partidos, "id"), 2:8, k_piloto_partidos)
etiquetas_partidos <- tibble::tibble(id = rownames(modelo_partidos$mat)) |>
  dplyr::left_join(partidos, by = c("id" = "codigo_partido")) |>
  dplyr::transmute(id, etiqueta = dplyr::coalesce(nombre_partido, paste("Código", id)))
piloto_partidos <- resumir_piloto(modelo_partidos, datos_partidos, etiquetas_partidos, estabilidad_bootstrap(modelo_partidos))
exportar(ganadores_caribe |>
  dplyr::group_by(tipo_cargo) |>
  dplyr::summarise(victorias = dplyr::n(), pct_con_codigo_partido = round(100 * mean(!is.na(codigo_partido)), 1), .groups = "drop"), "01_partido_cobertura_codigo")
exportar(modelo_partidos$tabla_k, "02_partido_tabla_k")
exportar(piloto_partidos$miembros |> dplyr::left_join(partidos_modelo |> dplyr::rename(id = codigo_partido), by = "id"), "03_partido_miembros")
exportar(piloto_partidos$clusters, "04_partido_clusters")
mapa_cluster_dominante(datos_partidos, modelo_partidos$asignacion, "Piloto por partido, región Caribe", "mapa_piloto_partidos_caribe.png")

unlink(carpeta_cache, recursive = TRUE)
message("Resultados en ", salida)
