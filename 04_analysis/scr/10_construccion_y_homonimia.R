rm(list=ls())
source("00_packages.R")
#============================#
# 04_analysis/scr/10_construccion_y_homonimia.R
#============================#

#============================#
# setup
#============================#
salida <- "04_analysis/output/10_construccion_y_homonimia"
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

#============================#
# run
#============================#
ganadores_personas_nacional <- obtener_ganadores_nacional()
personas_por_apellido <- ganadores_personas_nacional |>
  dplyr::group_by(primer_apellido) |>
  dplyr::summarise(personas_nacional = dplyr::n_distinct(persona), victorias_nacional = dplyr::n(), .groups = "drop")
personas_por_apellido_region <- ganadores_personas_nacional |>
  dplyr::group_by(primer_apellido, region) |>
  dplyr::summarise(personas_region = dplyr::n_distinct(persona), victorias_region = dplyr::n(), .groups = "drop")
homonimia_territorial <- env_terr$apellidos_clusters_regionales |>
  dplyr::group_by(region) |>
  dplyr::mutate(es_nucleo = n_apellidos_cluster == max(n_apellidos_cluster)) |>
  dplyr::ungroup() |>
  dplyr::left_join(equivalencia_regiones |> dplyr::select(region_modelo, region_datos = region), by = c("region" = "region_modelo")) |>
  dplyr::left_join(personas_por_apellido, by = "primer_apellido") |>
  dplyr::left_join(personas_por_apellido_region, by = c("primer_apellido", "region_datos" = "region")) |>
  dplyr::mutate(personas_region = dplyr::coalesce(personas_region, 0L), categoria = dplyr::case_when(
    personas_region == 0 ~ "0 (solo arrastre de otra región)",
    personas_region == 1 ~ "1 persona",
    personas_region <= 3 ~ "2 a 3 personas",
    personas_region <= 9 ~ "4 a 9 personas",
    TRUE ~ "10 o más personas"
  ))
exportar(homonimia_territorial, "01_homonimia_apellidos_territoriales")
exportar(homonimia_territorial |>
  dplyr::count(region, es_nucleo, categoria) |>
  dplyr::group_by(region, es_nucleo) |>
  dplyr::mutate(pct = round(100 * n / sum(n), 1)) |>
  dplyr::ungroup(), "02_homonimia_resumen")
base_senado_personas <- obtener_base_senado()
exportar(env_sen$apellidos_clusters_senado |>
  dplyr::filter(modelo %in% c("Caribe", "Nacional")) |>
  dplyr::left_join(
    base_senado_personas |>
      dplyr::group_by(primer_apellido) |>
      dplyr::summarise(senadores_distintos = dplyr::n_distinct(persona), elecciones = dplyr::n_distinct(fecha_eleccion), claves = paste(sort(unique(persona)), collapse = "; "), .groups = "drop"),
    by = "primer_apellido"
  ), "03_homonimia_senado_caribe_nacional")

unlink(carpeta_cache, recursive = TRUE)
message("Resultados en ", salida)
