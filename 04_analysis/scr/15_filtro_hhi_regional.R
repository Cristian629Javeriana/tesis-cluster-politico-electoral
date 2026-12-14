rm(list=ls())
source("00_packages.R")
#============================#
# 04_analysis/scr/15_filtro_hhi_regional.R
#============================#

#============================#
# setup
#============================#
salida <- "04_analysis/output/15_filtro_hhi_regional"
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
victorias_region <- env_terr$ganadores_final |>
  dplyr::mutate(region = asignar_region(cod_dpto)) |>
  dplyr::filter(region != "otros")
seleccion_regional <- victorias_region |>
  dplyr::count(region, primer_apellido, cod_dpto, name = "victorias_dpto") |>
  dplyr::group_by(region, primer_apellido) |>
  dplyr::summarise(hhi_regional = sum((victorias_dpto / sum(victorias_dpto))^2), .groups = "drop") |>
  dplyr::inner_join(
    victorias_region |>
      dplyr::group_by(region, primer_apellido) |>
      dplyr::summarise(n_tipos_cargo_region = dplyr::n_distinct(tipo_cargo), .groups = "drop"),
    by = c("region", "primer_apellido")
  )
ganadores_con_mpio <- env_terr$ganadores_con_mpio |>
  dplyr::mutate(region = asignar_region(cod_dpto))
escenarios <- tidyr::expand_grid(region_modelo = equivalencia_regiones$region_modelo, umbral = umbrales_hhi)
sensibilidad <- purrr::pmap(escenarios, function(region_modelo, umbral) {
  message("   ", region_modelo, " | HHI regional ", umbral)
  res <- env_terr$resultados_regionales[[region_modelo]]
  filtro <- env_terr$config_regiones[[region_modelo]]$filtro
  apellidos_r <- seleccion_regional$primer_apellido[seleccion_regional$region == filtro & seleccion_regional$n_tipos_cargo_region > 1 & seleccion_regional$hhi_regional >= umbral]
  datos_r <- ganadores_con_mpio |> dplyr::filter(region == filtro, primer_apellido %in% apellidos_r)
  modelo_r <- modelar_matriz(construir_matriz(datos_r, "primer_apellido"), k_de(res), k_de(res))
  referencia <- tibble::tibble(id = res$km_df$primer_apellido, cluster = as.integer(res$km_obj$cluster))
  asig <- modelo_r$asignacion
  list(
    resumen = tibble::tibble(
      region = region_modelo, umbral_hhi_regional = umbral, k = k_de(res), n_apellidos_modelo_nacional = nrow(referencia), n_apellidos = nrow(modelo_r$mat), n_comp_usados = modelo_r$n_comp,
      silueta = round(modelo_r$silueta, 3), tamanos = tamanos(asig$cluster), ari_vs_modelo = round(ari_comunes(referencia, asig), 3),
      entran = paste(sort(setdiff(asig$id, referencia$id)), collapse = ", "), salen = paste(sort(setdiff(referencia$id, asig$id)), collapse = ", ")
    ),
    persistencia = persistencia_pequenos(referencia, asig) |> dplyr::mutate(region = region_modelo, umbral_hhi_regional = umbral, .before = 1)
  )
})
exportar(purrr::map_dfr(sensibilidad, "resumen"), "01_filtro_hhi_regional_resumen")
exportar(purrr::map_dfr(sensibilidad, "persistencia"), "02_filtro_hhi_regional_persistencia")

unlink(carpeta_cache, recursive = TRUE)
message("Resultados en ", salida)
