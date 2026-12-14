rm(list=ls())
source("00_packages.R")
#============================#
# 04_analysis/scr/11_evaluacion_por_cluster.R
#============================#

#============================#
# setup
#============================#
salida <- "04_analysis/output/11_evaluacion_por_cluster"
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
bootstrap_original <- data.table::fread("04_analysis/output/04_estabilidad_bootstrap/01_estabilidad_bootstrap_clusters.csv")

#============================#
# run
#============================#
evaluacion_clusters <- purrr::map_dfr(modelos, function(m) {
  evaluar_clusters(m$res$km_df$primer_apellido, as.matrix(m$res$scores), as.integer(m$res$km_obj$cluster)) |>
    dplyr::mutate(flujo = m$flujo, modelo = m$modelo, .before = 1)
}) |>
  dplyr::left_join(bootstrap_original |> dplyr::select(flujo, modelo, cluster, jaccard_bootstrap = jaccard_medio, lectura_bootstrap = lectura), by = c("flujo", "modelo", "cluster"))
exportar(evaluacion_clusters, "01_evaluacion_por_cluster")
exportar(purrr::map_dfr(modelos, function(m) {
  silueta_resumen(as.matrix(m$res$scores), as.integer(m$res$km_obj$cluster)) |>
    dplyr::mutate(flujo = m$flujo, modelo = m$modelo, .before = 1)
}), "02_silueta_descompuesta")
grafica_silueta <- evaluacion_clusters |>
  dplyr::filter(flujo != "Presidencia") |>
  ggplot2::ggplot(ggplot2::aes(x = n, y = silueta_media, color = es_nucleo)) +
  ggplot2::geom_hline(yintercept = c(0.25, 0.50, 0.70), linetype = "dashed", color = "grey60") +
  ggplot2::geom_point(size = 2.2, alpha = 0.85) +
  ggplot2::scale_x_log10() +
  ggplot2::scale_color_manual(values = c(`TRUE` = "grey55", `FALSE` = "#D55E00"), labels = c(`TRUE` = "Núcleo mayoritario", `FALSE` = "Grupo pequeño"), name = NULL) +
  ggplot2::facet_wrap(~ flujo) +
  ggplot2::labs(x = "Tamaño del clúster (escala logarítmica)", y = "Silueta media del clúster", caption = "Fuente: elaboración propia.") +
  ggplot2::theme_minimal(base_size = 11) +
  ggplot2::theme(legend.position = "bottom")
ggplot2::ggsave(file.path(carpeta_graficas, "silueta_por_cluster.png"), sin_textos_figura(grafica_silueta), width = 10, height = 5, dpi = 300)

unlink(carpeta_cache, recursive = TRUE)
message("Resultados en ", salida)
