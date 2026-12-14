rm(list=ls())
source("00_packages.R")
#============================#
# 04_analysis/scr/13_validacion_externa.R
#============================#

#============================#
# setup
#============================#
salida <- "04_analysis/output/13_validacion_externa"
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
anclajes <- purrr::map(modelos_sin_pres, function(m) {
  anclaje_departamental(m$res$km_df$primer_apellido, as.integer(m$res$km_obj$cluster), m$datos |> dplyr::rename(id = primer_apellido))
})
exportar(purrr::imap_dfr(anclajes, ~ .x$global |> dplyr::mutate(modelo = .y, .before = 1)), "01_anclaje_departamental_global")
exportar(purrr::imap_dfr(anclajes, ~ .x$clusters |> dplyr::mutate(modelo = .y, .before = 1)), "02_anclaje_departamental_por_cluster")
exportar(purrr::imap_dfr(modelos[c("Territorial_caribe", "Senado_Caribe", "Senado_Nacional")], function(m, nombre) {
  correspondencia_documental(m$res$km_df$primer_apellido, as.integer(m$res$km_obj$cluster)) |>
    dplyr::mutate(modelo = nombre, .before = 1)
}), "03_correspondencia_documental")
exportar(grupos_documentados, "04_grupos_documentados_usados")

unlink(carpeta_cache, recursive = TRUE)
message("Resultados en ", salida)
