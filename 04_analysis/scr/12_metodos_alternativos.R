rm(list=ls())
source("00_packages.R")
#============================#
# 04_analysis/scr/12_metodos_alternativos.R
#============================#

#============================#
# setup
#============================#
salida <- "04_analysis/output/12_metodos_alternativos"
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
alternativos <- purrr::map(modelos_sin_pres, function(m) {
  a <- metodos_alternativos(m$res$km_df$primer_apellido, as.matrix(m$res$scores), m$res$mat, m$res$mat_scaled, as.integer(m$res$km_obj$cluster))
  list(
    resumen = a$resumen |> dplyr::mutate(flujo = m$flujo, modelo = m$modelo, .before = 1),
    persistencia = a$persistencia |> dplyr::mutate(flujo = m$flujo, modelo = m$modelo, .before = 1)
  )
})
exportar(purrr::map_dfr(alternativos, "resumen"), "01_metodos_alternativos_resumen")
exportar(purrr::map_dfr(alternativos, "persistencia"), "02_metodos_alternativos_persistencia")

unlink(carpeta_cache, recursive = TRUE)
message("Resultados en ", salida)
