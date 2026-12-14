rm(list=ls())
source("00_packages.R")
#============================#
# 04_analysis/scr/14_estabilidad_conjunta.R
#============================#

#============================#
# setup
#============================#
salida <- "04_analysis/output/14_estabilidad_conjunta"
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
conjunta <- purrr::map(seq_len(nrow(equivalencia_regiones)), function(i) {
  rt <- env_terr$resultados_regionales[[equivalencia_regiones$region_modelo[i]]]
  rs <- env_sen$resultados_senado[[equivalencia_regiones$modelo_senado[i]]]
  estabilidad_conjunta(
    rt$km_df$primer_apellido, as.matrix(rt$scores), as.integer(rt$km_obj$cluster),
    rs$km_df$primer_apellido, as.matrix(rs$scores), as.integer(rs$km_obj$cluster)
  )
})
names(conjunta) <- equivalencia_regiones$region_modelo
exportar(purrr::imap_dfr(conjunta, ~ .x$por_apellido |> dplyr::mutate(region = .y, .before = 1)), "01_estabilidad_conjunta_por_apellido")
exportar(purrr::imap_dfr(conjunta, ~ .x$resumen |> dplyr::mutate(region = .y, .before = 1)), "02_estabilidad_conjunta_por_region")

unlink(carpeta_cache, recursive = TRUE)
message("Resultados en ", salida)
