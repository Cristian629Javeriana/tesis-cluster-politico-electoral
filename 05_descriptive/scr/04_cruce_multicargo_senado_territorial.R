rm(list=ls())
source("00_packages.R")

# Bloques descriptivos originales de 04_analysis/scr/01_cruce_multicargo_senado_territorial.R.
# Trasladados sin cambiar sus cálculos; conservan los encabezados y nombres originales.
# Primero ejecutar el análisis fuente (o el maestro) para guardar estos objetos.
options(stringsAsFactors = FALSE, scipen = 999)
set.seed(123)
load("04_analysis/output/01_cruce_multicargo_senado_territorial/objetos_descriptivos.RData")

carpeta_resultados <- "05_descriptive/output/04_cruce_multicargo_senado_territorial/graficas"
carpeta_tablas <- "05_descriptive/output/04_cruce_multicargo_senado_territorial/tablas"
if (guardar_graficas) {
  dir.create(carpeta_resultados, recursive = TRUE, showWarnings = FALSE)
  dir.create(carpeta_tablas, recursive = TRUE, showWarnings = FALSE)
  sink(file.path(carpeta_tablas, "00_log_consola_completo.txt"), split = TRUE)
}

# Funciones y estilo originales compartidos con las figuras de validación.

# Origen: 04_analysis/scr/01_cruce_multicargo_senado_territorial.R, líneas 85-102 del respaldo previo.
guardar_tabla <- function(objeto_tabla, nombre_archivo) {
  if (!guardar_graficas) return(invisible(objeto_tabla))
  tryCatch({
    tabla_exportar <- objeto_tabla
    if (is.matrix(tabla_exportar)) {
      tabla_exportar <- tibble::rownames_to_column(as.data.frame(tabla_exportar), "id")
    }
    tabla_exportar <- dplyr::mutate(
      tabla_exportar,
      dplyr::across(dplyr::where(is.list), ~ purrr::map_chr(.x, ~ paste(unlist(.x), collapse = ", ")))
    )
    rio::export(tabla_exportar, file.path(carpeta_tablas, paste0(nombre_archivo, ".xlsx")))
    utils::write.csv(tabla_exportar, file.path(carpeta_tablas, paste0(nombre_archivo, ".csv")), row.names = FALSE, fileEncoding = "UTF-8")
  }, error = function(e) {
    cat("No se pudo guardar la tabla '", nombre_archivo, "': ", conditionMessage(e), "\n", sep = "")
  })
  invisible(objeto_tabla)
}


# Origen: 04_analysis/scr/01_cruce_multicargo_senado_territorial.R, líneas 70-83 del respaldo previo.
sin_textos_figura <- function(p) {
  if (inherits(p, "patchwork")) return((p + patchwork::plot_annotation(title = NULL, subtitle = NULL, caption = NULL)) & ggplot2::labs(title = NULL, subtitle = NULL, caption = NULL))
  if (inherits(p, "ggplot")) return(p + ggplot2::labs(title = NULL, subtitle = NULL, caption = NULL))
  p
}

guardar_plot <- function(plot_obj, nombre_archivo, ancho = 10, alto = 7) {
  if (guardar_graficas) {
    tryCatch({
      ggplot2::ggsave(
        filename = file.path(carpeta_resultados, nombre_archivo),
        plot = sin_textos_figura(plot_obj), width = ancho, height = alto, dpi = 300, bg = "white"
      )
    }, error = function(e) {
      cat("No se pudo guardar la gráfica '", nombre_archivo, "': ", conditionMessage(e), "\n", sep = "")
    })
  }
  print(plot_obj)
  invisible(plot_obj)
}


# Origen: 04_analysis/scr/01_cruce_multicargo_senado_territorial.R, líneas 232-265 del respaldo previo.
# ------------------------------------------------------------
# >>> CRISP-DM | FASE 6 — DEPLOYMENT (heatmap de presencia multi-cargo)  (Tesis Cap. 7, §7.4)
#     Nota: depende directamente del cruce de la sección 4 de este script
# ------------------------------------------------------------

heatmap_multicargo <- apellidos_multicargo_senado_territorial |>
  dplyr::distinct(region, apellido) |>
  dplyr::mutate(presente = 1L) |>
  tidyr::complete(region, apellido, fill = list(presente = 0L))

if (nrow(heatmap_multicargo) > 0 && dplyr::n_distinct(heatmap_multicargo$apellido) > 0) {
  p_heatmap_multicargo <- ggplot2::ggplot(
    heatmap_multicargo,
    ggplot2::aes(x = region, y = apellido, fill = factor(presente))
  ) +
    ggplot2::geom_tile(color = "white") +
    ggplot2::scale_fill_manual(
      values = c("0" = "#f0f0f0", "1" = "#2166ac"),
      labels = c("0" = "Sin presencia", "1" = "Senado + territorial"),
      name = NULL
    ) +
    ggplot2::labs(
      title = "Presencia multi-cargo (Senado x cargos territoriales) por región",
      x = NULL, y = NULL
    ) +
    ggplot2::theme_minimal(base_size = 8)

  guardar_plot(p_heatmap_multicargo, "heatmap_multicargo_senado_territorial.png", ancho = 10, alto = 8)
} else {
  cat("\nNo hay apellidos multi-cargo para graficar en el heatmap.\n")
  cat("Esto puede pasar si, con los k_final actuales, ningún apellido cae en la\n")
  cat("misma región en ambos pipelines. Revisa apellidos_multicargo_senado_territorial.\n")
}



# Origen: 04_analysis/scr/01_cruce_multicargo_senado_territorial.R, líneas 277-277 del respaldo previo.
if (exists("heatmap_multicargo")) guardar_tabla(heatmap_multicargo, "05_heatmap_multicargo_datos")


if (guardar_graficas) sink()
