rm(list=ls())
source("00_packages.R")
#============================#
# 05_descriptive/scr/05_competencia_normalizada.R
#============================#

#============================#
# setup
#============================#
salida <- "05_descriptive/output/05_competencia_normalizada"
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
competencia_eleccion <- ganadores_personas_nacional |>
  dplyr::group_by(tipo_cargo, fecha_eleccion) |>
  dplyr::summarise(
    cargos_ganados = dplyr::n(), personas = dplyr::n_distinct(persona), apellidos = dplyr::n_distinct(primer_apellido),
    hhi_apellidos = sum((as.numeric(table(primer_apellido)) / dplyr::n())^2), .groups = "drop"
  ) |>
  dplyr::mutate(
    numero_efectivo_apellidos = round(1 / hhi_apellidos, 1), apellidos_por_cargo = round(apellidos / cargos_ganados, 3),
    periodo = clasificar_periodo(fecha_eleccion)
  )
apellidos_eleccion <- ganadores_personas_nacional |>
  dplyr::distinct(tipo_cargo, fecha_eleccion, primer_apellido) |>
  dplyr::left_join(
    competencia_eleccion |>
      dplyr::distinct(tipo_cargo, fecha_eleccion) |>
      dplyr::arrange(tipo_cargo, fecha_eleccion) |>
      dplyr::group_by(tipo_cargo) |>
      dplyr::mutate(n_eleccion = dplyr::row_number()) |>
      dplyr::ungroup(),
    by = c("tipo_cargo", "fecha_eleccion")
  )
repeticion <- apellidos_eleccion |>
  dplyr::left_join(apellidos_eleccion |> dplyr::transmute(tipo_cargo, primer_apellido, n_eleccion = n_eleccion + 1L, gano_en_la_anterior = TRUE), by = c("tipo_cargo", "primer_apellido", "n_eleccion")) |>
  dplyr::group_by(tipo_cargo, fecha_eleccion, n_eleccion) |>
  dplyr::summarise(pct_apellidos_que_repiten = round(100 * mean(dplyr::coalesce(gano_en_la_anterior, FALSE)), 1), .groups = "drop") |>
  dplyr::mutate(pct_apellidos_que_repiten = dplyr::if_else(n_eleccion == 1, NA_real_, pct_apellidos_que_repiten)) |>
  dplyr::select(-n_eleccion)
competencia_eleccion <- competencia_eleccion |>
  dplyr::left_join(repeticion, by = c("tipo_cargo", "fecha_eleccion"))
exportar(competencia_eleccion, "01_competencia_por_eleccion")
exportar(competencia_eleccion |>
  dplyr::group_by(tipo_cargo, periodo) |>
  dplyr::summarise(
    n_elecciones = dplyr::n(), cargos_por_eleccion = round(mean(cargos_ganados), 1),
    apellidos_por_eleccion = round(mean(apellidos), 1), apellidos_por_cargo = round(mean(apellidos_por_cargo), 3),
    numero_efectivo_apellidos = round(mean(numero_efectivo_apellidos), 1),
    pct_apellidos_que_repiten = round(mean(pct_apellidos_que_repiten, na.rm = TRUE), 1), .groups = "drop"
  ) |>
  dplyr::left_join(
    ganadores_personas_nacional |>
      dplyr::mutate(periodo = clasificar_periodo(fecha_eleccion)) |>
      dplyr::group_by(tipo_cargo, periodo) |>
      dplyr::summarise(apellidos_unicos_periodo_figura_7_2 = dplyr::n_distinct(primer_apellido), .groups = "drop"),
    by = c("tipo_cargo", "periodo")
  ) |>
  dplyr::mutate(periodo = factor(periodo, levels = env_terr$niveles_periodo)) |>
  dplyr::arrange(tipo_cargo, periodo), "02_competencia_por_periodo")
grafica_competencia <- competencia_eleccion |>
  dplyr::select(tipo_cargo, fecha_eleccion, `Número efectivo de apellidos` = numero_efectivo_apellidos, `Apellidos distintos por cargo ganado` = apellidos_por_cargo) |>
  tidyr::pivot_longer(-c(tipo_cargo, fecha_eleccion), names_to = "indicador", values_to = "valor") |>
  ggplot2::ggplot(ggplot2::aes(x = fecha_eleccion, y = valor)) +
  ggplot2::geom_line(linewidth = 0.8, color = "#2C5697") +
  ggplot2::geom_point(size = 1.6, color = "#2C5697") +
  ggplot2::facet_grid(indicador ~ tipo_cargo, scales = "free_y") +
  ggplot2::labs(x = NULL, y = NULL, caption = "Fuente: elaboración propia con datos del CEDAE-Registraduría.") +
  ggplot2::theme_minimal(base_size = 11)
ggplot2::ggsave(file.path(carpeta_graficas, "competencia_normalizada_por_eleccion.png"), sin_textos_figura(grafica_competencia), width = 11, height = 6, dpi = 300)

unlink(carpeta_cache, recursive = TRUE)
message("Resultados en ", salida)
