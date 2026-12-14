rm(list=ls())
source("00_packages.R")

# Bloques descriptivos originales de 03_model/scr/01_analisis_territorial_final_depurado.R.
# Trasladados sin cambiar sus cálculos; conservan los encabezados y nombres originales.
# Primero ejecutar el análisis fuente (o el maestro) para guardar estos objetos.
options(stringsAsFactors = FALSE, scipen = 999)
set.seed(123)
load("03_model/output/01_analisis_territorial_final_depurado/objetos_descriptivos.RData")

# Esta etapa solo grafica objetos ya estimados en 03_model.
guardar_graficas <- TRUE
generar_graficas <- TRUE
semilla_modelos <- 123

carpeta_resultados <- "05_descriptive/output/01_analisis_territorial_final_depurado/graficas"
carpeta_tablas <- "05_descriptive/output/01_analisis_territorial_final_depurado/tablas"
if (guardar_graficas) {
  dir.create(carpeta_resultados, recursive = TRUE, showWarnings = FALSE)
  dir.create(carpeta_tablas, recursive = TRUE, showWarnings = FALSE)
  sink(file.path(carpeta_tablas, "00_log_consola_completo.txt"), split = TRUE)
}

# Funciones y estilo originales compartidos con las figuras de validación.

# Origen: 03_model/scr/01_analisis_territorial_final_depurado.R, líneas 65-78 del respaldo previo.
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


# Origen: 03_model/scr/01_analisis_territorial_final_depurado.R, líneas 80-126 del respaldo previo.
# ============================================================
# ESTILO GRÁFICO GLOBAL DE LA TESIS
# ------------------------------------------------------------
# - Paleta Okabe-Ito (segura para daltonismo) aplicada a TODAS las
#   gráficas del script vía theme_set() y options(): las figuras
#   originales la heredan sin modificar su código.
# - Los títulos van en el rótulo APA del documento Word, no dentro
#   del PNG: las gráficas nuevas usan solo subtítulo técnico y fuente.
# - Clasificación gráfica de clústeres con el lenguaje de la tesis:
#   núcleo mayoritario / grupo pequeño con dominancia / atípico.
# ============================================================
pal_okabe <- c("1" = "#E69F00", "2" = "#56B4E9", "3" = "#009E73",
               "4" = "#D55E00", "5" = "#CC79A7", "6" = "#0072B2",
               "7" = "#F0E442", "8" = "#999999", "9" = "#8C510A",
               "10" = "#5AB4AC")
pal_cargos <- c(alcaldia = "#E69F00", asamblea = "#56B4E9",
                camara = "#009E73", gobernacion = "#D55E00",
                senado = "#CC79A7")
col_obs <- "#1F3B5C"; col_nulo <- "#9E9E9E"; col_corte <- "#D9534F"
col_nucleo_gris <- "grey78"
tema_tesis <- ggplot2::theme_minimal(base_size = 12) +
  ggplot2::theme(
    plot.subtitle = ggplot2::element_text(color = "grey30"),
    plot.caption = ggplot2::element_text(color = "grey45", size = 8),
    legend.position = "bottom",
    panel.grid.minor = ggplot2::element_blank(),
    strip.text = ggplot2::element_text(face = "bold", color = "#1F3B5C")
  )
ggplot2::theme_set(tema_tesis)
options(ggplot2.discrete.colour = list(unname(pal_okabe)),
        ggplot2.discrete.fill   = list(unname(pal_okabe)))
clasificar_cluster_graf <- function(n_apellidos) {
  dplyr::case_when(
    n_apellidos <= 2  ~ "Atípico (1-2 apellidos)",
    n_apellidos <= 12 ~ "Grupo pequeño con dominancia",
    TRUE              ~ "Núcleo mayoritario"
  )
}
niveles_tipo_graf <- c("Núcleo mayoritario", "Grupo pequeño con dominancia",
                       "Atípico (1-2 apellidos)")
pal_tipo_cluster <- c("Núcleo mayoritario" = "grey72",
                      "Grupo pequeño con dominancia" = "#E69F00",
                      "Atípico (1-2 apellidos)" = "#D55E00")
umbral_cluster_elite <- 12
tiene_ggrepel <- requireNamespace("ggrepel", quietly = TRUE)
if (!tiene_ggrepel) cat("Sugerencia: install.packages('ggrepel') para etiquetas sin solapamiento.\n")



# Origen: 03_model/scr/01_analisis_territorial_final_depurado.R, líneas 379-396 del respaldo previo.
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


# Origen: 03_model/scr/01_analisis_territorial_final_depurado.R, líneas 482-487 del respaldo previo.
imprimir_titulo <- function(txt) {
  cat("\n\n")
  cat("============================================================\n")
  cat(txt, "\n")
  cat("============================================================\n")
}


# Origen: 03_model/scr/01_analisis_territorial_final_depurado.R, líneas 599-610 del respaldo previo.
clasificar_periodo <- function(fecha) {
  anio <- as.integer(format(fecha, "%Y"))
  case_when(
    is.na(anio)   ~ "Sin fecha",
    anio < 1958   ~ "Antes de 1958",
    anio <= 1974  ~ "Frente Nacional (1958-1974)",
    anio <= 1990  ~ "Transición (1975-1990)",
    anio <= 2002  ~ "Post-Constitución 1991 (1991-2002)",
    anio <= 2014  ~ "Consolidación (2003-2014)",
    TRUE          ~ "Período reciente (2015-2023)"
  )
}


# Origen: 03_model/scr/01_analisis_territorial_final_depurado.R, líneas 127-378 del respaldo previo.
# ------------------------------------------------------------
# Helper de mapas: etiquetas FUERA del mapa (panel lateral)
# El mapa colorea cada municipio segun el cluster de mayor peso y
# marca cada zona con un numero; el panel derecho traduce ese numero
# en el color del cluster, su tamano y sus apellidos.
# CAMBIO v5: el panel lista TODOS los clusteres presentes en el mapa.
# CAMBIO v6: el panel ya no se limita a 3 apellidos por cluster. Cuando
# el cluster es pequeno o mediano (hasta max_apellidos_panel) se listan
# TODOS sus apellidos; solo los clusteres grandes (decenas o cientos)
# se truncan y se indica cuantos quedan fuera. Si el listado completo
# no cabe en el panel, el corte por cluster se reduce automaticamente
# y el tamano de letra se ajusta, de modo que nunca se solapa el texto.
# ------------------------------------------------------------
color_texto_contraste <- function(hex) {
  hex[is.na(hex)] <- "#999999"
  rgb_mat <- grDevices::col2rgb(hex) / 255
  lum <- 0.2126 * rgb_mat[1, ] + 0.7152 * rgb_mat[2, ] + 0.0722 * rgb_mat[3, ]
  ifelse(lum > 0.62, "grey10", "white")
}

envolver_texto_leyenda <- function(x, ancho = 38) {
  vapply(x, function(s) paste(strwrap(s, width = ancho), collapse = "\n"),
         character(1), USE.NAMES = FALSE)
}

pal_tablero <- c("#2C5697", "#F8CD00", "#00A274", "#EE620A", "#008CA7", "#C8177E", "#1F3F70", "#9DB3D9", "#5F82BC", "#7A5C99", "#B79A00", "#5A5A5A")
col_nucleo_tablero <- "#C498C9"
colores_tablero <- function(clusters, nucleo) {
  claves <- unique(as.character(clusters[!is.na(clusters)]))
  claves <- claves[order(suppressWarnings(as.numeric(claves)), claves)]
  otros <- setdiff(claves, as.character(nucleo))
  colores <- stats::setNames(rep(col_nucleo_tablero, length(claves)), claves)
  colores[otros] <- rep_len(pal_tablero, length(otros))
  colores
}
nucleo_mayor <- function(clusters) {
  tabla <- table(as.character(clusters[!is.na(clusters)]))
  names(tabla)[which.max(tabla)]
}

mapa_con_leyenda_externa <- function(mapa_sf, dptos_sf, etiquetas_df,
                                     subtitulo, fuente_txt,
                                     max_apellidos_panel = 18,
                                     max_lineas_panel = 42,
                                     ancho_texto = 38) {

  if (is.null(mapa_sf) || nrow(mapa_sf) == 0 ||
      !"cluster" %in% names(mapa_sf) || all(is.na(mapa_sf$cluster))) {
    cat("AVISO: sin municipios con cl\u00faster asignado; se omite el mapa (",
        subtitulo, ")\n", sep = "")
    return(NULL)
  }
  nucleo_mapa <- if (!is.null(etiquetas_df) && nrow(etiquetas_df) > 0 && "n_apellidos" %in% names(etiquetas_df)) as.character(etiquetas_df$cluster[which.max(etiquetas_df$n_apellidos)]) else nucleo_mayor(mapa_sf$cluster)
  colores_mapa <- colores_tablero(c(as.character(mapa_sf$cluster), if (!is.null(etiquetas_df)) as.character(etiquetas_df$cluster)), nucleo_mapa)

  p_mapa <- ggplot2::ggplot(mapa_sf) +
    ggplot2::geom_sf(ggplot2::aes(fill = factor(cluster)), color = "white", linewidth = 0.05) +
    ggplot2::geom_sf(data = dptos_sf, fill = NA, color = "white",
                     linewidth = .3) +
    ggplot2::scale_fill_manual(values = colores_mapa, na.value = "#EFEFEF",
                               name = "Cl\u00faster dominante") +
    ggplot2::labs(title = NULL, subtitle = subtitulo, caption = fuente_txt) +
    tema_tesis +
    ggplot2::theme(axis.text = ggplot2::element_blank(),
                   axis.title = ggplot2::element_blank(),
                   panel.grid = ggplot2::element_blank(),
                   legend.position = "none")

  if (is.null(etiquetas_df) || nrow(etiquetas_df) == 0) return(p_mapa)

  et <- etiquetas_df[order(etiquetas_df$id), , drop = FALSE]

  # 1) Numeros sobre el mapa (solo para zonas con punto interior calculable)
  et_mapa <- et[is.finite(et$X) & is.finite(et$Y), , drop = FALSE]
  if (nrow(et_mapa) > 0) {
    if (isTRUE(tiene_ggrepel)) {
      p_mapa <- p_mapa +
        ggrepel::geom_label_repel(
          data = et_mapa, inherit.aes = FALSE,
          ggplot2::aes(x = X, y = Y, label = id),
          size = 3.1, fontface = "bold", color = "white", fill = "#1F3F70",
          label.size = 0, label.r = grid::unit(.4, "lines"),
          box.padding = .18, point.padding = .08,
          min.segment.length = .3, segment.color = "#1F3F70", seed = 123)
    } else {
      p_mapa <- p_mapa +
        ggplot2::geom_label(
          data = et_mapa, inherit.aes = FALSE,
          ggplot2::aes(x = X, y = Y, label = id),
          size = 3.1, fontface = "bold", color = "white", fill = "#1F3F70",
          label.size = 0, label.r = grid::unit(.4, "lines"))
    }
  }

  # 2) Panel lateral: chip de color con el numero + listado de apellidos
  et$col_chip <- unname(colores_mapa[as.character(et$cluster)])
  et$col_chip[is.na(et$col_chip)] <- "#666666"
  et$col_num <- color_texto_contraste(et$col_chip)

  # Listado completo por cluster (ordenado por peso o por conteo). Si el
  # helper viejo no entrego 'apellidos_orden', se usa 'apellidos'.
  if ("apellidos_orden" %in% names(et)) {
    lista_ap <- strsplit(et$apellidos_orden, "|", fixed = TRUE)
  } else {
    lista_ap <- strsplit(et$apellidos, ", ", fixed = TRUE)
  }
  lista_ap <- lapply(lista_ap, function(v) v[nzchar(v)])

  sufijo <- rep("", nrow(et))
  if ("n_apellidos" %in% names(et)) {
    extra <- if ("tipo_cluster" %in% names(et)) {
      ifelse(is.na(et$tipo_cluster), "", paste0(" \u00b7 ", et$tipo_cluster))
    } else ""
    sufijo <- ifelse(is.na(et$n_apellidos), "", paste0(" (", et$n_apellidos, " ap.", extra, ")"))
  }

  armar_texto <- function(k_max) {
    vapply(seq_along(lista_ap), function(i) {
      ap <- lista_ap[[i]]
      if (length(ap) == 0) return(sufijo[i])
      if (length(ap) <= k_max) {
        cuerpo <- paste(ap, collapse = ", ")
      } else {
        cuerpo <- paste0(paste(ap[seq_len(k_max)], collapse = ", "),
                         " \u2026 y ", length(ap) - k_max, " m\u00e1s")
      }
      paste0(cuerpo, sufijo[i])
    }, character(1))
  }

  contar_lineas <- function(txt) {
    sum(vapply(strsplit(envolver_texto_leyenda(txt, ancho_texto), "\n",
                        fixed = TRUE), length, integer(1)))
  }

  # Se intenta listar todo; si no cabe, se recorta progresivamente.
  cortes <- unique(c(max_apellidos_panel, 15, 12, 10, 8, 6, 5, 4, 3))
  cortes <- sort(cortes[cortes >= 3], decreasing = TRUE)
  texto_sel <- armar_texto(cortes[1])
  for (k in cortes) {
    texto_sel <- armar_texto(k)
    if (contar_lineas(texto_sel) <= max_lineas_panel) break
  }

  et$texto <- envolver_texto_leyenda(texto_sel, ancho_texto)
  n_lineas <- vapply(strsplit(et$texto, "\n", fixed = TRUE), length, integer(1))
  total_lineas <- sum(n_lineas)

  # Tamano de letra segun cuanto texto haya, para evitar solapamientos
  tam_txt <- if (total_lineas <= 18) 2.9 else
    if (total_lineas <= 26) 2.65 else
      if (total_lineas <= 34) 2.4 else 2.15
  tam_chip <- max(2.3, tam_txt)
  sep_bloque <- if (total_lineas <= 26) 0.6 else 0.45

  alturas <- n_lineas * 0.95 + sep_bloque
  et$y <- -(cumsum(alturas) - alturas / 2)

  p_leyenda <- ggplot2::ggplot(et) +
    ggplot2::geom_label(
      ggplot2::aes(x = 0, y = y, label = id, fill = col_chip, color = col_num),
      size = tam_chip, fontface = "bold", label.size = 0,
      label.r = grid::unit(.35, "lines"),
      label.padding = grid::unit(.18, "lines")) +
    ggplot2::geom_text(
      ggplot2::aes(x = 0.11, y = y, label = texto),
      hjust = 0, vjust = .5, size = tam_txt, color = "grey20",
      lineheight = 1.1) +
    ggplot2::scale_fill_identity() +
    ggplot2::scale_color_identity() +
    ggplot2::annotate("text", x = 0, y = 0.9, hjust = 0, vjust = 1,
                      label = "Cl\u00fasteres y apellidos dominantes",
                      fontface = "bold", size = 3.4, color = "#1F3F70") +
    ggplot2::scale_x_continuous(limits = c(-0.06, 1.45)) +
    ggplot2::scale_y_continuous(limits = c(min(et$y) - 1.2, 1.5)) +
    ggplot2::theme_void()

  if (requireNamespace("patchwork", quietly = TRUE)) {
    return(patchwork::wrap_plots(p_mapa, p_leyenda, widths = c(3.2, 1.5)))
  }
  p_mapa
}

mapa_con_leyenda_original <- mapa_con_leyenda_externa

mapa_con_leyenda_externa <- function(mapa_sf, dptos_sf, etiquetas_df, subtitulo, fuente_txt, max_apellidos_panel = 18, max_lineas_panel = 42, ancho_texto = 38) {
  mapa_con_leyenda_original(mapa_sf, dptos_sf, etiquetas_df, subtitulo, fuente_txt, max_apellidos_panel, max_lineas_panel, ancho_texto)
}

# Devuelve una fila por cluster presente en el mapa: numero de zona,
# coordenada del punto interior de su bloque territorial mas grande,
# apellidos (todos, ordenados por peso o por conteo), tamano del cluster
# y su clasificacion de tesis.
# v6: 'apellidos_orden' trae la lista COMPLETA separada por "|"; el panel
# decide cuantos mostrar. 'apellidos' se conserva con los top_n primeros
# por compatibilidad con cualquier otro uso.
# incluir_todos = TRUE etiqueta todos los clusteres del mapa;
# clusters_elite solo marca cuales son grupos pequenos con dominancia.
zonas_elite_mapa <- function(mapa_sf, datos_cluster, clusters_elite = NULL,
                             top_n = 3, por = c("conteo", "peso"),
                             incluir_todos = TRUE) {
  por <- match.arg(por)
  if (is.null(mapa_sf) || nrow(mapa_sf) == 0) return(NULL)
  if (is.null(datos_cluster) || nrow(datos_cluster) == 0) return(NULL)
  if (!"cluster" %in% names(mapa_sf)) return(NULL)
  if (por == "peso" && !"votos" %in% names(datos_cluster)) por <- "conteo"

  clusters_mapa <- sort(unique(stats::na.omit(mapa_sf$cluster)))
  if (length(clusters_mapa) == 0) return(NULL)
  objetivo <- if (isTRUE(incluir_todos)) clusters_mapa else
    intersect(clusters_mapa, clusters_elite)
  if (length(objetivo) == 0) objetivo <- clusters_mapa

  et <- NULL; i <- 0
  for (cl in objetivo) {
    sub_cl <- datos_cluster |>
      dplyr::filter(!is.na(cluster), cluster == cl)
    if (nrow(sub_cl) == 0) next

    zona <- mapa_sf |>
      dplyr::filter(!is.na(cluster), cluster == cl)
    coord <- c(NA_real_, NA_real_)
    if (nrow(zona) > 0) {
      coord_try <- tryCatch(suppressWarnings({
        geom_zona <- sf::st_union(sf::st_make_valid(sf::st_geometry(zona)))
        partes <- sf::st_cast(geom_zona, "POLYGON", warn = FALSE)
        mayor <- partes[which.max(as.numeric(sf::st_area(partes)))]
        as.numeric(sf::st_coordinates(sf::st_point_on_surface(mayor))[1, 1:2])
      }), error = function(e) NULL)
      if (is.null(coord_try)) {
        coord_try <- tryCatch(suppressWarnings(
          as.numeric(sf::st_coordinates(sf::st_centroid(
            sf::st_union(sf::st_geometry(zona))))[1, 1:2])),
          error = function(e) NULL)
      }
      if (!is.null(coord_try) && length(coord_try) >= 2) {
        coord <- coord_try[1:2]
      }
    }

    # Lista COMPLETA de apellidos del cluster, ordenada de mayor a menor
    if (por == "peso") {
      ap_ordenados <- sub_cl |>
        dplyr::group_by(primer_apellido) |>
        dplyr::summarise(w = sum(votos, na.rm = TRUE), .groups = "drop") |>
        dplyr::arrange(dplyr::desc(w), primer_apellido) |>
        dplyr::pull(primer_apellido)
    } else {
      ap_ordenados <- sub_cl |>
        dplyr::count(primer_apellido, sort = TRUE) |>
        dplyr::arrange(dplyr::desc(n), primer_apellido) |>
        dplyr::pull(primer_apellido)
    }
    ap_ordenados <- as.character(ap_ordenados)

    n_ap <- length(ap_ordenados)
    tipo <- if (n_ap <= 2) {
      "at\u00edpico"
    } else if (n_ap <= umbral_cluster_elite) {
      "grupo peque\u00f1o"
    } else {
      "n\u00facleo"
    }

    i <- i + 1
    et <- dplyr::bind_rows(et, tibble::tibble(
      id = as.integer(as.character(cl)), cluster = cl, X = coord[1], Y = coord[2],
      apellidos = paste(utils::head(ap_ordenados, top_n), collapse = ", "),
      apellidos_orden = paste(ap_ordenados, collapse = "|"),
      n_apellidos = n_ap, tipo_cluster = tipo,
      elite = cl %in% clusters_elite))
  }
  et
}



# Origen: 03_model/scr/01_analisis_territorial_final_depurado.R, líneas 1099-1122 del respaldo previo.
# ------------------------------------------------------------
# Distribución del HHI con el umbral marcado (justificación visual
# del criterio 0,25 dentro de la sección donde se aplica el filtro)
# ------------------------------------------------------------
df_hhi_dist <- concentracion_apellidos |>
  semi_join(apellidos_multicargo, by = "primer_apellido") |>
  mutate(estado = if_else(hhi >= hhi_minimo, "Incluido (HHI >= 0,25)", "Excluido (HHI < 0,25)"))
p_hhi_dist <- ggplot(df_hhi_dist, aes(hhi, fill = estado)) +
  geom_histogram(binwidth = 0.05, boundary = 0, color = "white", linewidth = .2) +
  geom_vline(xintercept = hhi_minimo, color = col_corte,
             linetype = "dashed", linewidth = .7) +
  annotate("text", x = hhi_minimo + 0.02, y = Inf, vjust = 1.5, hjust = 0,
           label = paste0("Umbral anal\u00edtico: ", hhi_minimo),
           color = col_corte, size = 3.3, fontface = "bold") +
  scale_fill_manual(values = c("Incluido (HHI >= 0,25)" = "#1F3B5C",
                               "Excluido (HHI < 0,25)" = "grey70"), name = NULL) +
  labs(title = NULL,
       subtitle = "Universo multicargo: el umbral separa dos reg\u00edmenes de concentraci\u00f3n, no corta la distribuci\u00f3n arbitrariamente",
       x = "\u00cdndice de Herfindahl-Hirschman (concentraci\u00f3n departamental de victorias)",
       y = "N\u00famero de apellidos",
       caption = "Fuente: elaboraci\u00f3n propia.") +
  tema_tesis
guardar_plot(p_hhi_dist, "distribucion_hhi_territorial.png", ancho = 10, alto = 6)



# Origen: 03_model/scr/01_analisis_territorial_final_depurado.R, líneas 1154-1271 del respaldo previo.
# ------------------------------------------------------------
# SUITE GRÁFICA DEL MULTICARGO (en la sección multicargo a la que
# pertenece) + contracción de la competencia
# ------------------------------------------------------------
p_mc_combos <- resumen_cargos_multicargo |>
  mutate(cargos = reorder(cargos, n)) |>
  ggplot(aes(n, cargos)) +
  geom_col(fill = "#1F3B5C", width = .72) +
  geom_text(aes(label = paste0(n, " (", round(pct, 1), "%)")),
            hjust = -0.08, size = 3, color = "grey20") +
  scale_x_continuous(expand = expansion(mult = c(0, .18))) +
  labs(title = NULL,
       subtitle = paste0("Combinaciones de cargos de los ",
                         nrow(apellidos_multicargo),
                         " apellidos con victorias en dos o m\u00e1s tipos de cargo"),
       x = "N\u00famero de apellidos", y = NULL,
       caption = "Fuente: elaboraci\u00f3n propia.") +
  tema_tesis
guardar_plot(p_mc_combos, "multicargo_combinaciones.png", ancho = 10, alto = 6.5)

p_mc_ntipos <- apellidos_multicargo |>
  count(n_tipos_cargo) |>
  ggplot(aes(factor(n_tipos_cargo), n)) +
  geom_col(fill = "#56B4E9", width = .6) +
  geom_text(aes(label = n), vjust = -0.4, size = 3.4, color = "grey20") +
  scale_y_continuous(expand = expansion(mult = c(0, .12))) +
  labs(title = NULL,
       subtitle = "Diversificaci\u00f3n: apellidos seg\u00fan el n\u00famero de tipos de cargo ganados",
       x = "Tipos de cargo distintos con victorias", y = "N\u00famero de apellidos",
       caption = "Fuente: elaboraci\u00f3n propia.") +
  tema_tesis
guardar_plot(p_mc_ntipos, "multicargo_n_tipos.png", ancho = 8, alto = 5.5)

df_mc_per <- ganadores_matriz_regional |>
  mutate(periodo = clasificar_periodo(fecha_eleccion),
         periodo = factor(periodo, levels = niveles_periodo)) |>
  filter(!is.na(periodo)) |>
  group_by(region, periodo) |>
  summarise(apellidos = n_distinct(primer_apellido), .groups = "drop")
p_mc_per <- ggplot(df_mc_per, aes(periodo, apellidos, group = region, color = region)) +
  geom_line(linewidth = .9) + geom_point(size = 2.2) +
  scale_color_manual(values = unname(pal_okabe[1:6]), name = "Regi\u00f3n") +
  labs(title = NULL,
       subtitle = "Apellidos multicargo concentrados activos por regi\u00f3n y per\u00edodo; la observabilidad plena inicia en 1991",
       x = NULL, y = "Apellidos activos en la matriz multicargo",
       caption = "Fuente: elaboraci\u00f3n propia.") +
  tema_tesis +
  theme(axis.text.x = element_text(angle = 20, hjust = 1))
guardar_plot(p_mc_per, "multicargo_region_periodo.png", ancho = 11, alto = 6.5)

p_repite <- tabla_repeticion_ganadores |>
  mutate(tipo_cargo = reorder(tipo_cargo, pct_repiten)) |>
  ggplot(aes(pct_repiten, tipo_cargo)) +
  geom_col(fill = "#009E73", width = .6) +
  geom_text(aes(label = paste0(round(pct_repiten, 1), "%")),
            hjust = -0.1, size = 3.4, color = "grey20") +
  scale_x_continuous(expand = expansion(mult = c(0, .15))) +
  labs(title = NULL,
       subtitle = "Persistencia: porcentaje de apellidos ganadores que repiten victoria en el mismo cargo",
       x = "% de apellidos que repiten", y = NULL,
       caption = "Fuente: elaboraci\u00f3n propia.") +
  tema_tesis
guardar_plot(p_repite, "multicargo_repeticion_cargo.png", ancho = 9, alto = 5)

top_multicargo <- ganadores_final |>
  count(primer_apellido, name = "victorias_totales") |>
  inner_join(apellidos_analisis |>
    select(primer_apellido), by = "primer_apellido") |>
  left_join(apellidos_multicargo |>
    select(primer_apellido, n_tipos_cargo, cargos),
            by = "primer_apellido") |>
  left_join(concentracion_apellidos |>
    select(primer_apellido, hhi, dpto_principal),
            by = "primer_apellido") |>
  arrange(desc(victorias_totales)) |>
  slice_head(n = 25)
guardar_tabla(top_multicargo, "23_top_apellidos_multicargo")
p_top_mc <- top_multicargo |>
  mutate(primer_apellido = reorder(primer_apellido, victorias_totales)) |>
  ggplot(aes(victorias_totales, primer_apellido)) +
  geom_segment(aes(x = 0, xend = victorias_totales,
                   y = primer_apellido, yend = primer_apellido),
               color = "grey75", linewidth = .5) +
  geom_point(aes(color = factor(n_tipos_cargo)), size = 3) +
  scale_color_manual(values = c("2" = "#56B4E9", "3" = "#E69F00", "4" = "#D55E00"),
                     name = "Tipos de cargo ganados") +
  labs(title = NULL,
       subtitle = "Los 25 apellidos multicargo concentrados con m\u00e1s victorias territoriales (1962-2023)",
       x = "Victorias territoriales acumuladas", y = NULL,
       caption = "Fuente: elaboraci\u00f3n propia.") +
  tema_tesis
guardar_plot(p_top_mc, "multicargo_top25.png", ancho = 10, alto = 8.5)

df_contraccion <- ganadores_final |>
  filter(tipo_cargo %in% c("asamblea", "camara")) |>
  mutate(periodo = clasificar_periodo(fecha_eleccion),
         periodo = factor(periodo, levels = niveles_periodo)) |>
  filter(!is.na(periodo)) |>
  group_by(tipo_cargo, periodo) |>
  summarise(apellidos_ganadores = n_distinct(primer_apellido), .groups = "drop")
p_contraccion <- ggplot(df_contraccion,
                        aes(periodo, apellidos_ganadores,
                            group = tipo_cargo, color = tipo_cargo)) +
  geom_line(linewidth = 1) + geom_point(size = 2.6) +
  geom_text(aes(label = apellidos_ganadores), vjust = -0.9, size = 3.1,
            show.legend = FALSE) +
  scale_color_manual(values = c(asamblea = "#0072B2", camara = "#D55E00"),
                     name = "Cargo", labels = c("Asamblea", "C\u00e1mara")) +
  scale_y_continuous(expand = expansion(mult = c(.05, .15))) +
  labs(title = NULL,
       subtitle = "Apellidos ganadores \u00fanicos por per\u00edodo en los cargos con serie larga (conteo sin normalizar por elecciones ni curules)",
       x = NULL, y = "Apellidos ganadores \u00fanicos",
       caption = "Fuente: elaboraci\u00f3n propia.") +
  tema_tesis +
  theme(axis.text.x = element_text(angle = 20, hjust = 1))
guardar_plot(p_contraccion, "contraccion_competencia.png", ancho = 10, alto = 6)




# Origen: 03_model/scr/01_analisis_territorial_final_depurado.R, líneas 2248-2682 del respaldo previo.
# Objetos equivalentes a los nombres usados en el script anterior.
# Se crean para que las funciones de mapas y gráficas puedan usarlos fácilmente.
km_caribe <- resultados_regionales$caribe$km_df
km_antioquia <- resultados_regionales$antioquia$km_df
km_andina <- resultados_regionales$andina$km_df
km_pacifico <- resultados_regionales$pacifico$km_df
km_llanos <- resultados_regionales$llanos$km_df
km_amazonia <- resultados_regionales$amazonia$km_df

regiones_km <- list(
  caribe = list(km = km_caribe, filtro = "caribe", titulo = "Región Caribe"),
  antioquia = list(km = km_antioquia, filtro = "antioquia_eje_cafetero", titulo = "Región Antioquia-Eje Cafetero"),
  andina = list(km = km_andina, filtro = "andina_centro", titulo = "Región Andina Centro"),
  pacifico = list(km = km_pacifico, filtro = "pacifico", titulo = "Región Pacífico"),
  llanos = list(km = km_llanos, filtro = "llanos", titulo = "Región Llanos"),
  amazonia = list(km = km_amazonia, filtro = "amazonia", titulo = "Región Amazonía")
)

# ------------------------------------------------------------
# >>> CRISP-DM | INFRAESTRUCTURA — funciones de apoyo (gráficas)
#     Nota: se usan en la FASE 6 — DEPLOYMENT, ejecutada más adelante en este script
# ------------------------------------------------------------
# ============================================================
# 13. FUNCIONES GRÁFICAS
# ============================================================
# Todas las gráficas usan los modelos ya validados. Se separan en funciones para
# evitar duplicar código. Si quieres cambiar colores, títulos o tema, puedes hacerlo
# aquí y se actualiza todo el conjunto.
# ============================================================

colores_cluster <- c(
  "1" = "#4E79A7", "2" = "#E15759", "3" = "#59A14F",
  "4" = "#B07AA1", "5" = "#F28E2B", "6" = "#76B7B2",
  "7" = "#EDC948", "8" = "#9C755F", "9" = "#BAB0AC", "10" = "#AF7AA1"
)

guardar_plot <- function(plot_obj, nombre_archivo, ancho = 10, alto = 7) {
  if (guardar_graficas) {
    ggplot2::ggsave(
      filename = file.path(carpeta_resultados, nombre_archivo),
      plot = sin_textos_figura(plot_obj),
      width = ancho,
      height = alto,
      dpi = 300
    )
  }
  print(plot_obj)
}

graficar_pca_region <- function(resultado_region, titulo, n_etiquetas = 10) {
  scores <- as.data.frame(resultado_region$scores[, 1:min(2, ncol(resultado_region$scores)), drop = FALSE])
  if (ncol(scores) == 1) scores$PC2 <- 0
  names(scores)[1:2] <- c("PC1", "PC2")

  scores$primer_apellido <- rownames(resultado_region$mat)

  pca_df <- scores |>
    left_join(resultado_region$km_df, by = "primer_apellido")

  etiquetas <- pca_df |>
    slice_max(abs(PC1), n = n_etiquetas, with_ties = FALSE) |>
    bind_rows(pca_df |>
      slice_max(abs(PC2), n = n_etiquetas, with_ties = FALSE)) |>
    distinct(primer_apellido, .keep_all = TRUE)

  ggplot(pca_df, aes(x = PC1, y = PC2, color = factor(cluster))) +
    geom_point(size = 2.6, alpha = 0.85) +
    ggrepel::geom_text_repel(
      data = etiquetas,
      aes(label = primer_apellido),
      size = 3.2,
      color = "black",
      box.padding = 0.35,
      point.padding = 0.2,
      max.overlaps = 30,
      seed = semilla_modelos
    ) +
    scale_color_manual(values = colores_cluster, name = "Clúster") +
    labs(
      title = paste(titulo, "— PCA de apellidos ganadores"),
      subtitle = "Apellidos coloreados por clúster k-means final",
      x = "Componente principal 1",
      y = "Componente principal 2"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold"),
      panel.grid.minor = element_blank(),
      legend.position = "right"
    )
}

graficar_perfil_region <- function(region_id, cfg) {
  perfil <- perfil_clusters_regionales |>
    filter(region == region_id)

  ggplot(perfil, aes(x = factor(cluster), y = prop_votacion_promedio, fill = factor(cluster))) +
    geom_col(show.legend = FALSE, alpha = 0.9) +
    geom_text(aes(label = round(prop_votacion_promedio, 3)), vjust = -0.4, size = 3) +
    scale_fill_manual(values = colores_cluster) +
    labs(
      title = paste(cfg$titulo, "— Perfil promedio de clústeres"),
      subtitle = "Altura = proporción promedio de votación; etiqueta = promedio",
      x = "Clúster",
      y = "Proporción promedio de votación"
    ) +
    theme_minimal(base_size = 12) +
    theme(plot.title = element_text(face = "bold"))
}

graficar_tamano_region <- function(region_id, cfg) {
  perfil <- perfil_clusters_regionales |>
    filter(region == region_id)

  ggplot(perfil, aes(x = factor(cluster), y = n_apellidos, fill = tipo_cluster)) +
    geom_col(alpha = 0.9) +
    geom_text(aes(label = n_apellidos), vjust = -0.4, size = 3) +
    labs(
      title = paste(cfg$titulo, "— Tamaño de clústeres"),
      subtitle = "Permite detectar clústeres interpretables vs. posibles outliers",
      x = "Clúster",
      y = "Número de apellidos",
      fill = "Tipo de clúster"
    ) +
    theme_minimal(base_size = 12) +
    theme(plot.title = element_text(face = "bold"))
}

graficar_boxplot_region <- function(region_id, cfg) {
  datos <- ganadores_matriz_regional |>
    filter(region == cfg$filtro) |>
    left_join(cfg$km, by = "primer_apellido") |>
    filter(!is.na(cluster)) |>
    mutate(cluster = factor(cluster))

  ggplot(datos, aes(x = cluster, y = prop_votacion, fill = cluster)) +
    geom_boxplot(alpha = 0.85, outlier.alpha = 0.35, show.legend = FALSE) +
    scale_fill_manual(values = colores_cluster) +
    labs(
      title = paste(cfg$titulo, "— Distribución de votación por clúster"),
      x = "Clúster",
      y = "Proporción de votación"
    ) +
    theme_minimal(base_size = 12) +
    theme(plot.title = element_text(face = "bold"), panel.grid.minor = element_blank())
}

graficar_top_apellidos_region <- function(region_id, cfg, n_top = 10) {
  datos <- ganadores_matriz_regional |>
    filter(region == cfg$filtro) |>
    left_join(cfg$km, by = "primer_apellido") |>
    filter(!is.na(cluster))

  top <- datos |>
    group_by(cluster, primer_apellido) |>
    summarise(
      votacion_promedio = mean(prop_votacion, na.rm = TRUE),
      n_municipios = n_distinct(cod_mpio),
      .groups = "drop"
    ) |>
    group_by(cluster) |>
    slice_max(order_by = votacion_promedio, n = n_top, with_ties = FALSE) |>
    ungroup()

  ggplot(top, aes(
    x = votacion_promedio,
    y = reorder(primer_apellido, votacion_promedio),
    size = n_municipios,
    color = factor(cluster)
  )) +
    geom_point(alpha = 0.9) +
    facet_wrap(~ cluster, scales = "free_y") +
    scale_color_manual(values = colores_cluster, name = "Clúster") +
    labs(
      title = paste(cfg$titulo, "— Top apellidos por clúster"),
      x = "Proporción promedio de votación",
      y = "Apellido",
      size = "N° municipios"
    ) +
    theme_minimal(base_size = 11) +
    theme(plot.title = element_text(face = "bold"), panel.grid.minor = element_blank())
}

graficar_evolucion_region <- function(region_id, cfg) {
  datos <- ganadores_matriz_regional |>
    filter(region == cfg$filtro) |>
    left_join(cfg$km, by = "primer_apellido") |>
    filter(!is.na(cluster))

  evolucion <- datos |>
    group_by(fecha_eleccion, cluster) |>
    summarise(prop_promedio = mean(prop_votacion, na.rm = TRUE), .groups = "drop") |>
    mutate(cluster = factor(cluster))

  ggplot(evolucion, aes(x = fecha_eleccion, y = prop_promedio, color = cluster)) +
    geom_line(linewidth = 1) +
    geom_point(size = 2) +
    scale_color_manual(values = colores_cluster, name = "Clúster") +
    labs(
      title = paste(cfg$titulo, "— Evolución temporal de clústeres"),
      x = "Fecha de elección",
      y = "Proporción promedio de votación"
    ) +
    theme_minimal(base_size = 12) +
    theme(plot.title = element_text(face = "bold"), panel.grid.minor = element_blank())
}

# ------------------------------------------------------------
# >>> CRISP-DM | FASE 6 — DEPLOYMENT  (Tesis Cap. 7, §7.2)
# ------------------------------------------------------------
# ============================================================
# 14. MAPAS REGIONALES
# ============================================================
# El mapa asigna a cada municipio el clúster con mayor peso promedio de votación
# entre los apellidos observados. Esto no significa que todo el municipio pertenezca
# a una familia; significa que, dentro de la matriz analizada, ese clúster tiene
# mayor peso relativo promedio en ese territorio.
# ============================================================

imprimir_titulo("10. MAPAS REGIONALES")

mpio <- rio::import("01_import_data/input/geografia/db_sf_mpio.rds") |>
  sf::st_as_sf() |>
  select(cod_dpto, cod_mpio, geometry) |>
  mutate(
    cod_dpto = suppressWarnings(as.integer(cod_dpto)),
    cod_mpio = suppressWarnings(as.integer(cod_mpio))
  )

mapa_cluster_region <- function(mpio, datos, km_region, region_sel, titulo) {
  datos_region <- datos |>
    filter(region == region_sel)

  datos_region_cluster <- datos_region |>
    left_join(km_region, by = "primer_apellido")

  cluster_mpio <- datos_region_cluster |>
    filter(!is.na(cluster), !is.na(cod_mpio)) |>
    group_by(cod_mpio, cluster) |>
    summarise(peso = mean(prop_votacion, na.rm = TRUE), .groups = "drop") |>
    group_by(cod_mpio) |>
    slice_max(order_by = peso, n = 1, with_ties = FALSE) |>
    ungroup()

  mapa_region <- mpio |>
    semi_join(datos_region |>
      distinct(cod_mpio), by = "cod_mpio") |>
    left_join(cluster_mpio, by = "cod_mpio")

  dptos_region <- mapa_region |>
    group_by(cod_dpto) |>
    summarise(.groups = "drop")

  ggplot(mapa_region) +
    geom_sf(aes(fill = factor(cluster)), color = "white", linewidth = 0.05) +
    geom_sf(data = dptos_region, fill = NA, color = "white", linewidth = 0.45) +
    scale_fill_manual(
      values = colores_tablero(km_region$cluster, nucleo_mayor(km_region$cluster)),
      name = "Clúster",
      na.value = "#EFEFEF"
    ) +
    labs(
      title = titulo,
      subtitle = "Clúster dominante por municipio",
      caption = "Asignación según mayor peso promedio de votación"
    ) +
    theme_void() +
    theme(
      plot.title = element_text(face = "bold", size = 13),
      plot.subtitle = element_text(size = 10),
      plot.caption = element_text(size = 8),
      legend.position = "right",
      legend.title = element_text(size = 9),
      legend.text = element_text(size = 8)
    )
}

mapas_regionales <- purrr::imap(regiones_km, function(cfg, region_id) {
  mapa_cluster_region(
    mpio = mpio,
    datos = ganadores_matriz_regional,
    km_region = cfg$km,
    region_sel = cfg$filtro,
    titulo = cfg$titulo
  )
})

purrr::imap(mapas_regionales, ~ guardar_plot(.x, paste0("mapa_", .y, ".png"), ancho = 8, alto = 7))

# ------------------------------------------------------------
# >>> CRISP-DM | FASE 6 — DEPLOYMENT  (Tesis Cap. 7, §7.2-7.4)
# ------------------------------------------------------------
# ============================================================
# 15. GRÁFICAS REGIONALES DEL MODELO
# ============================================================
# Esta sección genera las gráficas finales en una secuencia interpretativa:
#   1. PCA: forma de la separación estadística.
#   2. Tamaño de clústeres: detección de outliers o núcleos reales.
#   3. Perfil promedio: peso electoral promedio por clúster.
#   4. Boxplot: distribución de la votación.
#   5. Top apellidos: actores más visibles por clúster.
#   6. Evolución temporal: dinámica de los clústeres por fecha.
# ============================================================

imprimir_titulo("11. GRÁFICAS REGIONALES")

pca_plots_regiones <- purrr::imap(resultados_regionales, function(res, region_id) {
  graficar_pca_region(res, config_regiones[[region_id]]$titulo)
})

purrr::imap(pca_plots_regiones, ~ guardar_plot(.x, paste0("pca_", .y, ".png"), ancho = 9, alto = 7))

plots_tamano <- purrr::imap(regiones_km, function(cfg, region_id) {
  graficar_tamano_region(region_id, cfg)
})

purrr::imap(plots_tamano, ~ guardar_plot(.x, paste0("tamano_cluster_", .y, ".png"), ancho = 8, alto = 6))

plots_perfil <- purrr::imap(regiones_km, function(cfg, region_id) {
  graficar_perfil_region(region_id, cfg)
})

purrr::imap(plots_perfil, ~ guardar_plot(.x, paste0("perfil_cluster_", .y, ".png"), ancho = 8, alto = 6))

plots_boxplot <- purrr::imap(regiones_km, function(cfg, region_id) {
  graficar_boxplot_region(region_id, cfg)
})

purrr::imap(plots_boxplot, ~ guardar_plot(.x, paste0("boxplot_votacion_", .y, ".png"), ancho = 8, alto = 6))

plots_top <- purrr::imap(regiones_km, function(cfg, region_id) {
  graficar_top_apellidos_region(region_id, cfg, n_top = 10)
})

purrr::imap(plots_top, ~ guardar_plot(.x, paste0("top_apellidos_", .y, ".png"), ancho = 10, alto = 8))

plots_evolucion <- purrr::imap(regiones_km, function(cfg, region_id) {
  graficar_evolucion_region(region_id, cfg)
})

purrr::imap(plots_evolucion, ~ guardar_plot(.x, paste0("evolucion_", .y, ".png"), ancho = 10, alto = 6))


# ------------------------------------------------------------
# MAPAS PROFESIONALES ANOTADOS: el mapa dice QUIÉN, no solo dónde
# (en la sección de mapas a la que pertenecen)
# ------------------------------------------------------------
for (nom_region in names(resultados_regionales)) {
  res <- resultados_regionales[[nom_region]]
  # CORRECCION v5: la clave de la lista de configuracion ("antioquia",
  # "andina") no coincide con el codigo de region de los datos
  # ("antioquia_eje_cafetero", "andina_centro"); hay que filtrar por
  # res$config$filtro o esos mapas salen en blanco.
  filtro_reg <- res$config$filtro
  if (is.null(filtro_reg) || is.na(filtro_reg)) filtro_reg <- nom_region
  datos_reg <- ganadores_matriz_regional |>
    filter(region == filtro_reg) |>
    left_join(res$km_df, by = "primer_apellido") |>
    filter(!is.na(cluster))
  if (nrow(datos_reg) == 0) {
    cat("AVISO: sin datos municipales para el mapa pro de", nom_region,
        "- filtro de region:", filtro_reg, "\n")
    next
  }
  cluster_mpio_pro <- datos_reg |>
    filter(!is.na(cod_mpio)) |>
    group_by(cod_mpio, cluster) |>
    summarise(peso = mean(prop_votacion, na.rm = TRUE), .groups = "drop") |>
    group_by(cod_mpio) |>
    slice_max(order_by = peso, n = 1, with_ties = FALSE) |>
    ungroup()
  mapa_reg_pro <- mpio |>
    semi_join(datos_reg |>
      distinct(cod_mpio), by = "cod_mpio") |>
    left_join(cluster_mpio_pro, by = "cod_mpio")
  dptos_reg_pro <- mapa_reg_pro |>
    group_by(cod_dpto) |>
    summarise(.groups = "drop")
  clusters_elite <- res$km_df |>
    filter(n_apellidos_cluster <= umbral_cluster_elite) |>
    distinct(cluster) |>
      pull(cluster)
  etiquetas_mapa <- zonas_elite_mapa(mapa_reg_pro, datos_reg,
                                     clusters_elite, top_n = 3, por = "conteo")
  p_mapa_pro <- mapa_con_leyenda_externa(
    mapa_reg_pro, dptos_reg_pro, etiquetas_mapa,
    subtitulo = paste0(res$config$titulo,
      " — municipio seg\u00fan cl\u00faster de mayor peso; cada n\u00famero es un cl\u00faster (apellidos dominantes en el panel derecho)"),
    fuente_txt = "Fuente: elaboraci\u00f3n propia; ganadores multicargo con HHI >= 0,25.")
  if (!is.null(p_mapa_pro)) {
    guardar_plot(p_mapa_pro, paste0("mapa_pro_", nom_region, ".png"),
                 ancho = 13, alto = 9)
  }
}

# ------------------------------------------------------------
# >>> CRISP-DM | FASE 6 — DEPLOYMENT (heatmap HHI por apellido x departamento)  (Tesis Cap. 7, §7.3)
#     Nota: limitado a los n_top_heatmap_territorial apellidos con mayor HHI, para legibilidad
# ------------------------------------------------------------

n_top_heatmap_territorial <- 30

apellidos_heatmap_territorial <- concentracion_apellidos |>
  filter(primer_apellido %in% apellidos_analisis$primer_apellido) |>
  arrange(desc(hhi)) |>
  slice_head(n = n_top_heatmap_territorial) |>
  pull(primer_apellido)

heatmap_hhi_territorial <- ganadores_final |>
  filter(primer_apellido %in% apellidos_heatmap_territorial, !is.na(cod_dpto)) |>
  group_by(primer_apellido, cod_dpto) |>
  summarise(victorias_dpto = n(), .groups = "drop") |>
  group_by(primer_apellido) |>
  mutate(prop_dpto = victorias_dpto / sum(victorias_dpto, na.rm = TRUE)) |>
  ungroup() |>
  left_join(catalogo_dptos, by = "cod_dpto")
guardar_tabla(heatmap_hhi_territorial, "22_heatmap_hhi_departamento_datos_territorial")

if (nrow(heatmap_hhi_territorial) > 0) {
  p_heatmap_hhi_territorial <- ggplot(
    heatmap_hhi_territorial,
    aes(x = nom_dpto_catalogo, y = primer_apellido, fill = prop_dpto)
  ) +
    geom_tile(color = "white") +
    scale_fill_gradient(low = "#f0f0f0", high = "#b2182b", name = "% victorias\nen el depto.") +
    labs(
      title = "Concentración de victorias por apellido y departamento — Territorial",
      x = NULL, y = NULL
    ) +
    theme_minimal(base_size = 8) +
    theme(axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5))

  # DESACTIVADO (solicitud): guardar_plot(p_heatmap_hhi_territorial, "heatmap_hhi_departamento_territorial.png", ancho = 12, alto = 10)
}



# Origen: 03_model/scr/01_analisis_territorial_final_depurado.R, líneas 2732-2777 del respaldo previo.
# ------------------------------------------------------------
# HEATMAP CURADO DEL HHI (reemplaza al desactivado): solo apellidos
# con HHI >= 0,25 (top 45 por victorias), filas ordenadas por
# departamento principal para revelar los bloques diagonales; los
# apellidos del cruce con Senado se marcan con "*" si el cruce
# existe de una corrida previa.
# ------------------------------------------------------------
ap_heat_cur <- concentracion_apellidos |>
  filter(hhi >= hhi_minimo) |>
  semi_join(apellidos_multicargo, by = "primer_apellido") |>
  arrange(desc(victorias_total)) |>
  slice_head(n = 45) |>
  arrange(dpto_principal, desc(hhi))
marca_cruce <- character(0)
ruta_cruce_prev <- file.path(carpeta_tablas, "24_cruce_senado_territorial.csv")
if (file.exists(ruta_cruce_prev)) {
  marca_cruce <- unique(utils::read.csv(ruta_cruce_prev,
                                        fileEncoding = "UTF-8")$primer_apellido)
}
niveles_heat <- ap_heat_cur |>
  mutate(etiqueta = if_else(primer_apellido %in% marca_cruce, paste0(primer_apellido, " *"), primer_apellido))
datos_heat_cur <- ganadores_final |>
  filter(primer_apellido %in% ap_heat_cur$primer_apellido, !is.na(cod_dpto)) |>
  count(primer_apellido, cod_dpto, name = "victorias") |>
  left_join(catalogo_dptos, by = "cod_dpto") |>
  group_by(primer_apellido) |>
  mutate(share = victorias / sum(victorias)) |>
  ungroup() |>
  left_join(niveles_heat |>
    select(primer_apellido, etiqueta),
            by = "primer_apellido") |>
  mutate(etiqueta = factor(etiqueta, levels = rev(niveles_heat$etiqueta)))
p_heat_cur <- ggplot(datos_heat_cur, aes(nom_dpto_catalogo, etiqueta, fill = share)) +
  geom_tile(color = "white", linewidth = .3) +
  scale_fill_gradient(low = "#F5F0EA", high = "#1F3B5C",
                      name = "Fracci\u00f3n de victorias", labels = scales::percent) +
  labs(title = NULL,
       subtitle = "Apellidos multicargo con HHI >= 0,25 (top 45 por victorias), ordenados por departamento principal; * apellidos del cruce con Senado",
       x = NULL, y = NULL,
       caption = "Fuente: elaboraci\u00f3n propia.") +
  tema_tesis +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 7),
        axis.text.y = element_text(size = 7),
        legend.position = "right")
guardar_plot(p_heat_cur, "heatmap_hhi_curado_territorial.png",
             ancho = 11, alto = 10)



# Origen: 03_model/scr/01_analisis_territorial_final_depurado.R, líneas 2800-2800 del respaldo previo.
if (exists("heatmap_hhi_territorial")) guardar_tabla(heatmap_hhi_territorial, "22_heatmap_hhi_departamento_datos_territorial")


# Origen: 03_model/scr/01_analisis_territorial_final_depurado.R, líneas 2804-2953 del respaldo previo.
# ============================================================
# CRUCE SENADO x TERRITORIAL, LÍNEA DE TIEMPO, DUMBBELL Y EMBUDO
# (van al final porque cruzan flujos: requieren las salidas del
#  Senado y la totalidad de los objetos de este script)
# ============================================================
imprimir_titulo("CRUCE SENADO x TERRITORIAL Y FIGURAS DE S\u00cdNTESIS")

ruta_sen_listado <- "03_model/output/02_senado_final_depurado_validacion/tablas/15_listado_apellidos_clusters_senado.csv"
ruta_sen_hhi     <- "03_model/output/02_senado_final_depurado_validacion/tablas/02_concentracion_hhi_senado.csv"
ruta_sen_base    <- "03_model/output/02_senado_final_depurado_validacion/tablas/00_base_senado_completa.csv"
if (file.exists(ruta_sen_listado) && file.exists(ruta_sen_hhi)) {
  regmap <- c(caribe = "Caribe", antioquia = "Antioquia_Eje",
              andina = "Andina_Centro", pacifico = "Pacifico",
              llanos = "Llanos", amazonia = "Amazonia")
  sen_listado <- utils::read.csv(ruta_sen_listado, fileEncoding = "UTF-8") |>
    as_tibble()
  sen_hhi <- utils::read.csv(ruta_sen_hhi, fileEncoding = "UTF-8") |>
    as_tibble() |>
      select(primer_apellido, hhi_senado = hhi)
  sen_apellidos <- sen_listado |>
    mutate(apellido = strsplit(as.character(apellidos), ",\\s*")) |>
    tidyr::unnest(apellido) |>
    transmute(modelo, cluster_senado = cluster,
              pequeno_senado = n_apellidos <= umbral_cluster_elite,
              primer_apellido = trimws(apellido))
  terr_small <- apellidos_clusters_regionales |>
    filter(n_apellidos_cluster <= umbral_cluster_elite) |>
    transmute(primer_apellido, region_terr = region,
              cluster_terr = cluster)
  cruce_senado_terr <- terr_small |>
    mutate(modelo = regmap[region_terr]) |>
    inner_join(sen_apellidos, by = c("primer_apellido", "modelo")) |>
    left_join(concentracion_apellidos |>
                select(primer_apellido, hhi_territorial = hhi),
              by = "primer_apellido") |>
    left_join(sen_hhi, by = "primer_apellido") |>
    left_join(apellidos_multicargo |>
      select(primer_apellido, cargos),
              by = "primer_apellido") |>
    arrange(desc(pequeno_senado), region_terr, primer_apellido)
  guardar_tabla(cruce_senado_terr, "24_cruce_senado_territorial")
  cat("\nApellidos en el cruce Senado x territorial:",
      n_distinct(cruce_senado_terr$primer_apellido), "\n")
  apellidos_cruce <- unique(cruce_senado_terr$primer_apellido)

  eventos_terr <- ganadores_matriz_regional |>
    filter(primer_apellido %in% apellidos_cruce) |>
    transmute(primer_apellido,
              anio = as.integer(format(fecha_eleccion, "%Y")),
              tipo_cargo) |>
    distinct()
  eventos <- eventos_terr
  if (file.exists(ruta_sen_base)) {
    sen_base <- utils::read.csv(ruta_sen_base, fileEncoding = "UTF-8") |>
      as_tibble()
    eventos_sen <- sen_base |>
      filter(primer_apellido %in% apellidos_cruce) |>
      transmute(primer_apellido,
                anio = as.integer(substr(as.character(fecha_eleccion), 1, 4)),
                tipo_cargo = "senado") |>
      distinct()
    eventos <- bind_rows(eventos, eventos_sen)
  }
  orden_ap <- eventos |>
    count(primer_apellido) |>
    arrange(n) |>
      pull(primer_apellido)
  df_tl <- eventos |>
    mutate(y_base = as.numeric(factor(primer_apellido, levels = orden_ap)),
           offset = (as.numeric(factor(tipo_cargo,
                     levels = names(pal_cargos))) - 3) * 0.15,
           y = y_base + offset)
  p_timeline <- ggplot(df_tl, aes(anio, y, color = tipo_cargo)) +
    geom_point(shape = 15, size = 2.6) +
    scale_y_continuous(breaks = seq_along(orden_ap), labels = orden_ap) +
    scale_x_continuous(breaks = seq(1960, 2025, 10)) +
    scale_color_manual(values = pal_cargos, name = "Cargo ganado / curul",
                       labels = c("Alcald\u00eda", "Asamblea", "C\u00e1mara",
                                  "Gobernaci\u00f3n", "Senado")) +
    labs(title = NULL,
         subtitle = "Cada cuadro es una elecci\u00f3n con victoria territorial o curul de Senado: persistencia y diversificaci\u00f3n de izquierda a derecha",
         x = "A\u00f1o de la elecci\u00f3n", y = NULL,
         caption = "Fuente: elaboraci\u00f3n propia a partir de ganadores territoriales y elegidos al Senado.") +
    tema_tesis +
    theme(panel.grid.major.y = element_line(color = "grey92"))
  guardar_plot(p_timeline, "timeline_clanes_cruce.png", ancho = 12, alto = 8)

  df_db <- cruce_senado_terr |>
    distinct(primer_apellido, hhi_territorial, hhi_senado) |>
    filter(!is.na(hhi_territorial), !is.na(hhi_senado)) |>
    mutate(primer_apellido = reorder(primer_apellido,
                                     (hhi_territorial + hhi_senado) / 2))
  p_dumbbell <- ggplot(df_db) +
    geom_segment(aes(x = hhi_senado, xend = hhi_territorial,
                     y = primer_apellido, yend = primer_apellido),
                 color = "grey70", linewidth = .8) +
    geom_point(aes(hhi_territorial, primer_apellido,
                   color = "HHI territorial"), size = 3.2) +
    geom_point(aes(hhi_senado, primer_apellido,
                   color = "HHI Senado"), size = 3.2) +
    geom_vline(xintercept = hhi_minimo, linetype = "dashed",
               color = col_corte, linewidth = .5) +
    scale_color_manual(values = c("HHI territorial" = "#1F3B5C",
                                  "HHI Senado" = "#E69F00"), name = NULL) +
    labs(title = NULL,
         subtitle = "Apellidos con doble pertenencia: la concentraci\u00f3n se sostiene en ambos niveles; l\u00ednea roja: umbral 0,25",
         x = "\u00cdndice de Herfindahl-Hirschman", y = NULL,
         caption = "Fuente: elaboraci\u00f3n propia.") +
    tema_tesis
  guardar_plot(p_dumbbell, "dumbbell_hhi_cruce.png", ancho = 10, alto = 6.5)
} else {
  cat("Salidas del Senado no encontradas; ejecute primero el flujo del Senado",
      "para generar el cruce, la l\u00ednea de tiempo y el dumbbell.\n")
}

n_cruce <- if (exists("cruce_senado_terr")) {
  n_distinct(cruce_senado_terr$primer_apellido)
} else NA_integer_
df_embudo <- tibble(
  etapa = c("Registros electorales depurados",
            "Registros de ganadores",
            "Apellidos ganadores \u00fanicos",
            "Apellidos multicargo (>= 2 cargos)",
            paste0("Multicargo con HHI >= ", hhi_minimo),
            "Cl\u00fasteres regionales identificados",
            "Apellidos en el cruce con Senado"),
  valor = c(nrow(base_total),
            nrow(ganadores_final),
            n_distinct(ganadores_final$primer_apellido),
            nrow(apellidos_multicargo),
            nrow(apellidos_analisis),
            nrow(distinct(apellidos_clusters_regionales, region, cluster)),
            n_cruce)
) |>
  filter(!is.na(valor)) |>
  mutate(etapa = factor(etapa, levels = rev(etapa)))
p_embudo <- ggplot(df_embudo, aes(valor, etapa)) +
  geom_col(fill = "#1F3B5C", width = .68) +
  geom_text(aes(label = format(valor, big.mark = ".", decimal.mark = ",")),
            hjust = -0.06, size = 3.3, color = "grey20") +
  scale_x_log10(expand = expansion(mult = c(0, .22)),
                labels = function(x) format(x, big.mark = ".",
                                            scientific = FALSE)) +
  labs(title = NULL,
       subtitle = "Embudo del flujo metodol\u00f3gico: de los registros depurados a los apellidos del cruce (escala log10)",
       x = "Cantidad (escala log10)", y = NULL,
       caption = "Fuente: elaboraci\u00f3n propia.") +
  tema_tesis
guardar_plot(p_embudo, "embudo_flujo_territorial.png", ancho = 10, alto = 6)



# Paneles trasladados literalmente desde 03_model/scr/01_analisis_territorial_final_depurado.R.
# Usan PCA, scores, clústeres y validaciones guardados por 03_model; no vuelven a ejecutar prcomp().
# ============================================================
# PANELES COMBINADOS DE VALIDACIÓN — FLUJO TERRITORIAL
# (facetas por modelo, estilo unificado; van aquí, junto al
#  bloque de modelamiento al que pertenecen)
# ============================================================
imprimir_titulo("PANELES COMBINADOS DE VALIDACI\u00d3N — FLUJO TERRITORIAL")

# ---- Panel de análisis paralelo (todas las regiones/modelos) ----
df_paralelo_panel <- purrr::imap_dfr(resultados_regionales, function(res, nom) {
  if (nrow(res$tabla_paralelo) == 0) return(NULL)
  n_max <- min(60, max(res$tabla_paralelo$comp))
  var_ac <- cumsum(res$pca$sdev^2) / sum(res$pca$sdev^2)
  n80 <- max(1, min(which(var_ac >= 0.80)))
  res$tabla_paralelo |>
    dplyr::filter(comp <= n_max) |>
    dplyr::mutate(titulo = res$config$titulo, n_ret = res$n_comp_usados, n80 = n80)
})
orden_panel_territorial <- vapply(resultados_regionales, function(res) as.character(res$config$titulo), character(1))
df_paralelo_panel <- df_paralelo_panel |>
  dplyr::mutate(titulo=factor(as.character(titulo), levels=orden_panel_territorial))
if (nrow(df_paralelo_panel) > 0) {
  et_par <- dplyr::distinct(df_paralelo_panel, titulo, n_ret, n80)
  p_paralelo_panel <- ggplot2::ggplot(df_paralelo_panel,
      ggplot2::aes(comp, valor, color = serie, linetype = serie)) +
    ggplot2::geom_line(linewidth = .55) + ggplot2::geom_point(size = .7) +
    ggplot2::geom_vline(data = et_par, ggplot2::aes(xintercept = n_ret + .5),
                        color = col_corte, linetype = "dashed") +
    ggplot2::geom_text(data = et_par,
                       ggplot2::aes(x = n_ret + 2, y = Inf,
                                    label = paste0("retenidos: ", n_ret,
                                                   " (80%: ", n80, ")")),
                       vjust = 1.4, hjust = 0, color = col_corte, size = 2.9,
                       inherit.aes = FALSE) +
    ggplot2::scale_color_manual(values = c(col_nulo, col_obs)) +
    ggplot2::facet_wrap(~titulo, scales = "free", ncol = 2) +
    ggplot2::labs(title = NULL,
                  subtitle = "Se retienen los componentes cuyo valor propio supera el del modelo nulo",
                  x = "N\u00famero de componente principal", y = "Valor propio",
                  color = NULL, linetype = NULL,
                  caption = "Fuente: psych::fa.parallel(), 100 permutaciones, set.seed(123).") +
    tema_tesis
  guardar_plot(p_paralelo_panel, "panel_analisis_paralelo_territorial.png",
               ancho = 12, alto = 13)
}

# ---- Panel de siluetas (facetas, una por región/modelo) ----
df_sil_panel <- purrr::imap_dfr(resultados_regionales, function(res, nom) {
  res$tabla_k |>
    dplyr::select(k, silueta_promedio) |>
    dplyr::mutate(titulo = res$config$titulo,
                  k_final = length(unique(res$km_df$cluster)))
})
df_sil_panel <- df_sil_panel |>
  dplyr::mutate(titulo=factor(as.character(titulo), levels=orden_panel_territorial))
et_sil <- dplyr::distinct(df_sil_panel, titulo, k_final)
p_sil_panel <- ggplot2::ggplot(df_sil_panel,
    ggplot2::aes(k, silueta_promedio)) +
  ggplot2::geom_line(color = col_obs, linewidth = .7) +
  ggplot2::geom_point(color = col_obs, size = 1.4) +
  ggplot2::geom_vline(data = et_sil, ggplot2::aes(xintercept = k_final),
                      color = col_corte, linetype = "dashed") +
  ggplot2::geom_text(data = et_sil,
                     ggplot2::aes(x = k_final + .3, y = Inf,
                                  label = paste0("k usado: ", k_final)),
                     vjust = 1.4, hjust = 0, color = col_corte, size = 2.9,
                     inherit.aes = FALSE) +
  ggplot2::facet_wrap(~titulo, scales = "free", ncol = 2) +
  ggplot2::labs(title = NULL,
                subtitle = "Silueta promedio por n\u00famero de cl\u00fasteres; l\u00ednea roja: k finalmente usado",
                x = "N\u00famero de cl\u00fasteres evaluado (k)", y = "Silueta promedio",
                caption = "Fuente: elaboraci\u00f3n propia; semilla 123, nstart = 50.") +
  tema_tesis
guardar_plot(p_sil_panel, "panel_siluetas_territorial.png", ancho = 11, alto = 12)

# ---- Panel del método del codo (facetas) ----
df_codo_panel <- purrr::imap_dfr(resultados_regionales, function(res, nom) {
  res$tabla_k |>
    dplyr::select(k, wss) |>
    dplyr::mutate(titulo = res$config$titulo, k_final = length(unique(res$km_df$cluster)))
})
df_codo_panel <- df_codo_panel |>
  dplyr::mutate(titulo=factor(as.character(titulo), levels=orden_panel_territorial))
et_codo <- dplyr::distinct(df_codo_panel, titulo, k_final)
p_codo_panel <- ggplot2::ggplot(df_codo_panel, ggplot2::aes(k, wss)) +
  ggplot2::geom_line(color = col_obs, linewidth = .7) +
  ggplot2::geom_point(color = col_obs, size = 1.4) +
  ggplot2::geom_vline(data = et_codo, ggplot2::aes(xintercept = k_final),
                      color = col_corte, linetype = "dashed") +
  ggplot2::facet_wrap(~titulo, scales = "free", ncol = 2) +
  ggplot2::labs(title = NULL,
                subtitle = "Suma de cuadrados intracl\u00faster (m\u00e9todo del codo); l\u00ednea roja: k usado",
                x = "N\u00famero de cl\u00fasteres evaluado (k)", y = "WSS",
                caption = "Fuente: elaboraci\u00f3n propia; semilla 123, nstart = 50.") +
  tema_tesis
guardar_plot(p_codo_panel, "panel_codo_territorial.png", ancho = 11, alto = 12)

# ---- Panel Gap Statistic (facetas; B = 200, puede tardar) ----
graficar_gap_panel <- TRUE
if (graficar_gap_panel) {
  df_gap_panel <- purrr::imap_dfr(resultados_regionales, function(res, nom) {
    if (nrow(res$tabla_gap) == 0) return(NULL)
    res$tabla_gap |>
      dplyr::mutate(titulo = res$config$titulo, k_final = length(unique(res$km_df$cluster)))
  })
  df_gap_panel <- df_gap_panel |>
    dplyr::mutate(titulo=factor(as.character(titulo), levels=orden_panel_territorial))
  if (nrow(df_gap_panel) > 0) {
    p_gap_panel <- ggplot2::ggplot(df_gap_panel, ggplot2::aes(k, gap)) +
      ggplot2::geom_ribbon(ggplot2::aes(ymin = gap - se, ymax = gap + se),
                           fill = col_obs, alpha = .15) +
      ggplot2::geom_line(color = col_obs, linewidth = .7) +
      ggplot2::geom_point(color = col_obs, size = 1.2) +
      ggplot2::geom_vline(ggplot2::aes(xintercept = k_final),
                          color = col_corte, linetype = "dashed") +
      ggplot2::facet_wrap(~titulo, scales = "free", ncol = 2) +
      ggplot2::labs(title = NULL,
                    subtitle = "Gap Statistic con banda de \u00b11 error est\u00e1ndar (B = 200); l\u00ednea roja: k usado",
                    x = "N\u00famero de cl\u00fasteres evaluado (k)", y = "Gap",
                    caption = "Fuente: elaboraci\u00f3n propia; semilla 123.") +
      tema_tesis
    guardar_plot(p_gap_panel, "panel_gap_territorial.png", ancho = 11, alto = 13)
  }
}

# ---- PCA profesional: núcleo gris + élites etiquetadas ----
for (nom_i in names(resultados_regionales)) {
  res <- resultados_regionales[[nom_i]]
  df_pca_pro <- tibble::tibble(
    primer_apellido = rownames(res$scores),
    PC1 = res$scores[, 1], PC2 = res$scores[, 2]) |>
    dplyr::left_join(res$km_df, by = "primer_apellido") |>
    dplyr::mutate(elite = n_apellidos_cluster <= 12,
                  cluster_f = factor(cluster))
  p_pca_pro <- ggplot2::ggplot(df_pca_pro, ggplot2::aes(PC1, PC2)) +
    ggplot2::geom_point(data = dplyr::filter(df_pca_pro, !elite),
                        color = col_nucleo_gris, size = 1.6, alpha = .7) +
    ggplot2::geom_point(data = dplyr::filter(df_pca_pro, elite),
                        ggplot2::aes(color = cluster_f), size = 2.6) +
    ggplot2::stat_ellipse(data = dplyr::filter(df_pca_pro, elite,
                                               n_apellidos_cluster >= 3),
                          ggplot2::aes(color = cluster_f),
                          linetype = "dashed", linewidth = .4,
                          show.legend = FALSE) +
    ggplot2::scale_color_manual(values = pal_okabe,
                                name = "Grupo peque\u00f1o con dominancia (cl\u00faster)") +
    ggplot2::labs(title = NULL,
                  subtitle = paste0(res$config$titulo,
                    " — n\u00facleo mayoritario en gris; grupos peque\u00f1os con dominancia en color"),
                  x = "Componente principal 1", y = "Componente principal 2",
                  caption = "Fuente: elaboraci\u00f3n propia; PCA + K-means, semilla 123.") +
    tema_tesis
  if (tiene_ggrepel) {
    p_pca_pro <- p_pca_pro +
      ggrepel::geom_text_repel(
        data = dplyr::filter(df_pca_pro, elite),
        ggplot2::aes(label = primer_apellido, color = cluster_f),
        size = 2.7, max.overlaps = 40, show.legend = FALSE,
        segment.color = "grey70", segment.size = .25)
  } else {
    p_pca_pro <- p_pca_pro +
      ggplot2::geom_text(data = dplyr::filter(df_pca_pro, elite),
                         ggplot2::aes(label = primer_apellido, color = cluster_f),
                         size = 2.5, vjust = -0.8, show.legend = FALSE)
  }
  guardar_plot(p_pca_pro, paste0("pca_pro_", nom_i, "_territorial.png"),
               ancho = 10, alto = 8)
}

# ---- Tamaño de clústeres con el lenguaje de la tesis ----
for (nom_i in names(resultados_regionales)) {
  res <- resultados_regionales[[nom_i]]
  df_tam <- res$km_df |>
    dplyr::distinct(cluster, n_apellidos_cluster) |>
    dplyr::mutate(tipo_graf = factor(clasificar_cluster_graf(n_apellidos_cluster),
                                     levels = niveles_tipo_graf))
  p_tam_pro <- ggplot2::ggplot(df_tam,
      ggplot2::aes(factor(cluster), n_apellidos_cluster, fill = tipo_graf)) +
    ggplot2::geom_col(width = .62) +
    ggplot2::geom_text(ggplot2::aes(label = n_apellidos_cluster),
                       vjust = -0.35, size = 3.2, color = "grey20") +
    ggplot2::scale_fill_manual(values = pal_tipo_cluster, name = NULL,
                               drop = FALSE) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, .12))) +
    ggplot2::labs(title = NULL,
                  subtitle = paste0(res$config$titulo,
                    " — n\u00facleo mayoritario frente a grupos peque\u00f1os con dominancia"),
                  x = "Cl\u00faster", y = "N\u00famero de apellidos",
                  caption = "Fuente: elaboraci\u00f3n propia.") +
    tema_tesis
  guardar_plot(p_tam_pro, paste0("tamano_pro_", nom_i, "_territorial.png"),
               ancho = 8, alto = 5.5)
}


if (guardar_graficas) sink()
