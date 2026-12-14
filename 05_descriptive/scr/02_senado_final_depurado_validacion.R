rm(list=ls())
source("00_packages.R")

# Bloques descriptivos originales de 03_model/scr/02_senado_final_depurado_validacion.R.
# Trasladados sin cambiar sus cálculos; conservan los encabezados y nombres originales.
# Primero ejecutar el análisis fuente (o el maestro) para guardar estos objetos.
options(stringsAsFactors = FALSE, scipen = 999)
set.seed(123)
load("03_model/output/02_senado_final_depurado_validacion/objetos_descriptivos.RData")

# Esta etapa solo grafica objetos ya estimados en 03_model.
guardar_graficas <- TRUE
generar_graficas <- TRUE
semilla_modelos <- 123

carpeta_resultados <- "05_descriptive/output/02_senado_final_depurado_validacion/graficas"
carpeta_tablas <- "05_descriptive/output/02_senado_final_depurado_validacion/tablas"
if (guardar_graficas) {
  dir.create(carpeta_resultados, recursive = TRUE, showWarnings = FALSE)
  dir.create(carpeta_tablas, recursive = TRUE, showWarnings = FALSE)
  sink(file.path(carpeta_tablas, "00_log_consola_completo.txt"), split = TRUE)
}

# Funciones y estilo originales compartidos con las figuras de validación.

# Origen: 03_model/scr/02_senado_final_depurado_validacion.R, líneas 69-82 del respaldo previo.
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


# Origen: 03_model/scr/02_senado_final_depurado_validacion.R, líneas 84-130 del respaldo previo.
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



# Origen: 03_model/scr/02_senado_final_depurado_validacion.R, líneas 383-400 del respaldo previo.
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


# Origen: 03_model/scr/02_senado_final_depurado_validacion.R, líneas 410-415 del respaldo previo.
imprimir_titulo <- function(txt) {
  cat("\n\n")
  cat("============================================================\n")
  cat(txt, "\n")
  cat("============================================================\n")
}


# Origen: 03_model/scr/02_senado_final_depurado_validacion.R, líneas 131-382 del respaldo previo.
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



# Origen: 03_model/scr/02_senado_final_depurado_validacion.R, líneas 1603-1627 del respaldo previo.
# ------------------------------------------------------------
# Distribución del HHI con el umbral marcado (Senado)
# ------------------------------------------------------------
df_hhi_sen <- concentracion_senado |>
  dplyr::mutate(estado = dplyr::if_else( hhi >= hhi_minimo, "Incluido (HHI >= 0,25)", "Excluido (HHI < 0,25)"))
p_hhi_sen <- ggplot2::ggplot(df_hhi_sen, ggplot2::aes(hhi, fill = estado)) +
  ggplot2::geom_histogram(binwidth = 0.05, boundary = 0,
                          color = "white", linewidth = .2) +
  ggplot2::geom_vline(xintercept = hhi_minimo, color = col_corte,
                      linetype = "dashed", linewidth = .7) +
  ggplot2::annotate("text", x = hhi_minimo + 0.02, y = Inf,
                    vjust = 1.5, hjust = 0,
                    label = paste0("Umbral anal\u00edtico: ", hhi_minimo),
                    color = col_corte, size = 3.3, fontface = "bold") +
  ggplot2::scale_fill_manual(
    values = c("Incluido (HHI >= 0,25)" = "#1F3B5C",
               "Excluido (HHI < 0,25)" = "grey70"), name = NULL) +
  ggplot2::labs(title = NULL,
    subtitle = "Apellidos elegidos al Senado: pese a la circunscripci\u00f3n nacional, la concentraci\u00f3n territorial es la norma (mediana 0,342)",
    x = "\u00cdndice de Herfindahl-Hirschman (concentraci\u00f3n departamental del peso de votaci\u00f3n)",
    y = "N\u00famero de apellidos",
    caption = "Fuente: elaboraci\u00f3n propia.") +
  tema_tesis
guardar_plot(p_hhi_sen, "distribucion_hhi_senado.png", ancho = 10, alto = 6)



# Origen: 03_model/scr/02_senado_final_depurado_validacion.R, líneas 1930-2434 del respaldo previo.
# ------------------------------------------------------------
# >>> CRISP-DM | INFRAESTRUCTURA TÉCNICA (no corresponde a una fase CRISP-DM específica)
#     Nota: objetos de compatibilidad con una versión anterior del script
# ------------------------------------------------------------
# ============================================================
# 10. OBJETOS DE COMPATIBILIDAD CON EL SCRIPT ANTERIOR
# ============================================================

res_senado_total <- if (!is.null(resultados_senado$Nacional)) {
  list(
    mat = resultados_senado$Nacional$mat,
    pca = resultados_senado$Nacional$pca,
    scores = resultados_senado$Nacional$scores,
    n_comp = resultados_senado$Nacional$n_comp_usados,
    titulo = resultados_senado$Nacional$config$titulo
  )
} else {
  NULL
}

km_senado_total <- if (!is.null(resultados_senado$Nacional)) {
  resultados_senado$Nacional$km_df |>
    dplyr::select(unidad = primer_apellido, cluster)
} else {
  NULL
}

resultados_regiones_senado <- resultados_senado[names(resultados_senado) != "Nacional"]
km_regiones_senado <- purrr::map(resultados_regiones_senado, ~ {
  .x$km_df |>
    dplyr::select(unidad = primer_apellido, cluster)
})

# Objetos con nombres cortos por si quieres consultar manualmente como en el script anterior.
km_caribe <- if (!is.null(km_regiones_senado$Caribe)) km_regiones_senado$Caribe |>
  dplyr::rename(primer_apellido = unidad) else NULL
km_antioquia <- if (!is.null(km_regiones_senado$Antioquia_Eje)) km_regiones_senado$Antioquia_Eje |>
  dplyr::rename(primer_apellido = unidad) else NULL
km_andina <- if (!is.null(km_regiones_senado$Andina_Centro)) km_regiones_senado$Andina_Centro |>
  dplyr::rename(primer_apellido = unidad) else NULL
km_pacifico <- if (!is.null(km_regiones_senado$Pacifico)) km_regiones_senado$Pacifico |>
  dplyr::rename(primer_apellido = unidad) else NULL
km_llanos <- if (!is.null(km_regiones_senado$Llanos)) km_regiones_senado$Llanos |>
  dplyr::rename(primer_apellido = unidad) else NULL
km_amazonia <- if (!is.null(km_regiones_senado$Amazonia)) km_regiones_senado$Amazonia |>
  dplyr::rename(primer_apellido = unidad) else NULL

# ------------------------------------------------------------
# >>> CRISP-DM | FASE 6 — DEPLOYMENT  (Tesis Cap. 7, §7.2-7.4)
# ------------------------------------------------------------
# ============================================================
# 11. GRÁFICAS SENADO
# ============================================================

if (generar_graficas) {

  imprimir_titulo("6. GRÁFICAS SENADO")

  colores_cluster <- c(
    "1"  = "#4E79A7", "2" = "#E15759", "3" = "#59A14F",
    "4"  = "#B07AA1", "5" = "#F28E2B", "6" = "#76B7B2",
    "7"  = "#EDC948", "8" = "#9C755F", "9" = "#BAB0AC", "10" = "#AF7AA1",
    "11" = "#86BCB6", "12" = "#FF9DA7", "13" = "#79706E", "14" = "#D37295",
    "15" = "#FABFD2", "16" = "#B6992D", "17" = "#499894", "18" = "#B07AA1",
    "19" = "#D4A6C8", "20" = "#8CD17D"
  )

  regiones_info <- list(
    Caribe        = list(filtro = "caribe",                 titulo = "Región Caribe"),
    Antioquia_Eje = list(filtro = "antioquia_eje_cafetero", titulo = "Región Antioquia-Eje Cafetero"),
    Andina_Centro = list(filtro = "andina_centro",          titulo = "Región Andina Centro"),
    Pacifico      = list(filtro = "pacifico",               titulo = "Región Pacífico"),
    Llanos        = list(filtro = "llanos",                 titulo = "Región Llanos"),
    Amazonia      = list(filtro = "amazonia",               titulo = "Región Amazonía")
  )

  cargar_mpio <- function() {
    tryCatch({
      rio::import("01_import_data/input/geografia/db_sf_mpio.rds") |>
        sf::st_as_sf() |>
        dplyr::select(cod_dpto, cod_mpio)
    }, error = function(e) {
      cat("No se pudo cargar db_sf_mpio.rds para mapas:", conditionMessage(e), "\n")
      NULL
    })
  }

  obtener_scores_2d <- function(res) {
    if (is.null(res)) return(NULL)

    if (ncol(res$scores) >= 2) {
      scores_df <- as.data.frame(res$scores[, 1:2, drop = FALSE])
    } else if (!is.null(res$pca$x) && ncol(res$pca$x) >= 2) {
      scores_df <- as.data.frame(res$pca$x[, 1:2, drop = FALSE])
    } else {
      scores_df <- as.data.frame(cbind(PC1 = res$scores[, 1], PC2 = 0))
    }

    colnames(scores_df)[1:2] <- c("PC1", "PC2")
    scores_df$primer_apellido <- rownames(res$mat)
    scores_df
  }

  mapa_cluster_senado <- function(mpio, datos, km_df, titulo, filtro_region = NULL) {
    if (is.null(mpio) || is.null(km_df)) return(NULL)

    datos_graf <- datos
    if (!is.null(filtro_region)) {
      datos_graf <- datos_graf |>
        dplyr::filter(region == filtro_region)
    }

    km_graf <- km_df |>
      dplyr::rename(primer_apellido = unidad)

    cluster_mpio <- datos_graf |>
      dplyr::left_join(km_graf, by = "primer_apellido") |>
      dplyr::filter(!is.na(cluster), !is.na(cod_mpio)) |>
      dplyr::group_by(cod_mpio, cluster) |>
      dplyr::summarise(peso = mean(prop_votacion, na.rm = TRUE), .groups = "drop") |>
      dplyr::group_by(cod_mpio) |>
      dplyr::slice_max(order_by = peso, n = 1, with_ties = FALSE) |>
      dplyr::ungroup()

    mapa_sf <- mpio |>
      dplyr::mutate(cod_mpio = as.character(cod_mpio)) |>
      dplyr::semi_join(
        datos_graf |>
          dplyr::distinct(cod_mpio) |>
          dplyr::mutate(cod_mpio = as.character(cod_mpio)),
        by = "cod_mpio"
      ) |>
      dplyr::left_join(
        cluster_mpio |>
          dplyr::mutate(cod_mpio = as.character(cod_mpio)),
        by = "cod_mpio"
      )

    dptos_sf <- mapa_sf |>
      dplyr::group_by(cod_dpto) |>
      dplyr::summarise(.groups = "drop")

    ggplot2::ggplot(mapa_sf) +
      ggplot2::geom_sf(ggplot2::aes(fill = factor(cluster)), color = "white", linewidth = 0.05) +
      ggplot2::geom_sf(data = dptos_sf, fill = NA, color = "white", linewidth = 0.45) +
      ggplot2::scale_fill_manual(values = colores_tablero(km_graf$cluster, nucleo_mayor(km_graf$cluster)), name = "Clúster", na.value = "#EFEFEF") +
      ggplot2::labs(
        title = titulo,
        subtitle = "Clúster dominante por municipio — Senado",
        caption = "Asignación según mayor peso promedio de votación"
      ) +
      ggplot2::theme_void() +
      ggplot2::theme(
        plot.title = ggplot2::element_text(face = "bold", size = 13),
        plot.subtitle = ggplot2::element_text(size = 10),
        plot.caption = ggplot2::element_text(size = 8),
        legend.position = "right",
        legend.title = ggplot2::element_text(size = 9),
        legend.text = ggplot2::element_text(size = 8)
      )
  }

  graficar_pca_senado <- function(res, km_df, titulo, n_etiquetas = 10) {
    if (is.null(res) || is.null(km_df)) return(NULL)

    scores_df <- obtener_scores_2d(res)
    km_graf <- km_df |>
      dplyr::rename(primer_apellido = unidad)

    pca_df <- scores_df |>
      dplyr::left_join(km_graf, by = "primer_apellido")

    etiquetas <- pca_df |>
      dplyr::slice_max(abs(PC1), n = n_etiquetas) |>
      dplyr::bind_rows(pca_df |>
        dplyr::slice_max(abs(PC2), n = n_etiquetas)) |>
      dplyr::distinct(primer_apellido, .keep_all = TRUE)

    ggplot2::ggplot(pca_df, ggplot2::aes(x = PC1, y = PC2, color = factor(cluster))) +
      ggplot2::geom_point(size = 2.6, alpha = 0.85) +
      ggrepel::geom_text_repel(
        data = etiquetas,
        ggplot2::aes(label = primer_apellido),
        size = 3.3,
        color = "black",
        box.padding = 0.35,
        point.padding = 0.2,
        max.overlaps = 30,
        seed = 123
      ) +
      ggplot2::scale_color_manual(values = colores_cluster, name = "Clúster") +
      ggplot2::labs(
        title = titulo,
        subtitle = "PCA de apellidos elegidos coloreado por clúster",
        x = "Componente principal 1",
        y = "Componente principal 2"
      ) +
      ggplot2::theme_minimal(base_size = 12) +
      ggplot2::theme(
        plot.title = ggplot2::element_text(face = "bold"),
        panel.grid.minor = ggplot2::element_blank(),
        legend.position = "right"
      )
  }

  graficar_perfil_senado <- function(datos, km_df, titulo, filtro_region = NULL) {
    if (is.null(km_df)) return(NULL)

    datos_graf <- datos
    if (!is.null(filtro_region)) {
      datos_graf <- datos_graf |>
        dplyr::filter(region == filtro_region)
    }

    km_graf <- km_df |>
      dplyr::rename(primer_apellido = unidad)

    perfil <- datos_graf |>
      dplyr::left_join(km_graf, by = "primer_apellido") |>
      dplyr::filter(!is.na(cluster)) |>
      dplyr::group_by(cluster) |>
      dplyr::summarise(
        prop_votacion_promedio = mean(prop_votacion, na.rm = TRUE),
        n_apellidos = dplyr::n_distinct(primer_apellido),
        n_municipios = dplyr::n_distinct(cod_mpio),
        hhi_promedio = mean(hhi, na.rm = TRUE),
        .groups = "drop"
      )

    p1 <- ggplot2::ggplot(perfil, ggplot2::aes(x = factor(cluster), y = prop_votacion_promedio)) +
      ggplot2::geom_col(fill = "#4E79A7") +
      ggplot2::geom_text(ggplot2::aes(label = round(prop_votacion_promedio, 3)), vjust = -0.5, size = 3) +
      ggplot2::labs(
        title = paste("Perfil de clústeres —", titulo),
        x = "Clúster", y = "Proporción promedio de votación"
      ) +
      ggplot2::theme_minimal()

    p2 <- ggplot2::ggplot(perfil, ggplot2::aes(x = factor(cluster), y = n_apellidos)) +
      ggplot2::geom_col(fill = "#59A14F") +
      ggplot2::geom_text(ggplot2::aes(label = n_apellidos), vjust = -0.5, size = 3) +
      ggplot2::labs(
        title = paste("Tamaño de clústeres —", titulo),
        x = "Clúster", y = "Número de apellidos"
      ) +
      ggplot2::theme_minimal()

    list(perfil = p1, tamanio = p2)
  }

  graficar_top_apellidos_senado <- function(datos, km_df, titulo, filtro_region = NULL, n_top = 10) {
    if (is.null(km_df)) return(NULL)

    datos_graf <- datos
    if (!is.null(filtro_region)) {
      datos_graf <- datos_graf |>
        dplyr::filter(region == filtro_region)
    }

    km_graf <- km_df |>
      dplyr::rename(primer_apellido = unidad)

    top_df <- datos_graf |>
      dplyr::left_join(km_graf, by = "primer_apellido") |>
      dplyr::filter(!is.na(cluster)) |>
      dplyr::group_by(cluster, primer_apellido) |>
      dplyr::summarise(
        votacion_promedio = mean(prop_votacion, na.rm = TRUE),
        n_municipios = dplyr::n_distinct(cod_mpio),
        hhi = dplyr::first(hhi),
        .groups = "drop"
      ) |>
      dplyr::group_by(cluster) |>
      dplyr::slice_max(order_by = votacion_promedio, n = n_top) |>
      dplyr::ungroup()

    ggplot2::ggplot(top_df, ggplot2::aes(
      x = votacion_promedio,
      y = stats::reorder(primer_apellido, votacion_promedio),
      size = n_municipios,
      color = factor(cluster)
    )) +
      ggplot2::geom_point() +
      ggplot2::facet_wrap(~ cluster, scales = "free_y") +
      ggplot2::scale_color_manual(values = colores_cluster) +
      ggplot2::labs(
        title = paste("Top apellidos por clúster —", titulo),
        x = "Proporción promedio de votación",
        y = "Apellido",
        size = "N° municipios",
        color = "Clúster"
      ) +
      ggplot2::theme_minimal(base_size = 11) +
      ggplot2::theme(
        plot.title = ggplot2::element_text(face = "bold"),
        panel.grid.minor = ggplot2::element_blank()
      )
  }

  # -----------------------------
  # Gráficas nacionales
  # -----------------------------

  imprimir_titulo("6.1. GRÁFICAS NACIONALES")

  mpio <- cargar_mpio()

  if (!is.null(km_senado_total) && !is.null(res_senado_total)) {
    guardar_plot(mapa_cluster_senado(
      mpio = mpio,
      datos = matriz_senado,
      km_df = km_senado_total,
      titulo = "Colombia — Clúster dominante por municipio — Senado"
    ), "mapa_nacional_senado.png", ancho = 9, alto = 9)

    guardar_plot(graficar_pca_senado(
      res = res_senado_total,
      km_df = km_senado_total,
      titulo = "PCA Nacional — Senado"
    ), "pca_nacional_senado.png")

    perfil_nac <- graficar_perfil_senado(
      datos = matriz_senado,
      km_df = km_senado_total,
      titulo = "Nacional"
    )
    guardar_plot(perfil_nac$perfil, "perfil_clusters_nacional_senado.png")
    guardar_plot(perfil_nac$tamanio, "tamano_clusters_nacional_senado.png")

    guardar_plot(graficar_top_apellidos_senado(
      datos = matriz_senado,
      km_df = km_senado_total,
      titulo = "Nacional"
    ), "top_apellidos_nacional_senado.png", ancho = 11, alto = 8)
  }

  # -----------------------------
  # Gráficas regionales
  # -----------------------------

  imprimir_titulo("6.2. GRÁFICAS REGIONALES")

  for (nombre_region in names(regiones_info)) {
    if (is.null(resultados_regiones_senado[[nombre_region]]) || is.null(km_regiones_senado[[nombre_region]])) next

    info <- regiones_info[[nombre_region]]
    cat("\nGenerando gráficas para", info$titulo, "\n")

    guardar_plot(mapa_cluster_senado(
      mpio = mpio,
      datos = matriz_senado,
      km_df = km_regiones_senado[[nombre_region]],
      titulo = paste(info$titulo, "— Clúster dominante por municipio — Senado"),
      filtro_region = info$filtro
    ), paste0("mapa_", nombre_region, "_senado.png"), ancho = 9, alto = 9)

    guardar_plot(graficar_pca_senado(
      res = resultados_regiones_senado[[nombre_region]],
      km_df = km_regiones_senado[[nombre_region]],
      titulo = paste("PCA — Senado —", info$titulo)
    ), paste0("pca_", nombre_region, "_senado.png"))

    perfil_reg <- graficar_perfil_senado(
      datos = matriz_senado,
      km_df = km_regiones_senado[[nombre_region]],
      titulo = info$titulo,
      filtro_region = info$filtro
    )
    guardar_plot(perfil_reg$perfil, paste0("perfil_clusters_", nombre_region, "_senado.png"))
    guardar_plot(perfil_reg$tamanio, paste0("tamano_clusters_", nombre_region, "_senado.png"))

    guardar_plot(graficar_top_apellidos_senado(
      datos = matriz_senado,
      km_df = km_regiones_senado[[nombre_region]],
      titulo = info$titulo,
      filtro_region = info$filtro
    ), paste0("top_apellidos_", nombre_region, "_senado.png"), ancho = 11, alto = 8)
  }
}


# ------------------------------------------------------------
# MAPAS PROFESIONALES ANOTADOS DEL SENADO: el mapa dice QUIÉN
# ------------------------------------------------------------
mpio_pro <- tryCatch(cargar_mpio(), error = function(e) NULL)
if (!is.null(mpio_pro) && inherits(mpio_pro, "sf")) {
  # v5: se generan para TODOS los modelos disponibles (antes solo cuatro);
  # con el filtro de region corregido ninguno sale en blanco.
  modelos_mapa_pro <- intersect(names(config_modelos_senado),
                                names(resultados_senado))
  for (nom_modelo in modelos_mapa_pro) {
    res <- resultados_senado[[nom_modelo]]
    # CORRECCION v5: el filtro debe usar el CODIGO de region del config
    # ("caribe", "pacifico", "antioquia_eje_cafetero"), no el nombre del
    # modelo ("Caribe", "Pacifico", "Antioquia_Eje"). Con el nombre del
    # modelo el filtro devolvia 0 filas y los mapas regionales salian en
    # blanco.
    filtro_reg <- config_modelos_senado[[nom_modelo]]$filtro_region
    datos_mod <- votos_municipio_senado |>
      dplyr::filter(primer_apellido %in% res$km_df$primer_apellido)
    if (!is.null(filtro_reg) && !is.na(filtro_reg)) {
      datos_mod <- datos_mod |>
        dplyr::filter(region == filtro_reg)
    }
    if (nrow(datos_mod) == 0) {
      cat("AVISO: sin datos municipales para el mapa pro de", nom_modelo,
          "- filtro de region:",
          if (is.null(filtro_reg) || is.na(filtro_reg)) "nacional" else filtro_reg,
          "\n")
      next
    }
    datos_mod <- datos_mod |>
      dplyr::left_join(res$km_df, by = "primer_apellido") |>
      dplyr::filter(!is.na(cluster))
    cluster_mpio_pro <- datos_mod |>
      dplyr::filter(!is.na(cod_mpio)) |>
      dplyr::group_by(cod_mpio, cluster) |>
      dplyr::summarise(peso = mean(prop_votacion, na.rm = TRUE),
                       .groups = "drop") |>
      dplyr::group_by(cod_mpio) |>
      dplyr::slice_max(order_by = peso, n = 1, with_ties = FALSE) |>
      dplyr::ungroup()
    mapa_mod_pro <- mpio_pro |>
      dplyr::semi_join(datos_mod |>
        dplyr::distinct(cod_mpio), by = "cod_mpio") |>
      dplyr::left_join(cluster_mpio_pro, by = "cod_mpio")
    dptos_mod_pro <- mapa_mod_pro |>
      dplyr::group_by(cod_dpto) |>
        dplyr::summarise(.groups = "drop")
    clusters_elite <- res$km_df |>
      dplyr::filter(n_apellidos_cluster <= umbral_cluster_elite) |>
      dplyr::distinct(cluster) |>
        dplyr::pull(cluster)
    etiquetas_mapa <- zonas_elite_mapa(mapa_mod_pro, datos_mod,
                                       clusters_elite, top_n = 3, por = "peso")
    p_mapa_pro <- mapa_con_leyenda_externa(
      mapa_mod_pro, dptos_mod_pro, etiquetas_mapa,
      subtitulo = paste0(res$config$titulo,
        " — municipio seg\u00fan cl\u00faster de mayor peso; cada n\u00famero es un cl\u00faster (apellidos dominantes en el panel derecho)"),
      fuente_txt = "Fuente: elaboraci\u00f3n propia; elegidos 2002-2022 con HHI >= 0,25.")
    if (!is.null(p_mapa_pro)) {
      guardar_plot(p_mapa_pro, paste0("mapa_pro_", nom_modelo, "_senado.png"),
                   ancho = 13, alto = 9)
    }
  }
}

# ------------------------------------------------------------
# >>> CRISP-DM | FASE 6 — DEPLOYMENT (heatmap HHI por apellido x departamento)  (Tesis Cap. 7, §7.3)
#     Nota: limitado a los n_top_heatmap_senado apellidos con mayor HHI, para legibilidad
# ------------------------------------------------------------

n_top_heatmap_senado <- 30

catalogo_dptos_heatmap <- tibble::tibble(
  cod_dpto = c(
    91, 5, 81, 88, 11, 13, 15, 17, 18, 19, 20, 27, 23, 25,
    94, 95, 41, 44, 47, 50, 52, 54, 86, 63, 66, 68, 70, 73,
    76, 97, 99, 85, 8
  ),
  nom_dpto_catalogo = c(
    "Amazonas", "Antioquia", "Arauca", "Archipiélago de San Andrés",
    "Bogotá D.C.", "Bolívar", "Boyacá", "Caldas", "Caquetá", "Cauca",
    "Cesar", "Chocó", "Córdoba", "Cundinamarca", "Guainía", "Guaviare",
    "Huila", "La Guajira", "Magdalena", "Meta", "Nariño",
    "Norte de Santander", "Putumayo", "Quindío", "Risaralda",
    "Santander", "Sucre", "Tolima", "Valle del Cauca", "Vaupés",
    "Vichada", "Casanare", "Atlántico"
  )
)

apellidos_heatmap_senado <- concentracion_senado |>
  dplyr::arrange(dplyr::desc(hhi)) |>
  dplyr::slice_head(n = n_top_heatmap_senado) |>
  dplyr::pull(primer_apellido)

heatmap_hhi_senado <- votos_municipio_senado |>
  dplyr::filter(primer_apellido %in% apellidos_heatmap_senado) |>
  dplyr::group_by(primer_apellido, cod_dpto) |>
  dplyr::summarise(peso_dpto = sum(prop_votacion, na.rm = TRUE), .groups = "drop") |>
  dplyr::group_by(primer_apellido) |>
  dplyr::mutate(prop_dpto = peso_dpto / sum(peso_dpto, na.rm = TRUE)) |>
  dplyr::ungroup() |>
  dplyr::left_join(catalogo_dptos_heatmap, by = "cod_dpto")
guardar_tabla(heatmap_hhi_senado, "16_heatmap_hhi_departamento_datos_senado")

if (nrow(heatmap_hhi_senado) > 0) {
  p_heatmap_hhi_senado <- ggplot2::ggplot(
    heatmap_hhi_senado,
    ggplot2::aes(x = nom_dpto_catalogo, y = primer_apellido, fill = prop_dpto)
  ) +
    ggplot2::geom_tile(color = "white") +
    ggplot2::scale_fill_gradient(low = "#f0f0f0", high = "#b2182b", name = "% votación\nen el depto.") +
    ggplot2::labs(
      title = "Concentración de votación por apellido y departamento — Senado",
      x = NULL, y = NULL
    ) +
    ggplot2::theme_minimal(base_size = 8) +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 90, hjust = 1, vjust = 0.5))

  # DESACTIVADO (solicitud): guardar_plot(p_heatmap_hhi_senado, "heatmap_hhi_departamento_senado.png", ancho = 12, alto = 10)
}



# Origen: 03_model/scr/02_senado_final_depurado_validacion.R, líneas 2442-2474 del respaldo previo.
# ------------------------------------------------------------
# HEATMAP CURADO DEL HHI — SENADO: HHI >= 0,25 (top 45 por peso),
# filas ordenadas por departamento principal (bloques diagonales)
# ------------------------------------------------------------
ap_heat_sen <- concentracion_senado |>
  dplyr::filter(hhi >= hhi_minimo) |>
  dplyr::arrange(dplyr::desc(peso_total)) |>
  dplyr::slice_head(n = 45) |>
  dplyr::arrange(dpto_principal, dplyr::desc(hhi))
datos_heat_sen <- votos_municipio_senado |>
  dplyr::filter(primer_apellido %in% ap_heat_sen$primer_apellido) |>
  dplyr::group_by(primer_apellido, cod_dpto) |>
  dplyr::summarise(peso = sum(votos, na.rm = TRUE), .groups = "drop") |>
  dplyr::group_by(primer_apellido) |>
  dplyr::mutate(share = peso / sum(peso)) |>
  dplyr::ungroup() |>
  dplyr::mutate(primer_apellido = factor(primer_apellido,
                levels = rev(ap_heat_sen$primer_apellido)))
p_heat_sen <- ggplot2::ggplot(datos_heat_sen,
    ggplot2::aes(factor(cod_dpto), primer_apellido, fill = share)) +
  ggplot2::geom_tile(color = "white", linewidth = .3) +
  ggplot2::scale_fill_gradient(low = "#F5F0EA", high = "#1F3B5C",
      name = "Fracci\u00f3n del peso", labels = scales::percent) +
  ggplot2::labs(title = NULL,
    subtitle = "Apellidos elegidos con HHI >= 0,25 (top 45 por peso), ordenados por departamento principal; eje x: c\u00f3digo DIVIPOLA del departamento",
    x = NULL, y = NULL,
    caption = "Fuente: elaboraci\u00f3n propia.") +
  tema_tesis +
  ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1, size = 7),
                 axis.text.y = ggplot2::element_text(size = 7),
                 legend.position = "right")
guardar_plot(p_heat_sen, "heatmap_hhi_curado_senado.png", ancho = 11, alto = 10)



# Origen: 03_model/scr/02_senado_final_depurado_validacion.R, líneas 2491-2491 del respaldo previo.
if (exists("heatmap_hhi_senado")) guardar_tabla(heatmap_hhi_senado, "16_heatmap_hhi_departamento_datos_senado")


# Paneles trasladados literalmente desde 03_model/scr/02_senado_final_depurado_validacion.R.
# Usan PCA, scores, clústeres y validaciones guardados por 03_model; no vuelven a ejecutar prcomp().
# ============================================================
# PANELES COMBINADOS DE VALIDACIÓN — SENADO
# (facetas por modelo, estilo unificado; van aquí, junto al
#  bloque de modelamiento al que pertenecen)
# ============================================================
imprimir_titulo("PANELES COMBINADOS DE VALIDACI\u00d3N — SENADO")

# ---- Panel de análisis paralelo (todas las regiones/modelos) ----
df_paralelo_panel <- purrr::imap_dfr(resultados_senado, function(res, nom) {
  if (nrow(res$tabla_paralelo) == 0) return(NULL)
  n_max <- min(60, max(res$tabla_paralelo$comp))
  var_ac <- cumsum(res$pca$sdev^2) / sum(res$pca$sdev^2)
  n80 <- max(1, min(which(var_ac >= 0.80)))
  res$tabla_paralelo |>
    dplyr::filter(comp <= n_max) |>
    dplyr::mutate(titulo = res$config$titulo, n_ret = res$n_comp_usados, n80 = n80)
})
orden_panel_senado <- vapply(resultados_senado, function(res) as.character(res$config$titulo), character(1))
df_paralelo_panel <- df_paralelo_panel |>
  dplyr::mutate(titulo=factor(as.character(titulo), levels=orden_panel_senado))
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
  guardar_plot(p_paralelo_panel, "panel_analisis_paralelo_senado.png",
               ancho = 12, alto = 13)
}

# ---- Panel de siluetas (facetas, una por región/modelo) ----
df_sil_panel <- purrr::imap_dfr(resultados_senado, function(res, nom) {
  res$tabla_k |>
    dplyr::select(k, silueta_promedio) |>
    dplyr::mutate(titulo = res$config$titulo,
                  k_final = length(unique(res$km_df$cluster)))
})
df_sil_panel <- df_sil_panel |>
  dplyr::mutate(titulo=factor(as.character(titulo), levels=orden_panel_senado))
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
guardar_plot(p_sil_panel, "panel_siluetas_senado.png", ancho = 11, alto = 12)

# ---- Panel del método del codo (facetas) ----
df_codo_panel <- purrr::imap_dfr(resultados_senado, function(res, nom) {
  res$tabla_k |>
    dplyr::select(k, wss) |>
    dplyr::mutate(titulo = res$config$titulo, k_final = length(unique(res$km_df$cluster)))
})
df_codo_panel <- df_codo_panel |>
  dplyr::mutate(titulo=factor(as.character(titulo), levels=orden_panel_senado))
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
guardar_plot(p_codo_panel, "panel_codo_senado.png", ancho = 11, alto = 12)

# ---- Panel Gap Statistic (facetas; B = 200, puede tardar) ----
graficar_gap_panel <- TRUE
if (graficar_gap_panel) {
  df_gap_panel <- purrr::imap_dfr(resultados_senado, function(res, nom) {
    if (nrow(res$tabla_gap) == 0) return(NULL)
    res$tabla_gap |>
      dplyr::mutate(titulo = res$config$titulo, k_final = length(unique(res$km_df$cluster)))
  })
  df_gap_panel <- df_gap_panel |>
    dplyr::mutate(titulo=factor(as.character(titulo), levels=orden_panel_senado))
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
    guardar_plot(p_gap_panel, "panel_gap_senado.png", ancho = 11, alto = 13)
  }
}

# ---- PCA profesional: núcleo gris + élites etiquetadas ----
for (nom_i in names(resultados_senado)) {
  res <- resultados_senado[[nom_i]]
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
  guardar_plot(p_pca_pro, paste0("pca_pro_", nom_i, "_senado.png"),
               ancho = 10, alto = 8)
}

# ---- Tamaño de clústeres con el lenguaje de la tesis ----
for (nom_i in names(resultados_senado)) {
  res <- resultados_senado[[nom_i]]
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
  guardar_plot(p_tam_pro, paste0("tamano_pro_", nom_i, "_senado.png"),
               ancho = 8, alto = 5.5)
}


if (guardar_graficas) sink()
