rm(list=ls())
source("00_packages.R")
# Las gráficas descriptivas de este original están en 05_descriptive/scr/02_senado_final_depurado_validacion.R.

# ============================================================
# ANÁLISIS DE CLÚSTERES POLÍTICO-ELECTORALES — SENADO
# Colombia | Elegidos + HHI nacional >= 0.25 | Incluye Senado 2022
# Versión final depurada: carga -> preparación -> HHI -> PCA -> validación -> modelos
# ============================================================
# Autor del proyecto: Cristian Camilo Ortega Carmona
# Propósito del script:
#   1. Cargar y homologar la base histórica de Senado y la base Senado 2022.
#   2. Conservar senadores elegidos, limpiar apellidos y consolidar votos.
#   3. Calcular la proporción municipal de votación por apellido elegido.
#   4. Filtrar apellidos con concentración territorial nacional HHI >= 0.25.
#   5. Construir matrices apellido x municipio para el análisis nacional y regional.
#   6. Aplicar PCA como reducción de dimensionalidad.
#   7. Estimar clústeres k-means nacionales y regionales.
#   8. Validar estadísticamente PCA y clústeres antes de guardar los objetos.
#   9. Guardar tablas y objetos para la etapa descriptiva.
#
# Nota metodológica:
#   En Senado se trabaja con apellidos de personas elegidas y se aplica un filtro
#   HHI para concentrarse en apellidos con huella territorial clara. A diferencia
#   de Presidencia, aquí sí tiene sentido usar HHI porque el objetivo es estudiar
#   concentración territorial de poder legislativo. La base 2022 reemplaza cualquier
#   registro histórico con la misma fecha electoral para evitar duplicaciones.
# ============================================================

# ------------------------------------------------------------
# >>> CRISP-DM | INFRAESTRUCTURA TÉCNICA (no corresponde a una fase CRISP-DM específica)
# ------------------------------------------------------------
# ============================================================
# 0. CONFIGURACIÓN GENERAL Y PAQUETES
# ============================================================

options(stringsAsFactors = FALSE, scipen = 999)
set.seed(123)

# Parámetros generales.
hhi_minimo <- 0.25
umbral_varianza_pca <- 0.80
semilla_modelos <- 123
n_boot_k <- 100
umbral_jaccard_k <- 0.60
n_iter_paralelo <- 100
n_boot_gap <- 200

# Controles de salida.
# Las tablas y los objetos del modelo se guardan en disco; las figuras se generan en 05_descriptive.



# ------------------------------------------------------------
# >>> EXPORTACIÓN DE TABLAS Y OBJETOS

#     Las gráficas se generan únicamente en 05_descriptive.
# ------------------------------------------------------------
guardar_resultados <- TRUE
carpeta_tablas     <- "03_model/output/02_senado_final_depurado_validacion/tablas"
if (guardar_resultados) {
  if (!dir.exists(carpeta_tablas))     dir.create(carpeta_tablas,     recursive = TRUE)
  sink(file.path(carpeta_tablas, "00_log_consola_completo.txt"), split = TRUE)
  cat("=== LOG COMPLETO DE CONSOLA - Senado ===\n")
  cat("Generado:", format(Sys.time()), "\n\n")
}

# Las funciones y el estilo gráfico de este original están en 05_descriptive.
guardar_tabla <- function(objeto_tabla, nombre_archivo) {
  if (!guardar_resultados) return(invisible(objeto_tabla))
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

# ------------------------------------------------------------
# >>> CRISP-DM | INFRAESTRUCTURA — funciones de apoyo (limpieza y homologación)
#     Nota: se usan en la FASE 3 — DATA PREPARATION, ejecutada más adelante en este script
# ------------------------------------------------------------
# ============================================================
# 1. FUNCIONES DE APOYO PARA LIMPIEZA Y HOMOLOGACIÓN
# ============================================================

imprimir_titulo <- function(txt) {
  cat("\n\n")
  cat("============================================================\n")
  cat(txt, "\n")
  cat("============================================================\n")
}

limpiar_texto <- function(x) {
  x <- as.character(x)
  x <- stringi::stri_trans_general(x, "Latin-ASCII")
  x <- stringr::str_to_upper(x)
  x <- stringr::str_squish(x)
  x
}

parsear_fecha_segura <- function(x) {
  suppressWarnings(as.Date(x))
}

normalizar_curules <- function(x) {
  if (is.numeric(x)) return(as.numeric(x))

  x_chr <- limpiar_texto(x)
  dplyr::case_when(
    x_chr %in% c("1", "SI", "S", "TRUE", "VERDADERO", "ELEGIDO", "ELECTO") ~ 1,
    x_chr %in% c("0", "NO", "N", "FALSE", "FALSO", "NO ELEGIDO", "NO ELECTO") ~ 0,
    TRUE ~ suppressWarnings(as.numeric(x_chr))
  )
}

# Mantiene reglas útiles si algún insumo viene con nombres o typos en lugar de apellido.
normalizar_apellido <- function(x) {
  x <- limpiar_texto(x)
  dplyr::case_when(
    x == "BETANCOUR" ~ "BETANCOURT",
    TRUE             ~ x
  )
}

asignar_region <- function(cod_dpto) {
  dplyr::case_when(
    cod_dpto %in% c(8, 13, 20, 23, 44, 47, 70, 88) ~ "caribe",
    cod_dpto %in% c(5, 17, 63, 66)                 ~ "antioquia_eje_cafetero",
    cod_dpto %in% c(11, 25, 15, 68, 54, 73, 41)    ~ "andina_centro",
    cod_dpto %in% c(27, 76, 19, 52)                ~ "pacifico",
    cod_dpto %in% c(50, 81, 85, 99)                ~ "llanos",
    cod_dpto %in% c(18, 86, 91, 94, 95, 97)        ~ "amazonia",
    TRUE                                           ~ "otros"
  )
}

cols_comunes <- c(
  "id_electoral", "tipo_eleccion", "fecha_eleccion",
  "cod_dpto", "nom_dpto", "cod_mpio", "nom_mpio",
  "codigo_partido", "primer_apellido", "segundo_apellido", "nombres",
  "votos", "curules", "tipo_cargo"
)

verificar_columnas <- function(df, cols, nombre_base) {
  faltantes <- setdiff(cols, names(df))
  if (length(faltantes) > 0) {
    stop(
      paste0(
        "La base '", nombre_base, "' no tiene estas columnas requeridas: ",
        paste(faltantes, collapse = ", ")
      ),
      call. = FALSE
    )
  }
  invisible(TRUE)
}

normalizar_base_senado <- function(df, nombre_base) {
  verificar_columnas(df, cols_comunes, nombre_base)

  df |>
    dplyr::select(dplyr::all_of(cols_comunes)) |>
    dplyr::mutate(
      id_electoral     = as.character(id_electoral),
      tipo_eleccion    = as.character(tipo_eleccion),
      fecha_eleccion   = parsear_fecha_segura(fecha_eleccion),
      cod_dpto         = suppressWarnings(as.integer(cod_dpto)),
      nom_dpto         = limpiar_texto(nom_dpto),
      cod_mpio         = suppressWarnings(as.integer(cod_mpio)),
      nom_mpio         = limpiar_texto(nom_mpio),
      codigo_partido   = as.character(codigo_partido),
      primer_apellido  = normalizar_apellido(primer_apellido),
      segundo_apellido = limpiar_texto(segundo_apellido),
      nombres          = limpiar_texto(nombres),
      votos            = suppressWarnings(as.numeric(votos)),
      curules          = normalizar_curules(curules),
      tipo_cargo       = "senado"
    )
}

importar_primera_ruta_existente <- function(rutas, nombre_base) {
  ruta <- rutas[file.exists(rutas)][1]
  if (is.na(ruta)) {
    stop(
      paste0(
        "No encontré la base '", nombre_base, "'. Revisé estas rutas: ",
        paste(rutas, collapse = " | ")
      ),
      call. = FALSE
    )
  }
  cat("Cargando", nombre_base, "desde:", ruta, "\n")
  rio::import(ruta)
}

# Suma votos cuando dos filas colapsan al mismo apellido después de limpiar.
deduplicar_votos <- function(df) {
  df |>
    dplyr::group_by(
      fecha_eleccion, cod_dpto, nom_dpto,
      cod_mpio, nom_mpio,
      primer_apellido,
      tipo_cargo, tipo_eleccion, id_electoral
    ) |>
    dplyr::summarise(
      votos            = sum(votos, na.rm = TRUE),
      segundo_apellido = dplyr::first(segundo_apellido),
      nombres          = dplyr::first(nombres),
      codigo_partido   = dplyr::first(codigo_partido),
      curules          = if (all(is.na(curules))) NA_real_ else max(curules, na.rm = TRUE),
      .groups = "drop"
    )
}

# ------------------------------------------------------------
# >>> CRISP-DM | INFRAESTRUCTURA — funciones de apoyo (PCA, k-means, validación estadística)
#     Nota: se usan en la FASE 4 — MODELING y FASE 5 — EVALUATION, ejecutadas más adelante en este script
# ------------------------------------------------------------
# ============================================================
# 2. FUNCIONES PARA PCA, K-MEANS Y VALIDACIÓN ESTADÍSTICA
# ============================================================

construir_matriz_apellido_mpio <- function(datos_modelo) {
  mat <- datos_modelo |>
    dplyr::filter(!is.na(cod_mpio), !is.na(primer_apellido)) |>
    dplyr::group_by(primer_apellido, cod_mpio) |>
    dplyr::summarise(valor = mean(prop_votacion, na.rm = TRUE), .groups = "drop") |>
    tidyr::pivot_wider(
      id_cols = primer_apellido,
      names_from = cod_mpio,
      values_from = valor,
      values_fill = 0
    ) |>
    tibble::column_to_rownames("primer_apellido") |>
    as.matrix()

  storage.mode(mat) <- "numeric"
  mat[!is.finite(mat)] <- 0
  mat <- mat[rowSums(mat, na.rm = TRUE) > 0, , drop = FALSE]

  if (ncol(mat) >= 2) {
    vars <- apply(mat, 2, var, na.rm = TRUE)
    vars[is.na(vars) | !is.finite(vars)] <- 0
    mat <- mat[, vars > 0, drop = FALSE]
  }

  mat
}

escalar_matriz <- function(mat) {
  mat_scaled <- scale(mat)
  mat_scaled[!is.finite(mat_scaled)] <- 0
  as.matrix(mat_scaled)
}

correlacion_segura <- function(mat_scaled) {
  R <- suppressWarnings(cor(mat_scaled, use = "pairwise.complete.obs"))
  R[is.na(R)] <- 0
  diag(R) <- 1

  tryCatch(
    psych::cor.smooth(R),
    error = function(e) R
  )
}

calcular_pca <- function(mat_scaled, umbral_var = 0.80) {
  pca_res <- prcomp(mat_scaled, center = FALSE, scale. = FALSE)
  importancia <- summary(pca_res)$importance
  var_acumulada <- importancia[3, ]

  idx <- which(var_acumulada >= umbral_var)
  n_comp_80 <- if (length(idx) == 0) ncol(pca_res$x) else min(idx)
  n_comp_80 <- min(n_comp_80, ncol(pca_res$x), max(1, nrow(mat_scaled) - 1))
  n_comp_80 <- max(1, n_comp_80)

  list(
    pca = pca_res,
    var_acumulada = var_acumulada,
    n_comp_80 = n_comp_80,
    scores_80 = as.matrix(pca_res$x[, 1:n_comp_80, drop = FALSE])
  )
}

calcular_componentes_paralelo <- function(mat_scaled, titulo) {
  resultado <- list(n_comp = NA_integer_, tabla = tibble::tibble())

  tryCatch({
    set.seed(semilla_modelos)
    ap <- psych::fa.parallel(
      mat_scaled,
      fa = "pc",
      n.iter = n_iter_paralelo,
      plot = FALSE,
      show.legend = FALSE,
      main = paste("Análisis paralelo —", titulo)
    )
    resultado$n_comp <- as.integer(ap$ncomp)
    n_max <- min(length(ap$pc.values), length(ap$pc.sim))
    resultado$tabla <- tibble::tibble(
      comp = rep(seq_len(n_max), 2),
      valor = c(ap$pc.values[seq_len(n_max)], ap$pc.sim[seq_len(n_max)]),
      serie = rep(c("Valores propios observados", "Modelo nulo (permutación)"), each = n_max)
    )
  }, error = function(e) {
    cat("Análisis paralelo con error en", titulo, ":", conditionMessage(e), "\n")
  })

  resultado
}
davies_bouldin_manual <- function(scores, cluster) {
  scores <- as.matrix(scores)
  ids <- sort(unique(cluster))
  if (length(ids) < 2) return(NA_real_)

  centroids <- do.call(
    rbind,
    lapply(ids, function(i) colMeans(scores[cluster == i, , drop = FALSE]))
  )

  s_i <- sapply(seq_along(ids), function(j) {
    pts <- scores[cluster == ids[j], , drop = FALSE]
    if (nrow(pts) <= 1) return(0)
    mean(sqrt(rowSums(sweep(pts, 2, centroids[j, ])^2)))
  })

  d_c <- as.matrix(dist(centroids))
  diag(d_c) <- Inf

  db <- mean(sapply(seq_along(ids), function(i) {
    max(sapply(setdiff(seq_along(ids), i), function(j) {
      (s_i[i] + s_i[j]) / d_c[i, j]
    }), na.rm = TRUE)
  }), na.rm = TRUE)

  round(db, 4)
}

evaluar_kmeans <- function(scores, k) {
  scores <- as.matrix(scores)

  if (nrow(scores) <= k || k < 2) {
    return(tibble::tibble(
      k = k,
      wss = NA_real_,
      calinski_harabasz = NA_real_,
      davies_bouldin = NA_real_,
      dunn = NA_real_,
      silueta_promedio = NA_real_,
      min_cluster = NA_integer_,
      max_cluster = NA_integer_,
      n_clusters_pequenos = NA_integer_
    ))
  }

  set.seed(semilla_modelos)
  km_obj <- kmeans(scores, centers = k, nstart = 50)
  d <- dist(scores)

  cs <- tryCatch(
    fpc::cluster.stats(d, km_obj$cluster),
    error = function(e) NULL
  )

  tamanos <- as.integer(table(km_obj$cluster))

  tibble::tibble(
    k = k,
    wss = km_obj$tot.withinss,
    calinski_harabasz = ifelse(is.null(cs), NA_real_, round(cs$ch, 4)),
    davies_bouldin = davies_bouldin_manual(scores, km_obj$cluster),
    dunn = ifelse(is.null(cs), NA_real_, round(cs$dunn, 4)),
    silueta_promedio = ifelse(is.null(cs), NA_real_, round(cs$avg.silwidth, 4)),
    min_cluster = min(tamanos),
    max_cluster = max(tamanos),
    n_clusters_pequenos = sum(tamanos < 3)
  )
}

seleccionar_k_recomendado <- function(tabla_k) {
  base <- tabla_k |>
    dplyr::filter(
      !is.na(calinski_harabasz),
      !is.na(davies_bouldin),
      !is.na(dunn),
      !is.na(silueta_promedio)
    )

  if (nrow(base) == 0) return(NA_integer_)

  base_rank <- base |>
    dplyr::mutate(
      rank_silueta = dplyr::min_rank(dplyr::desc(silueta_promedio)),
      rank_db = dplyr::min_rank(davies_bouldin),
      rank_dunn = dplyr::min_rank(dplyr::desc(dunn)),
      rank_ch = dplyr::min_rank(dplyr::desc(calinski_harabasz)),
      penalizacion_pequenos = n_clusters_pequenos * 2,
      puntaje_total = rank_silueta + rank_db + rank_dunn + rank_ch + penalizacion_pequenos
    ) |>
    dplyr::arrange(puntaje_total, n_clusters_pequenos, dplyr::desc(silueta_promedio), davies_bouldin)

  base_rank$k[1]
}

seleccionar_k_recomendado <- function(tabla_k) {
  base <- tabla_k[!is.na(tabla_k$silueta_promedio) & !is.na(tabla_k$davies_bouldin), , drop = FALSE]
  if (nrow(base) == 0) return(NA_integer_)
  admisibles <- base[!is.na(base$min_cluster) & base$min_cluster >= 3, , drop = FALSE]
  if (nrow(admisibles) == 0) admisibles <- base
  empatados <- admisibles[admisibles$silueta_promedio >= max(admisibles$silueta_promedio) - 0.02, , drop = FALSE]
  as.integer(empatados$k[order(empatados$davies_bouldin, -empatados$silueta_promedio)][1])
}

kmeans_cbi_tesis <- function(data, k) {
  km <- tryCatch(
    kmeans(data, centers = k, nstart = 50),
    error = function(e) kmeans(data, centers = k, nstart = 50, iter.max = 100, algorithm = "Lloyd")
  )
  list(result = km, nc = k, clusterlist = lapply(seq_len(k), function(i) km$cluster == i), partition = km$cluster, clustermethod = "kmeans")
}

estabilidad_por_k <- function(scores, k_candidatos) {
  purrr::map_dfr(k_candidatos, function(k) {
    cb <- tryCatch(
      fpc::clusterboot(
        as.matrix(scores), B = n_boot_k, bootmethod = "boot",
        clustermethod = kmeans_cbi_tesis, k = k,
        seed = semilla_modelos, count = FALSE, showplots = FALSE
      ),
      error = function(e) NULL
    )
    if (is.null(cb)) {
      return(tibble::tibble(k = k, jaccard_min_fuera_nucleo = NA_real_, n_clusters_inestables = NA_integer_, admisible_estabilidad = FALSE))
    }
    tam <- tabulate(cb$partition, cb$nc)
    jac <- cb$bootmean[-which.max(tam)]
    tibble::tibble(
      k = k,
      jaccard_min_fuera_nucleo = round(min(jac, na.rm = TRUE), 3),
      n_clusters_inestables = sum(is.na(jac) | jac < umbral_jaccard_k),
      admisible_estabilidad = all(!is.na(jac) & jac >= umbral_jaccard_k)
    )
  })
}

seleccionar_k_estabilidad <- function(tabla_k) {
  admisibles <- tabla_k$k[!is.na(tabla_k$admisible_estabilidad) & tabla_k$admisible_estabilidad]
  if (length(admisibles) == 0) return(as.integer(min(tabla_k$k)))
  as.integer(max(admisibles))
}

clasificar_fortaleza_validacion <- function(kmo, k_gap_1se, kw_prop_p, kw_mpios_p, min_cluster) {
  dplyr::case_when(
    !is.na(kmo) && kmo < 0.60 ~ "Cautela: KMO bajo",
    !is.na(min_cluster) && min_cluster < 3 ~ "Cautela: clúster pequeño / posible outlier",
    !is.na(k_gap_1se) && k_gap_1se == 1 ~ "Cautela: Gap sugiere k = 1",
    (!is.na(kw_prop_p) && kw_prop_p < 0.05) | (!is.na(kw_mpios_p) && kw_mpios_p < 0.05) ~ "Fuerte: diferencias sustantivas",
    TRUE ~ "Exploratorio"
  )
}

calcular_perfil_apellido <- function(datos_modelo) {
  datos_modelo |>
    dplyr::group_by(primer_apellido) |>
    dplyr::summarise(
      prop_media = mean(prop_votacion, na.rm = TRUE),
      prop_mediana = median(prop_votacion, na.rm = TRUE),
      votos_total = sum(votos, na.rm = TRUE),
      n_municipios = dplyr::n_distinct(cod_mpio),
      n_dptos = dplyr::n_distinct(cod_dpto),
      n_elecciones = dplyr::n_distinct(fecha_eleccion),
      .groups = "drop"
    )
}

validar_modelo_senado <- function(datos_modelo, nombre_modelo, titulo, k_candidatos, k_final = NA_integer_) {

  imprimir_titulo(paste("VALIDACIÓN —", titulo))

  mat <- construir_matriz_apellido_mpio(datos_modelo)

  if (nrow(mat) < 5 || ncol(mat) < 2) {
    cat("Modelo omitido por pocos registros o pocas columnas útiles:", titulo, "\n")
    return(NULL)
  }

  mat_scaled <- escalar_matriz(mat)
  R_segura <- correlacion_segura(mat_scaled)
  pca_obj <- calcular_pca(mat_scaled, umbral_varianza_pca)

  # -----------------------------
  # Validación PCA: KMO, Bartlett y análisis paralelo
  # -----------------------------

  kmo_val <- NA_real_
  kmo_cat <- NA_character_
  bartlett_p <- NA_real_
  n_comp_paralelo <- NA_integer_

  tryCatch({
    kmo_res <- psych::KMO(R_segura)
    kmo_val <- round(kmo_res$MSA, 3)
    kmo_cat <- dplyr::case_when(
      kmo_val >= 0.90 ~ "Excelente",
      kmo_val >= 0.80 ~ "Bueno",
      kmo_val >= 0.70 ~ "Aceptable",
      kmo_val >= 0.60 ~ "Mediocre",
      TRUE ~ "Inaceptable"
    )
    cat("KMO:", kmo_val, "[", kmo_cat, "]\n")
  }, error = function(e) {
    cat("KMO con error:", conditionMessage(e), "\n")
  })

  tryCatch({
    bt <- psych::cortest.bartlett(R_segura, n = nrow(mat_scaled))
    bartlett_p <- bt$p.value
    cat("Bartlett p:", round(bartlett_p, 6), "\n")
  }, error = function(e) {
    cat("Bartlett con error:", conditionMessage(e), "\n")
  })

  resultado_paralelo <- calcular_componentes_paralelo(mat_scaled, titulo)
  n_comp_paralelo <- resultado_paralelo$n_comp

  if (is.na(n_comp_paralelo) || n_comp_paralelo < 1) {
    n_comp_paralelo <- pca_obj$n_comp_80
  }

  n_comp_usados <- min(
    n_comp_paralelo,
    ncol(pca_obj$pca$x),
    max(1, nrow(mat_scaled) - 1)
  )
  n_comp_usados <- max(1, n_comp_usados)

  scores <- as.matrix(pca_obj$pca$x[, 1:n_comp_usados, drop = FALSE])
  scores[!is.finite(scores)] <- 0

  cat("Dimensiones matriz:", nrow(mat), "apellidos x", ncol(mat), "municipios\n")
  cat("Componentes PCA 80% varianza:", pca_obj$n_comp_80, "\n")
  cat("Componentes análisis paralelo:", n_comp_paralelo, "\n")
  cat("Componentes usados en modelo final:", n_comp_usados, "\n")

  # -----------------------------
  # Selección de k: Gap, NbClust y métricas internas
  # -----------------------------

  k_candidatos <- k_candidatos[k_candidatos < nrow(scores)]
  k_candidatos <- sort(unique(k_candidatos))

  if (length(k_candidatos) == 0) {
    cat("No hay suficientes apellidos para comparar k >= 2 en", titulo, "\n")
    return(NULL)
  }

  k_gap_1se <- NA_integer_
  k_gap_global <- NA_integer_
  k_nbclust <- NA_integer_
  tabla_gap <- tibble::tibble()

  # --- Codo / WSS: complementa a Gap Statistic y NbClust (Tesis Cap. 4, §4.3).
  #     Sin etiqueta de fase propia: queda dentro del mismo bloque de FASE 4/5. ---
  # Los valores WSS para el panel del codo se calculan en tabla_k.

  tryCatch({
    set.seed(semilla_modelos)
    gap_res <- cluster::clusGap(
      scores,
      FUN = kmeans,
      K.max = max(k_candidatos),
      B = n_boot_gap,
      nstart = 50,
      verbose = FALSE
    )

    k_gap_1se <- cluster::maxSE(
      gap_res$Tab[, "gap"],
      gap_res$Tab[, "SE.sim"],
      method = "Tibs2001SEmax"
    )

    k_gap_global <- which.max(gap_res$Tab[, "gap"])
    tabla_gap <- tibble::tibble(k = seq_len(nrow(gap_res$Tab)), gap = gap_res$Tab[, "gap"], se = gap_res$Tab[, "SE.sim"])
    cat("Gap Statistic 1-SE:", k_gap_1se, "\n")
    cat("Gap Statistic máximo global:", k_gap_global, "\n")

  }, error = function(e) {
    cat("Gap Statistic con error:", conditionMessage(e), "\n")
  })

  tryCatch({
    if (nrow(scores) <= 400 && length(k_candidatos) >= 2) {
      set.seed(semilla_modelos)
      nb <- suppressWarnings(
        NbClust::NbClust(
          data = scores,
          distance = "euclidean",
          min.nc = min(k_candidatos),
          max.nc = max(k_candidatos),
          method = "kmeans",
          index = "all"
        )
      )

      nb_vec <- as.integer(nb$Best.nc["Number_clusters", ])
      nb_vec <- nb_vec[!is.na(nb_vec)]
      nb_vec <- nb_vec[nb_vec >= min(k_candidatos) & nb_vec <= max(k_candidatos)]

      if (length(nb_vec) > 0) {
        k_nbclust <- as.integer(names(which.max(table(nb_vec))))
        cat("NbClust mayoría de índices:", k_nbclust, "\n")
        print(table(nb_vec))
      }
    } else {
      cat("NbClust omitido por tamaño n > 400 o por pocos k candidatos\n")
    }
  }, error = function(e) {
    cat("NbClust con error:", conditionMessage(e), "\n")
  })

  tabla_k <- purrr::map_dfr(k_candidatos, ~ evaluar_kmeans(scores, .x)) |>
    dplyr::mutate(modelo = nombre_modelo, titulo = titulo, .before = 1)

  tabla_k <- tabla_k |>
    dplyr::left_join(estabilidad_por_k(scores, k_candidatos), by = "k")
  k_recomendado_auto <- seleccionar_k_estabilidad(tabla_k)
  print(tabla_k[, c("k", "silueta_promedio", "min_cluster", "jaccard_min_fuera_nucleo", "n_clusters_inestables", "admisible_estabilidad")])
  k_final <- NA_integer_

  if (is.na(k_final) || is.null(k_final)) {
    k_usado <- k_recomendado_auto
  } else {
    k_usado <- as.integer(k_final)
  }

  if (is.na(k_usado) || !(k_usado %in% k_candidatos)) {
    k_usado <- ifelse(!is.na(k_recomendado_auto), k_recomendado_auto, min(k_candidatos))
  }

  cat("k recomendado automático:", k_recomendado_auto, "\n")
  cat("k final usado:", k_usado, "\n")
  print(tabla_k)

  # -----------------------------
  # Ajuste final de k-means
  # -----------------------------

  set.seed(semilla_modelos)
  km_obj <- kmeans(scores, centers = k_usado, nstart = 50)

  km_df <- tibble::tibble(
    primer_apellido = rownames(mat),
    cluster = as.integer(km_obj$cluster),
    modelo = nombre_modelo,
    titulo = titulo
  )

  tamanos_cluster <- km_df |>
    dplyr::count(cluster, name = "n_apellidos_cluster") |>
    dplyr::mutate(
      tipo_cluster = dplyr::if_else( n_apellidos_cluster < 3, "Atípico / posible outlier", "Núcleo interpretable" )
    )

  km_df <- km_df |>
    dplyr::left_join(tamanos_cluster, by = "cluster")

  # -----------------------------
  # Calidad interna del k final
  # -----------------------------

  d <- dist(scores)
  ch_val <- NA_real_
  dunn_val <- NA_real_
  sil_val <- NA_real_
  db_val <- NA_real_

  tryCatch({
    cs <- fpc::cluster.stats(d, km_obj$cluster)
    ch_val <- round(cs$ch, 4)
    dunn_val <- round(cs$dunn, 4)
    sil_val <- round(cs$avg.silwidth, 4)
    db_val <- davies_bouldin_manual(scores, km_obj$cluster)

    cat("Calinski-Harabasz:", ch_val, "\n")
    cat("Dunn:", dunn_val, "\n")
    cat("Silueta promedio:", sil_val, "\n")
    cat("Davies-Bouldin:", db_val, "\n")

  }, error = function(e) {
    cat("Calidad interna con error:", conditionMessage(e), "\n")
  })

  # -----------------------------
  # Estabilidad Bootstrap
  # -----------------------------

  estabilidad_resumen <- NULL

  tryCatch({
    if (nrow(scores) <= 400) {
      set.seed(semilla_modelos)
      estab <- clValid::clValid(
        scores,
        nClust = k_candidatos,
        clMethods = "kmeans",
        validation = "stability"
      )
      cat("Medidas de estabilidad APN, AD, ADM, FOM:\n")
      print(clValid::measures(estab))
      cat("k óptimo por estabilidad:\n")
      print(clValid::optimalScores(estab))
      estabilidad_resumen <- clValid::optimalScores(estab)
    } else {
      cat("Estabilidad omitida por tamaño n > 400\n")
    }
  }, error = function(e) {
    cat("Estabilidad Bootstrap con error:", conditionMessage(e), "\n")
  })

  # -----------------------------
  # Validación sustantiva: votación, cobertura territorial y HHI
  # -----------------------------

  df_perf <- calcular_perfil_apellido(datos_modelo) |>
    dplyr::left_join(concentracion_senado, by = "primer_apellido") |>
    dplyr::inner_join(km_df, by = "primer_apellido") |>
    dplyr::filter(!is.na(cluster))

  kw_prop_p <- NA_real_
  kw_mpios_p <- NA_real_
  kw_hhi_p <- NA_real_

  if (nrow(df_perf) >= 6 && dplyr::n_distinct(df_perf$cluster) >= 2) {
    tryCatch({
      kw_prop <- kruskal.test(prop_media ~ factor(cluster), data = df_perf)
      kw_prop_p <- kw_prop$p.value
      cat("Kruskal-Wallis prop_votacion p:", round(kw_prop_p, 6), "\n")

      if (dplyr::n_distinct(df_perf$cluster) > 2 && kw_prop_p < 0.05) {
        suppressMessages(
          dunn.test::dunn.test(
            df_perf$prop_media,
            factor(df_perf$cluster),
            method = "bonferroni",
            altp = TRUE
          )
        )
      }
    }, error = function(e) {
      cat("Kruskal prop_votacion con error:", conditionMessage(e), "\n")
    })

    tryCatch({
      kw_mpios <- kruskal.test(n_municipios ~ factor(cluster), data = df_perf)
      kw_mpios_p <- kw_mpios$p.value
      cat("Kruskal-Wallis n_municipios p:", round(kw_mpios_p, 6), "\n")
    }, error = function(e) {
      cat("Kruskal n_municipios con error:", conditionMessage(e), "\n")
    })

    tryCatch({
      kw_hhi <- kruskal.test(hhi ~ factor(cluster), data = df_perf)
      kw_hhi_p <- kw_hhi$p.value
      cat("Kruskal-Wallis HHI p:", round(kw_hhi_p, 6), "\n")
    }, error = function(e) {
      cat("Kruskal HHI con error:", conditionMessage(e), "\n")
    })
  }

  # -----------------------------
  # Tablas consolidadas
  # -----------------------------

  tabla_validacion <- tibble::tibble(
    modelo = nombre_modelo,
    titulo = titulo,
    n_apellidos = nrow(mat),
    n_municipios_variables = ncol(mat),
    n_comp_80_varianza = pca_obj$n_comp_80,
    n_comp_paralelo = n_comp_paralelo,
    n_comp_usados = n_comp_usados,
    k_recomendado_auto = k_recomendado_auto,
    k_final = k_usado,
    k_gap_1se = k_gap_1se,
    k_gap_global = k_gap_global,
    k_nbclust = k_nbclust,
    kmo = kmo_val,
    kmo_categoria = kmo_cat,
    bartlett_p = round(bartlett_p, 6),
    calinski_harabasz = ch_val,
    davies_bouldin = db_val,
    dunn = dunn_val,
    silueta_promedio = sil_val,
    min_cluster = min(tamanos_cluster$n_apellidos_cluster),
    max_cluster = max(tamanos_cluster$n_apellidos_cluster),
    kw_prop_p = round(kw_prop_p, 6),
    kw_municipios_p = round(kw_mpios_p, 6),
    kw_hhi_p = round(kw_hhi_p, 6),
    interpretacion = clasificar_fortaleza_validacion(
      kmo = kmo_val,
      k_gap_1se = k_gap_1se,
      kw_prop_p = kw_prop_p,
      kw_mpios_p = kw_mpios_p,
      min_cluster = min(tamanos_cluster$n_apellidos_cluster)
    )
  )

  apellidos_clusters <- km_df |>
    dplyr::transmute(
      modelo = nombre_modelo,
      titulo = titulo,
      cluster,
      tipo_cluster,
      n_apellidos_cluster,
      primer_apellido
    )

  # Perfil final de clústeres.
  # Nota: matriz_senado ya trae la columna hhi porque se une con concentracion_senado
  # después del filtro HHI. Por eso NO se vuelve a hacer left_join() aquí; hacerlo
  # duplicaría la columna como hhi.x/hhi.y y luego mean(hhi) fallaría.
  datos_perfil_cluster <- datos_modelo |>
    dplyr::inner_join(km_df, by = "primer_apellido")

  if (!("hhi" %in% names(datos_perfil_cluster))) {
    datos_perfil_cluster <- datos_perfil_cluster |>
      dplyr::left_join(concentracion_senado, by = "primer_apellido")
  }

  perfil_cluster <- datos_perfil_cluster |>
    dplyr::group_by(cluster, tipo_cluster, n_apellidos_cluster) |>
    dplyr::summarise(
      prop_votacion_promedio = mean(prop_votacion, na.rm = TRUE),
      prop_votacion_mediana = median(prop_votacion, na.rm = TRUE),
      hhi_promedio = mean(hhi, na.rm = TRUE),
      hhi_mediana = median(hhi, na.rm = TRUE),
      n_apellidos = dplyr::n_distinct(primer_apellido),
      n_municipios = dplyr::n_distinct(cod_mpio),
      n_dptos = dplyr::n_distinct(cod_dpto),
      n_elecciones = dplyr::n_distinct(fecha_eleccion),
      votos_total = sum(votos, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::mutate(modelo = nombre_modelo, titulo = titulo, .before = 1)

  list(
    config = list(nombre_modelo = nombre_modelo, titulo = titulo, k_candidatos = k_candidatos, k_final = k_usado),
    datos_modelo = datos_modelo,
    mat = mat,
    mat_scaled = mat_scaled,
    pca = pca_obj$pca,
    var_acumulada = pca_obj$var_acumulada,
    scores = scores,
    n_comp_usados = n_comp_usados,
    tabla_paralelo = resultado_paralelo$tabla,
    tabla_gap = tabla_gap,
    tabla_k = tabla_k,
    km_obj = km_obj,
    km_df = km_df,
    tamanos_cluster = tamanos_cluster,
    perfil_cluster = perfil_cluster,
    tabla_validacion = tabla_validacion,
    tabla_comparacion_k = tabla_k,
    apellidos_clusters = apellidos_clusters,
    estabilidad = estabilidad_resumen
  )
}

# ------------------------------------------------------------
# >>> CRISP-DM | FASE 2 — DATA UNDERSTANDING  (Tesis Cap. 2, §2.1-2.2)
# ------------------------------------------------------------
# ============================================================
# 3. CARGA DE LA BASE DE SENADO LIMPIA
# ============================================================

imprimir_titulo("1. CARGA DE BASE DE SENADO LIMPIA")

senado_limpio <- readRDS("02_prepare_data/output/10_limpieza_consolidada/senado.rds")

registrar_traza_senado <- function(antes, despues, paso, motivo) {
  resumir <- function(x) {
    if (!"tipo_cargo" %in% names(x)) x <- x |>
      dplyr::mutate(tipo_cargo="senado")
    if (!"n_origen" %in% names(x)) x <- x |>
      dplyr::mutate(n_origen=1)
    x |>
    dplyr::mutate(ano=as.integer(format(fecha_eleccion, "%Y"))) |>
    dplyr::group_by(tipo_cargo, ano) |>
    dplyr::summarise(filas=dplyr::n(), registros_origen=sum(n_origen, na.rm=TRUE), votos=sum(votos, na.rm=TRUE), .groups="drop")
  }
  entrada <- resumir(antes)
  salida_paso <- resumir(despues)
  registro <- dplyr::full_join(entrada, salida_paso, by=c("tipo_cargo", "ano"), suffix=c("_entrada", "_salida")) |>
    dplyr::mutate(dplyr::across(-c(tipo_cargo, ano), ~tidyr::replace_na(.x, 0)), paso=paso, motivo=motivo, naturaleza="filtro", diferencia_filas=filas_entrada-filas_salida, script="02_senado_final_depurado_validacion", etapa="03_model")
  data.table::fwrite(registro, "03_model/output/02_senado_final_depurado_validacion/trazabilidad.csv", append=file.exists("03_model/output/02_senado_final_depurado_validacion/trazabilidad.csv"), bom=!file.exists("03_model/output/02_senado_final_depurado_validacion/trazabilidad.csv"))
}

if (file.exists("03_model/output/02_senado_final_depurado_validacion/trazabilidad.csv")) file.remove("03_model/output/02_senado_final_depurado_validacion/trazabilidad.csv")
senado_elegidos <- senado_limpio |>
  dplyr::filter(curules == 1)
registrar_traza_senado(senado_limpio, senado_elegidos, "senado_elegidos", "Solo registros con curules == 1; NA no se interpreta como elegido")
senado_votos_positivos <- senado_elegidos |>
  dplyr::filter(votos > 0)
registrar_traza_senado(senado_elegidos, senado_votos_positivos, "senado_votos_positivos", "Registros individuales elegidos con voto positivo; principal exclusión anterior a 2002")

base_senado <- senado_votos_positivos |>
  dplyr::group_by(cod_mpio, fecha_eleccion) |>
  dplyr::mutate(votos_total_mpio=sum(votos, na.rm=TRUE), prop_votacion=dplyr::if_else(votos_total_mpio>0, votos/votos_total_mpio, 0)) |>
  dplyr::ungroup()

cat("Filas en base_senado:", nrow(base_senado), "\n")
cat("Apellidos elegidos únicos:", dplyr::n_distinct(base_senado$primer_apellido), "\n")
cat("Fechas electorales:", dplyr::n_distinct(base_senado$fecha_eleccion), "\n")

# Diagnósticos rápidos de limpieza.
imprimir_titulo("3.1. DIAGNÓSTICOS DE LIMPIEZA")

cat("Apellidos con tildes residuales — deberían ser cero filas:\n")
base_senado |>
  dplyr::distinct(primer_apellido) |>
  dplyr::filter(stringr::str_detect(primer_apellido, "[ÁÉÍÓÚÜÑ]")) |>
  print(n = Inf)

cat("\nTop 30 apellidos elegidos por número de registros:\n")
base_senado |>
  dplyr::count(primer_apellido, sort = TRUE) |>
  print(n = 30)

cat("\nRegistros por fecha de elección:\n")
base_senado |>
  dplyr::count(fecha_eleccion, sort = FALSE) |>
  print(n = Inf)

cat("\nDistribución por región:\n")
base_senado |>
  dplyr::count(region, sort = TRUE) |>
  print(n = Inf)

# --- Tabla adicional de cobertura (Tesis Cap. 2, §2.2 / Cap. 3, §3.2): las
#     dos tablas de arriba desagregan por fecha exacta y por región por
#     separado, pero no cruzadas. Esta las cruza y agrupa las fechas en
#     períodos históricos, que es lo que realmente se necesita para escribir
#     el capítulo (fecha por fecha son demasiadas filas para interpretar). ---

# Períodos históricos usados en todo el documento (coinciden con la lectura
# "Frente Nacional -> post-1991 -> período reciente" del Cap. 6, §6.4).
clasificar_periodo <- function(fecha) {
  anio <- as.integer(format(fecha, "%Y"))
  dplyr::case_when(
    is.na(anio)   ~ "Sin fecha",
    anio < 1958   ~ "Antes de 1958",
    anio <= 1974  ~ "Frente Nacional (1958-1974)",
    anio <= 1990  ~ "Transición (1975-1990)",
    anio <= 2002  ~ "Post-Constitución 1991 (1991-2002)",
    anio <= 2014  ~ "Consolidación (2003-2014)",
    TRUE          ~ "Período reciente (2015-2023)"
  )
}

niveles_periodo <- c(
  "Antes de 1958", "Frente Nacional (1958-1974)", "Transición (1975-1990)",
  "Post-Constitución 1991 (1991-2002)", "Consolidación (2003-2014)",
  "Período reciente (2015-2023)", "Sin fecha"
)

tabla_cobertura_senado_region_periodo <- base_senado |>
  dplyr::mutate(periodo = clasificar_periodo(fecha_eleccion)) |>
  dplyr::group_by(region, periodo) |>
  dplyr::summarise(
    n_registros = dplyr::n(),
    n_apellidos = dplyr::n_distinct(primer_apellido),
    n_elecciones = dplyr::n_distinct(fecha_eleccion),
    .groups = "drop"
  ) |>
  dplyr::mutate(periodo = factor(periodo, levels = niveles_periodo)) |>
  dplyr::arrange(region, periodo)

cat("\n--- Cobertura de Senado (elegidos) por región x período histórico ---\n")
print(tabla_cobertura_senado_region_periodo, n = Inf)


# ------------------------------------------------------------
# >>> CRISP-DM | FASE 3 — DATA PREPARATION  (Tesis Cap. 3, §3.4)
#     Nota: aquí se aplica el filtro HHI ≥ 0.25 (sí aplica en Senado, a diferencia de Presidencia)
# ------------------------------------------------------------
# ============================================================
# 6. VOTOS MUNICIPALES Y FILTRO HHI NACIONAL
# ============================================================

imprimir_titulo("3.2. VOTOS MUNICIPALES Y HHI NACIONAL")

votos_municipio_senado <- base_senado |>
  dplyr::filter(votos > 0, !is.na(cod_mpio), !is.na(cod_dpto)) |>
  dplyr::group_by(primer_apellido, fecha_eleccion, cod_dpto, cod_mpio) |>
  dplyr::summarise(
    votos = sum(votos, na.rm = TRUE),
    votos_total_mpio = dplyr::first(votos_total_mpio),
    prop_votacion = sum(votos, na.rm = TRUE) / dplyr::first(votos_total_mpio),
    region = dplyr::first(region),
    .groups = "drop"
  ) |>
  dplyr::mutate(
    prop_votacion = dplyr::if_else(is.finite(prop_votacion), prop_votacion, 0)
  )

# ------------------------------------------------------------------
# ¿POR QUÉ SE NECESITA EL FILTRO HHI? (Tesis Cap. 3, §3.4)
# ------------------------------------------------------------------
# El problema que resuelve el HHI:
#   Contar victorias o sumar votos por apellido NO distingue entre dos
#   situaciones muy distintas: (a) un apellido común en Colombia (ej.
#   "RODRIGUEZ", "GOMEZ", "GARCIA") que gana en muchos municipios de muchos
#   departamentos simplemente porque es un apellido frecuente en la
#   población, sin que eso implique ninguna familia política ni
#   transferencia de poder; y (b) un apellido que gana repetidamente en un
#   mismo departamento o un grupo pequeño de departamentos vecinos, lo cual sí
#   es compatible con la hipótesis de una élite política con base
#   territorial. Si el análisis solo contara victorias o votos totales, (a) y
#   (b) podrían verse idénticos con el mismo número de victorias, aunque
#   representen fenómenos completamente distintos. El HHI resuelve esto
#   porque no mide CUÁNTO gana un apellido, sino QUÉ TAN CONCENTRADAS están
#   esas victorias geográficamente.
#
# Cómo funciona (intuición):
#   HHI = suma de (proporción de victorias o votos en cada departamento)^2
#   - Un apellido con victorias repartidas por igual en, digamos, 20
#     departamentos (5% en cada uno) tiene un HHI muy bajo (~0.05): esta es
#     la firma de un apellido común, disperso por todo el país.
#   - Un apellido con el 90% de sus victorias concentradas en un solo
#     departamento tiene un HHI cercano a 0.81-1: esta es la firma de una
#     base territorial concentrada, compatible con una élite política local.
#   Elevar al cuadrado cada proporción (en vez de solo sumarlas) es lo que
#   hace que el índice premie la concentración: un departamento con 90% de
#   las victorias aporta 0.81 al índice, mientras que diez departamentos con
#   9% cada uno solo aportan 0.081 en total, aunque sumen el mismo 90%.
#
# Ejemplo numérico (ilustrativo, no son datos reales):
#   Apellido "COMÚN": victorias repartidas 4% en cada uno de 25 departamentos
#     -> HHI = 25 * (0.04)^2 = 0.04  (muy disperso -> queda FUERA del filtro)
#   Apellido "DINASTÍA": 70% de victorias en un departamento, el 30% restante
#     repartido en 3 departamentos vecinos (10% cada uno)
#     -> HHI = 0.70^2 + 3*(0.10)^2 = 0.49 + 0.03 = 0.52  (concentrado -> ENTRA)
#   Ambos podrían tener el mismo número total de victorias; lo que los
#   distingue es exclusivamente el HHI.
#
# Por qué el umbral es 0.25:
#   Es el mismo umbral que usan el Departamento de Justicia de EE.UU. (DOJ) y
#   la FTC para clasificar un mercado como "altamente concentrado" en el
#   análisis de fusiones empresariales (HHI >= 2500 en su escala de 0-10000,
#   equivalente a 0.25 en la escala de 0-1 usada aquí). Es una analogía
#   tomada prestada de la economía industrial, no un estándar diseñado para
#   ciencia política electoral -- por eso es importante decirlo
#   explícitamente en la tesis (Cap. 3, §3.4) como una decisión metodológica
#   justificada por convención, no como un valor derivado de la distribución
#   de los datos. Vale la pena mencionarlo también como limitación en el
#   Cap. 5, §5.5 (el umbral no se calibró contra los datos colombianos
#   específicamente).
# ------------------------------------------------------------------

# HHI nacional por apellido elegido.
# Se usa la suma de prop_votacion por departamento como peso territorial para no
# depender solo del tamaño poblacional bruto de cada departamento.
concentracion_senado <- votos_municipio_senado |>
  dplyr::group_by(primer_apellido, cod_dpto) |>
  dplyr::summarise(
    peso_dpto = sum(prop_votacion, na.rm = TRUE),
    votos_dpto = sum(votos, na.rm = TRUE),
    .groups = "drop"
  ) |>
  dplyr::group_by(primer_apellido) |>
  dplyr::mutate(
    peso_total = sum(peso_dpto, na.rm = TRUE),
    votos_total = sum(votos_dpto, na.rm = TRUE),
    prop_dpto = dplyr::if_else(peso_total > 0, peso_dpto / peso_total, 0)
  ) |>
  dplyr::summarise(
    hhi = sum(prop_dpto^2, na.rm = TRUE),
    n_dptos = dplyr::n_distinct(cod_dpto),
    peso_total = dplyr::first(peso_total),
    votos_total = dplyr::first(votos_total),
    dpto_principal = cod_dpto[which.max(peso_dpto)],
    pct_dpto_ppal = max(prop_dpto, na.rm = TRUE),
    .groups = "drop"
  ) |>
  dplyr::arrange(dplyr::desc(hhi))

cat("Resumen HHI Senado:\n")
print(summary(concentracion_senado$hhi))

apellidos_hhi_senado <- concentracion_senado |>
  dplyr::filter(hhi >= hhi_minimo) |>
  dplyr::arrange(dplyr::desc(hhi))

cat("\nApellidos con HHI >=", hhi_minimo, ":", nrow(apellidos_hhi_senado), "\n")
print(apellidos_hhi_senado, n = Inf)

# --- ¿Quiénes quedaron por fuera del filtro HHI, y dónde/cuándo? (Tesis Cap.
#     3, §3.4): el cat() de arriba solo da el conteo antes/después, sin decir
#     qué apellidos se excluyeron ni por qué. Estas tablas lo hacen explícito
#     -- fundamental para poder defender el filtro en la sustentación. ---

apellidos_excluidos_hhi_senado <- concentracion_senado |>
  dplyr::filter(hhi < hhi_minimo) |>
  dplyr::mutate(region_dpto_principal = asignar_region(dpto_principal)) |>
  dplyr::select(
    primer_apellido, hhi, n_dptos, dpto_principal, region_dpto_principal,
    pct_dpto_ppal, votos_total
  ) |>
  dplyr::arrange(dplyr::desc(hhi))

cat("\n--- Apellidos elegidos EXCLUIDOS por HHI < ", hhi_minimo,
    " (de más cerca del umbral a menos) ---\n")
print(apellidos_excluidos_hhi_senado, n = Inf)

tabla_excluidos_senado_por_region <- apellidos_excluidos_hhi_senado |>
  dplyr::count(region_dpto_principal, sort = TRUE) |>
  dplyr::mutate(pct = round(100 * n / sum(n), 1))

cat("\n--- Excluidos por HHI, agrupados por región del dpto. principal (Senado) ---\n")
print(tabla_excluidos_senado_por_region, n = Inf)

tabla_excluidos_senado_por_periodo <- votos_municipio_senado |>
  dplyr::filter(primer_apellido %in% apellidos_excluidos_hhi_senado$primer_apellido) |>
  dplyr::mutate(periodo = clasificar_periodo(fecha_eleccion)) |>
  dplyr::group_by(periodo) |>
  dplyr::summarise(
    n_registros = dplyr::n(),
    n_apellidos = dplyr::n_distinct(primer_apellido),
    .groups = "drop"
  ) |>
  dplyr::mutate(periodo = factor(periodo, levels = niveles_periodo)) |>
  dplyr::arrange(periodo)

cat("\n--- Registros de excluidos por HHI, por período histórico (Senado) ---\n")
print(tabla_excluidos_senado_por_periodo, n = Inf)

# Chequeo de sanidad: compara incluidos vs. excluidos en las mismas métricas.
# Si el filtro funciona como se espera, los excluidos deben tener HHI bajo
# (dispersos en más departamentos) y NO necesariamente menos votos totales
# -- si tuvieran menos votos Y menos HHI, el filtro podría estar confundiendo
# concentración territorial con relevancia electoral, que son cosas distintas.
tabla_comparacion_senado_incluidos_excluidos <- concentracion_senado |>
  dplyr::mutate(estado = dplyr::if_else(hhi >= hhi_minimo, "Incluido (HHI alto)", "Excluido (HHI bajo)")) |>
  dplyr::group_by(estado) |>
  dplyr::summarise(
    n_apellidos = dplyr::n(),
    hhi_promedio = round(mean(hhi), 3),
    hhi_mediana = round(median(hhi), 3),
    n_dptos_promedio = round(mean(n_dptos), 1),
    votos_total_promedio = round(mean(votos_total), 0),
    .groups = "drop"
  )

cat("\n--- Comparación incluidos vs. excluidos por el filtro HHI (Senado) ---\n")
print(tabla_comparacion_senado_incluidos_excluidos, n = Inf)


matriz_senado <- votos_municipio_senado |>
  dplyr::filter(
    primer_apellido %in% apellidos_hhi_senado$primer_apellido,
    region != "otros"
  ) |>
  dplyr::left_join(concentracion_senado, by = "primer_apellido")

cat("\nMatriz Senado después del filtro HHI:\n")
matriz_senado |>
  dplyr::group_by(region) |>
  dplyr::summarise(
    n_apellidos = dplyr::n_distinct(primer_apellido),
    n_mpios = dplyr::n_distinct(cod_mpio),
    n_dptos = dplyr::n_distinct(cod_dpto),
    .groups = "drop"
  ) |>
  print(n = Inf)

# --- Misma lógica de la tabla anterior, pero sobre matriz_senado (ya filtrada
#     por HHI >= hhi_minimo): así se ve qué región pierde más peso relativo
#     con el filtro, y en qué período. ---

tabla_matriz_senado_region_periodo <- matriz_senado |>
  dplyr::mutate(periodo = clasificar_periodo(fecha_eleccion)) |>
  dplyr::group_by(region, periodo) |>
  dplyr::summarise(
    n_apellidos = dplyr::n_distinct(primer_apellido),
    n_mpios = dplyr::n_distinct(cod_mpio),
    .groups = "drop"
  ) |>
  dplyr::mutate(periodo = factor(periodo, levels = niveles_periodo)) |>
  dplyr::arrange(region, periodo)

cat("\n--- Matriz Senado (post-HHI) por región x período histórico ---\n")
print(tabla_matriz_senado_region_periodo, n = Inf)


# ------------------------------------------------------------
# >>> CRISP-DM | FASE 4 — MODELING (configuración previa)  (Tesis Cap. 4, §4.1)
# ------------------------------------------------------------
# ============================================================
# 7. CONFIGURACIÓN DE MODELOS NACIONALES Y REGIONALES
# ============================================================
# k_final revisado tras el análisis de métricas por k:
#  - Nacional: fijado en 6 (antes selección automática = 10). La silueta cae
#    con k altos y el modelo nacional no tiene estructura fuerte; k=6 conserva
#    interpretabilidad regional sin exprimir una partición débil.
#  - Caribe: bajado de 10 a 7. A k=10 aparecían clústeres unitarios (singletons);
#    k=7 da el mejor Davies-Bouldin, mínimo de 3 apellidos por clúster y silueta
#    casi idéntica (0,758 vs 0,794), evitando outliers de un solo apellido.
#  - Antioquia_Eje (7), Andina (2), Pacífico (2), Llanos (2), Amazonía (2): sin cambios.
# Para modificar cualquiera, cambia k_final por el número deseado (NA = automático).
# ============================================================

config_modelos_senado <- list(
  Nacional = list(
    filtro_region = NA_character_,
    titulo = "Senado — Total nacional",
    k_candidatos = 2:8,
    k_final = 6L
  ),
  Caribe = list(
    filtro_region = "caribe",
    titulo = "Senado — Región Caribe",
    k_candidatos = 2:8,
    k_final = 7
  ),
  Antioquia_Eje = list(
    filtro_region = "antioquia_eje_cafetero",
    titulo = "Senado — Antioquia-Eje Cafetero",
    k_candidatos = 2:8,
    k_final = 7
  ),
  Andina_Centro = list(
    filtro_region = "andina_centro",
    titulo = "Senado — Región Andina Centro",
    k_candidatos = 2:8,
    k_final = 2
  ),
  Pacifico = list(
    filtro_region = "pacifico",
    titulo = "Senado — Región Pacífico",
    k_candidatos = 2:8,
    k_final = 2
  ),
  Llanos = list(
    filtro_region = "llanos",
    titulo = "Senado — Región Llanos",
    k_candidatos = 2:8,
    k_final = 2
  ),
  Amazonia = list(
    filtro_region = "amazonia",
    titulo = "Senado — Región Amazonía",
    k_candidatos = 2:8,
    k_final = 2
  )
)

# ------------------------------------------------------------
# >>> CRISP-DM | FASE 4 — MODELING + FASE 5 — EVALUATION (fusionadas)  (Tesis Cap. 4 §4.2-4.6 / Cap. 5 §5.1-5.3)
#     Nota: validar_modelo_senado() ejecuta PCA, k-means y validación estadística en un mismo paso por modelo/región
# ------------------------------------------------------------
# ============================================================
# 8. MODELOS Y VALIDACIÓN ESTADÍSTICA
# ============================================================


# Bloque trasladado a 05_descriptive/scr/02_senado_final_depurado_validacion.R (ver log/00_bloques_descriptivos.csv).
imprimir_titulo("4. MODELOS Y VALIDACIÓN ESTADÍSTICA")

resultados_senado <- list()
tabla_validacion_senado <- tibble::tibble()
tabla_comparacion_k_senado <- tibble::tibble()
apellidos_clusters_senado <- tibble::tibble()
perfil_clusters_senado <- tibble::tibble()

for (nombre_modelo in names(config_modelos_senado)) {

  cfg <- config_modelos_senado[[nombre_modelo]]

  datos_modelo <- if (is.na(cfg$filtro_region)) {
    matriz_senado
  } else {
    matriz_senado |>
      dplyr::filter(region == cfg$filtro_region)
  }

  resultado <- validar_modelo_senado(
    datos_modelo = datos_modelo,
    nombre_modelo = nombre_modelo,
    titulo = cfg$titulo,
    k_candidatos = cfg$k_candidatos,
    k_final = cfg$k_final
  )

  if (is.null(resultado)) next

  resultados_senado[[nombre_modelo]] <- resultado
  tabla_validacion_senado <- dplyr::bind_rows(tabla_validacion_senado, resultado$tabla_validacion)
  tabla_comparacion_k_senado <- dplyr::bind_rows(tabla_comparacion_k_senado, resultado$tabla_comparacion_k)
  apellidos_clusters_senado <- dplyr::bind_rows(apellidos_clusters_senado, resultado$apellidos_clusters)
  perfil_clusters_senado <- dplyr::bind_rows(perfil_clusters_senado, resultado$perfil_cluster)
}


# Bloque de paneles de validación trasladado a 05_descriptive; usa los objetos guardados por este modelo.

# ------------------------------------------------------------
# >>> CRISP-DM | FASE 5 — EVALUATION  (Tesis Cap. 5, §5.3)
# ------------------------------------------------------------
# ============================================================
# 9. TABLAS FINALES DE VALIDACIÓN Y CLÚSTERES
# ============================================================

imprimir_titulo("5. TABLAS FINALES DE VALIDACIÓN")

print(tabla_validacion_senado, n = Inf)
print(tabla_comparacion_k_senado, n = Inf)
print(perfil_clusters_senado, n = Inf)

# Tabla compacta de apellidos por modelo y clúster.
tabla_apellidos_clusters_senado <- apellidos_clusters_senado |>
  dplyr::arrange(modelo, cluster, primer_apellido) |>
  dplyr::group_by(modelo, titulo, cluster, tipo_cluster, n_apellidos_cluster) |>
  dplyr::summarise(
    apellidos = paste(primer_apellido, collapse = ", "),
    .groups = "drop"
  ) |>
  dplyr::arrange(modelo, cluster)

print(tabla_apellidos_clusters_senado, n = Inf)

# ------------------------------------------------------------
# >>> CRISP-DM | FASE 5 — EVALUATION  (Tesis Cap. 5, §5.4)
#     Nota: insumo directo para el Cap. 6 (cruce multi-cargo)
# ------------------------------------------------------------
# ============================================================
# 9.1. IMPRESIÓN DETALLADA DE APELLIDOS POR MODELO Y CLÚSTER
# ============================================================

imprimir_titulo("5.1. APELLIDOS POR MODELO Y CLÚSTER")

modelos_ordenados <- tabla_apellidos_clusters_senado |>
  dplyr::distinct(modelo, titulo) |>
  dplyr::arrange(modelo)

for (i in seq_len(nrow(modelos_ordenados))) {
  modelo_i <- modelos_ordenados$modelo[i]
  titulo_i <- modelos_ordenados$titulo[i]

  cat("\n\n╔═══════════════════════════════════════════════════════╗\n")
  cat("║  MODELO:", toupper(titulo_i), "\n")
  cat("╚═══════════════════════════════════════════════════════╝\n")

  tabla_i <- tabla_apellidos_clusters_senado |>
    dplyr::filter(modelo == modelo_i) |>
    dplyr::arrange(cluster)

  for (j in seq_len(nrow(tabla_i))) {
    cat("\n── Clúster", tabla_i$cluster[j], "[n =", tabla_i$n_apellidos_cluster[j], "] —", tabla_i$tipo_cluster[j], "──\n")
    cat(stringr::str_wrap(tabla_i$apellidos[j], width = 120), "\n")
  }
}

lista_apellidos_clusters_senado <- apellidos_clusters_senado |>
  dplyr::arrange(modelo, cluster, primer_apellido) |>
  dplyr::group_by(modelo, titulo, cluster, tipo_cluster) |>
  dplyr::summarise(
    n_apellidos = dplyr::n(),
    apellidos = list(primer_apellido),
    .groups = "drop"
  ) |>
  dplyr::arrange(modelo, cluster)

print(lista_apellidos_clusters_senado, n = Inf)

# Bloque trasladado a 05_descriptive/scr/02_senado_final_depurado_validacion.R (ver log/00_bloques_descriptivos.csv).
# ------------------------------------------------------------
# >>> EXPORTACIÓN FINAL DE TABLAS (inserción añadida, no cambia resultados)
#     Guarda en 03_model/output/02_senado_final_depurado_validacion/tablas/ todas las tablas y listados de apellidos
#     que este script ya calculó a lo largo de la ejecución.
# ------------------------------------------------------------
if (guardar_resultados) cat("\nGuardando tablas de Senado en:", normalizePath(carpeta_tablas, mustWork = FALSE), "\n")

# Bloque trasladado a 05_descriptive/scr/02_senado_final_depurado_validacion.R (ver log/00_bloques_descriptivos.csv).
if (exists("base_senado")) guardar_tabla(base_senado, "00_base_senado_completa")
if (exists("votos_municipio_senado")) guardar_tabla(votos_municipio_senado, "01_votos_municipio_senado")
if (exists("concentracion_senado")) guardar_tabla(concentracion_senado, "02_concentracion_hhi_senado")
if (exists("apellidos_hhi_senado")) guardar_tabla(apellidos_hhi_senado, "03_apellidos_incluidos_hhi_senado")
if (exists("apellidos_excluidos_hhi_senado")) guardar_tabla(apellidos_excluidos_hhi_senado, "04_apellidos_excluidos_hhi_senado")
if (exists("tabla_excluidos_senado_por_region")) guardar_tabla(tabla_excluidos_senado_por_region, "05_excluidos_por_region_senado")
if (exists("tabla_excluidos_senado_por_periodo")) guardar_tabla(tabla_excluidos_senado_por_periodo, "06_excluidos_por_periodo_senado")
if (exists("tabla_comparacion_senado_incluidos_excluidos")) guardar_tabla(tabla_comparacion_senado_incluidos_excluidos, "07_comparacion_incluidos_excluidos_senado")
if (exists("tabla_cobertura_senado_region_periodo")) guardar_tabla(tabla_cobertura_senado_region_periodo, "08_cobertura_region_periodo_senado")
if (exists("matriz_senado")) guardar_tabla(matriz_senado, "09_matriz_senado_post_hhi")
if (exists("tabla_matriz_senado_region_periodo")) guardar_tabla(tabla_matriz_senado_region_periodo, "10_matriz_region_periodo_senado")
if (exists("tabla_validacion_senado")) guardar_tabla(tabla_validacion_senado, "11_tabla_validacion_senado")
if (exists("tabla_comparacion_k_senado")) guardar_tabla(tabla_comparacion_k_senado, "12_comparacion_k_final_senado")
if (exists("perfil_clusters_senado")) guardar_tabla(perfil_clusters_senado, "13_perfil_clusters_senado")
if (exists("tabla_apellidos_clusters_senado")) guardar_tabla(tabla_apellidos_clusters_senado, "14_apellidos_por_cluster_senado")
if (exists("lista_apellidos_clusters_senado")) guardar_tabla(lista_apellidos_clusters_senado, "15_listado_apellidos_clusters_senado")
# Bloque trasladado a 05_descriptive/scr/02_senado_final_depurado_validacion.R (ver log/00_bloques_descriptivos.csv).
if (guardar_resultados) cat("Listo. Revisa las tablas y objetos del modelo en 03_model/output/02_senado_final_depurado_validacion/. Las gráficas se generan en 05_descriptive.\n")
# Objetos calculados por este análisis para sus bloques descriptivos originales.
# La etapa 05 los carga sin volver a estimar PCA ni k-means.
dir.create("03_model/output/02_senado_final_depurado_validacion", recursive = TRUE, showWarnings = FALSE)
registrar_traza_senado(votos_municipio_senado, matriz_senado, "senado_hhi", "HHI nacional mínimo de 0.25")
trazabilidad_senado_modelo <- data.table::data.table(
  tipo_cargo="senado", ano=NA_integer_,
  filas_entrada=dplyr::n_distinct(matriz_senado$primer_apellido), registros_origen_entrada=dplyr::n_distinct(matriz_senado$primer_apellido), votos_entrada=NA_real_,
  filas_salida=dplyr::n_distinct(apellidos_clusters_senado$primer_apellido), registros_origen_salida=dplyr::n_distinct(apellidos_clusters_senado$primer_apellido), votos_salida=NA_real_,
  paso="senado_cluster", motivo="Asignación de clúster a los apellidos que entran en las matrices", naturaleza="asignacion"
)
trazabilidad_senado_modelo[, `:=`(diferencia_filas=filas_entrada-filas_salida, script="02_senado_final_depurado_validacion", etapa="03_model")]
data.table::fwrite(trazabilidad_senado_modelo, "03_model/output/02_senado_final_depurado_validacion/trazabilidad.csv", append=TRUE)
save(
  guardar_resultados, hhi_minimo, semilla_modelos, resultados_senado, config_modelos_senado, concentracion_senado, votos_municipio_senado, matriz_senado, base_senado, apellidos_clusters_senado,
  file = "03_model/output/02_senado_final_depurado_validacion/objetos_descriptivos.RData"
)

if (guardar_resultados) sink()

# ------------------------------------------------------------
# >>> CRISP-DM | DOCUMENTACIÓN TÉCNICA (no corresponde a una fase CRISP-DM específica)
# ------------------------------------------------------------
# ============================================================
# 12. NOTAS DE USO RÁPIDO
# ============================================================
# Objetos principales disponibles después de correr el script:
#   - base_senado: base completa de senadores elegidos, incluyendo 2022.
#   - votos_municipio_senado: votos municipales agregados por apellido elegido.
#   - concentracion_senado: HHI nacional por apellido.
#   - matriz_senado: base filtrada por HHI >= hhi_minimo usada en modelos.
#   - tabla_validacion_senado: resumen de validación estadística por modelo.
#   - tabla_comparacion_k_senado: comparación de k candidatos por modelo.
#   - perfil_clusters_senado: perfil sustantivo de cada clúster.
#   - tabla_apellidos_clusters_senado: apellidos completos por modelo y clúster.
#   - resultados_senado: lista con objetos PCA, k-means, scores, matriz y validación.
# ============================================================
