rm(list=ls())
source("00_packages.R")
# Las gráficas descriptivas de este original están en 05_descriptive/scr/03_presidencia_final_depurado_validacion.R.

# ============================================================
# ANÁLISIS DE CLÚSTERES POLÍTICO-ELECTORALES — PRESIDENCIA
# Colombia | Todos los candidatos | Sin filtro HHI
# Versión final depurada: carga -> preparación -> PCA -> validación -> modelos
# ============================================================
# Autor del proyecto: Cristian Camilo Ortega Carmona
# Propósito del script:
#   1. Cargar y homologar las bases presidenciales históricas y 2022.
#   2. Limpiar nombres, extraer/normalizar primer apellido y consolidar votos.
#   3. Calcular la proporción de votación municipal por candidato/apellido.
#   4. Construir matrices apellido x municipio para el análisis nacional y regional.
#   5. Aplicar PCA como reducción de dimensionalidad.
#   6. Estimar clústeres k-means nacionales y regionales.
#   7. Validar estadísticamente PCA y clústeres antes de guardar los objetos.
#   8. Guardar tablas y objetos para la etapa descriptiva.
#
# Nota metodológica:
#   Este script usa el primer apellido como unidad analítica. En Presidencia esto
#   no equivale a una familia política territorial como en alcaldía/gobernación,
#   sino a una forma de comparar huellas electorales municipales de candidatos
#   presidenciales a lo largo del tiempo. Por eso no se usa filtro HHI: se incluyen
#   todos los candidatos válidos y la validación se concentra en estructura PCA,
#   separación interna, estabilidad y diferencias sustantivas de votación/cobertura.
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
umbral_varianza_pca <- 0.80
semilla_modelos <- 123
n_boot_k <- 100
umbral_jaccard_k <- 0.60
n_iter_paralelo <- 100
n_boot_gap <- 200

# Controles de salida.



# Guarda las tablas y los objetos calculados por el modelo.
guardar_resultados <- TRUE
carpeta_tablas     <- "03_model/output/03_presidencia_final_depurado_validacion/tablas"
if (guardar_resultados) {
  if (!dir.exists(carpeta_tablas))     dir.create(carpeta_tablas,     recursive = TRUE)
  sink(file.path(carpeta_tablas, "00_log_consola_completo.txt"), split = TRUE)
  cat("=== LOG COMPLETO DE CONSOLA - Presidencia ===\n")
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

# Toma la última palabra si el nombre tiene <= 2 palabras, o la penúltima si
# tiene 3 o más. Esto corrige casos tipo "GUSTAVO PETRO" -> "PETRO" y reduce
# errores con nombres compuestos en la fuente 2022.
extraer_primer_apellido <- function(x) {
  x <- limpiar_texto(x)
  vapply(strsplit(x, "\\s+"), function(z) {
    z <- z[!is.na(z) & z != ""]
    n <- length(z)
    if (n == 0) return(NA_character_)
    if (n <= 2) return(z[n])
    z[n - 1]
  }, character(1))
}

# Normaliza primeros nombres sueltos y typos frecuentes al apellido canónico.
# Se aplica después de limpiar_texto(), por eso las reglas están sin tildes.
normalizar_apellido <- function(x) {
  x <- limpiar_texto(x)
  dplyr::case_when(
    x == "GUSTAVO"   ~ "PETRO",
    x == "RODOLFO"   ~ "HERNANDEZ",
    x == "INGRID"    ~ "BETANCOURT",
    x == "FEDERICO"  ~ "GUTIERREZ",
    x == "SERGIO"    ~ "FAJARDO",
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

normalizar_base_presidencial <- function(df, nombre_base) {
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
      curules          = suppressWarnings(as.numeric(curules)),
      tipo_cargo       = as.character(tipo_cargo)
    )
}

# Suma votos cuando dos filas colapsan al mismo apellido después de limpiar y
# normalizar. Debe correrse antes de calcular proporciones municipales.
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
      curules          = dplyr::first(curules),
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
# Esta sección replica la lógica ordenada del script 00:
#   1. Construir matriz apellido x municipio.
#   2. Escalar matriz.
#   3. Calcular PCA.
#   4. Validar componentes con KMO, Bartlett y análisis paralelo.
#   5. Comparar k candidatos.
#   6. Ajustar k final.
#   7. Validar el resultado con métricas internas, estabilidad y pruebas
#      sustantivas sobre votación/cobertura territorial.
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

validar_modelo_presidencia <- function(datos_modelo, nombre_modelo, titulo, k_candidatos, k_final = NA_integer_) {

  imprimir_titulo(paste("VALIDACIÓN —", titulo))

  mat <- construir_matriz_apellido_mpio(datos_modelo)

  if (nrow(mat) < 3 || ncol(mat) < 2) {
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
  # Validación sustantiva: votación y cobertura territorial
  # -----------------------------

  df_perf <- calcular_perfil_apellido(datos_modelo) |>
    dplyr::inner_join(km_df, by = "primer_apellido") |>
    dplyr::filter(!is.na(cluster))

  kw_prop_p <- NA_real_
  kw_mpios_p <- NA_real_
  kw_dptos_p <- NA_real_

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
      kw_dptos <- kruskal.test(n_dptos ~ factor(cluster), data = df_perf)
      kw_dptos_p <- kw_dptos$p.value
      cat("Kruskal-Wallis n_dptos p:", round(kw_dptos_p, 6), "\n")
    }, error = function(e) {
      cat("Kruskal n_dptos con error:", conditionMessage(e), "\n")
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
    kw_dptos_p = round(kw_dptos_p, 6),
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

  perfil_cluster <- datos_modelo |>
    dplyr::inner_join(km_df, by = "primer_apellido") |>
    dplyr::group_by(cluster, tipo_cluster, n_apellidos_cluster) |>
    dplyr::summarise(
      prop_votacion_promedio = mean(prop_votacion, na.rm = TRUE),
      prop_votacion_mediana = median(prop_votacion, na.rm = TRUE),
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
# 3. CARGA DE LA BASE PRESIDENCIAL LIMPIA
# ============================================================

imprimir_titulo("1. CARGA DE BASE PRESIDENCIAL LIMPIA")

base_presidencia <- readRDS("02_prepare_data/output/10_limpieza_consolidada/presidencia.rds") |>
  dplyr::group_by(cod_mpio, fecha_eleccion) |>
  dplyr::mutate(votos_total_mpio=sum(votos, na.rm=TRUE), prop_votacion=dplyr::if_else(votos_total_mpio>0, votos/votos_total_mpio, 0)) |>
  dplyr::ungroup()

cat("Filas en base_presidencia:", nrow(base_presidencia), "\n")
cat("Apellidos/candidatos únicos:", dplyr::n_distinct(base_presidencia$primer_apellido), "\n")
cat("Fechas electorales:", dplyr::n_distinct(base_presidencia$fecha_eleccion), "\n")

# Diagnósticos rápidos de limpieza.
imprimir_titulo("3.1. DIAGNÓSTICOS DE LIMPIEZA")

cat("Apellidos con tildes residuales — deberían ser cero filas:\n")
base_presidencia |>
  dplyr::distinct(primer_apellido) |>
  dplyr::filter(stringr::str_detect(primer_apellido, "[ÁÉÍÓÚÜÑ]")) |>
  print(n = Inf)

cat("\nTop 30 apellidos por número de registros:\n")
base_presidencia |>
  dplyr::count(primer_apellido, sort = TRUE) |>
  print(n = 30)

cat("\nRegistros por fecha de elección:\n")
base_presidencia |>
  dplyr::count(fecha_eleccion, sort = FALSE) |>
  print(n = Inf)

# Matriz base usada por el análisis nacional y regional.
matriz_presidencia <- base_presidencia |>
  dplyr::filter(region != "otros")

cat("\nDistribución por región:\n")
matriz_presidencia |>
  dplyr::count(region, sort = TRUE) |>
  print(n = Inf)

# --- Tabla adicional de cobertura (Tesis Cap. 2, §2.2 / Cap. 3, §3.2): cruza
#     región y período histórico sobre matriz_presidencia (la base ya
#     filtrada que usan los modelos), en vez de dejar región y fecha exacta
#     como conteos separados. ---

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

tabla_cobertura_presidencia_region_periodo <- matriz_presidencia |>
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

cat("\n--- Cobertura de Presidencia por región x período histórico ---\n")
print(tabla_cobertura_presidencia_region_periodo, n = Inf)


# ------------------------------------------------------------
# >>> CRISP-DM | FASE 4 — MODELING (configuración previa)  (Tesis Cap. 4, §4.1)
# ------------------------------------------------------------
# ============================================================
# 6. CONFIGURACIÓN DE MODELOS NACIONALES Y REGIONALES
# ============================================================
# k_final conserva los valores del script presidencial revisado. La validación
# calcula además un k recomendado automático. Si quieres que el script seleccione
# k automáticamente, cambia k_final = NA en el modelo correspondiente.
# ============================================================

config_modelos_presidencia <- list(
  Nacional = list(
    filtro_region = NA_character_,
    titulo = "Presidencia — Total nacional",
    k_candidatos = 2:8,
    k_final = 3
  ),
  Caribe = list(
    filtro_region = "caribe",
    titulo = "Presidencia — Región Caribe",
    k_candidatos = 2:8,
    k_final = 3
  ),
  Antioquia_Eje = list(
    filtro_region = "antioquia_eje_cafetero",
    titulo = "Presidencia — Antioquia-Eje Cafetero",
    k_candidatos = 2:8,
    k_final = 4
  ),
  Andina_Centro = list(
    filtro_region = "andina_centro",
    titulo = "Presidencia — Región Andina Centro",
    k_candidatos = 2:8,
    k_final = 5
  ),
  Pacifico = list(
    filtro_region = "pacifico",
    titulo = "Presidencia — Región Pacífico",
    k_candidatos = 2:8,
    k_final = 5
  ),
  Llanos = list(
    filtro_region = "llanos",
    titulo = "Presidencia — Región Llanos",
    k_candidatos = 2:8,
    k_final = 3
  ),
  Amazonia = list(
    filtro_region = "amazonia",
    titulo = "Presidencia — Región Amazonía",
    k_candidatos = 2:8,
    k_final = 3
  )
)

# ------------------------------------------------------------
# >>> CRISP-DM | FASE 4 — MODELING + FASE 5 — EVALUATION (fusionadas)  (Tesis Cap. 4 §4.2, §4.6 / Cap. 5 §5.1-5.3)
#     Nota: el modelado y la validación estadística se ejecutan juntos por modelo/región
# ------------------------------------------------------------
# ============================================================
# 7. MODELOS Y VALIDACIÓN ESTADÍSTICA
# ============================================================

imprimir_titulo("4. MODELOS Y VALIDACIÓN ESTADÍSTICA")

resultados_presidencia <- list()
tabla_validacion_presidencia <- tibble::tibble()
tabla_comparacion_k_presidencia <- tibble::tibble()
apellidos_clusters_presidencia <- tibble::tibble()
perfil_clusters_presidencia <- tibble::tibble()

for (nombre_modelo in names(config_modelos_presidencia)) {

  cfg <- config_modelos_presidencia[[nombre_modelo]]

  datos_modelo <- if (is.na(cfg$filtro_region)) {
    matriz_presidencia
  } else {
    matriz_presidencia |>
      dplyr::filter(region == cfg$filtro_region)
  }

  resultado <- validar_modelo_presidencia(
    datos_modelo = datos_modelo,
    nombre_modelo = nombre_modelo,
    titulo = cfg$titulo,
    k_candidatos = cfg$k_candidatos,
    k_final = cfg$k_final
  )

  if (is.null(resultado)) next

  resultados_presidencia[[nombre_modelo]] <- resultado
  tabla_validacion_presidencia <- dplyr::bind_rows(tabla_validacion_presidencia, resultado$tabla_validacion)
  tabla_comparacion_k_presidencia <- dplyr::bind_rows(tabla_comparacion_k_presidencia, resultado$tabla_comparacion_k)
  apellidos_clusters_presidencia <- dplyr::bind_rows(apellidos_clusters_presidencia, resultado$apellidos_clusters)
  perfil_clusters_presidencia <- dplyr::bind_rows(perfil_clusters_presidencia, resultado$perfil_cluster)
}

# ------------------------------------------------------------
# >>> CRISP-DM | FASE 5 — EVALUATION  (Tesis Cap. 5, §5.3)
# ------------------------------------------------------------
# ============================================================
# 8. TABLAS FINALES DE VALIDACIÓN Y CLÚSTERES
# ============================================================

imprimir_titulo("5. TABLAS FINALES DE VALIDACIÓN")

print(tabla_validacion_presidencia, n = Inf)
print(tabla_comparacion_k_presidencia, n = Inf)
print(perfil_clusters_presidencia, n = Inf)

# Tabla compacta de apellidos/candidatos por modelo y clúster.
tabla_apellidos_clusters_presidencia <- apellidos_clusters_presidencia |>
  dplyr::arrange(modelo, cluster, primer_apellido) |>
  dplyr::group_by(modelo, titulo, cluster, tipo_cluster, n_apellidos_cluster) |>
  dplyr::summarise(
    apellidos = paste(primer_apellido, collapse = ", "),
    .groups = "drop"
  ) |>
  dplyr::arrange(modelo, cluster)

print(tabla_apellidos_clusters_presidencia, n = Inf)

# ------------------------------------------------------------
# >>> CRISP-DM | FASE 5 — EVALUATION  (Tesis Cap. 5, §5.4)
# ------------------------------------------------------------
# ============================================================
# 8.1. IMPRESIÓN DETALLADA DE APELLIDOS POR MODELO Y CLÚSTER
# ============================================================
# Esta sección imprime en consola todos los apellidos asignados a cada clúster.
# Debe ejecutarse después del loop de modelos y validación.
# ============================================================

imprimir_titulo("5.1. APELLIDOS/CANDIDATOS POR MODELO Y CLÚSTER")

modelos_ordenados <- tabla_apellidos_clusters_presidencia |>
  dplyr::distinct(modelo, titulo) |>
  dplyr::arrange(modelo)

for (i in seq_len(nrow(modelos_ordenados))) {

  modelo_i <- modelos_ordenados$modelo[i]
  titulo_i <- modelos_ordenados$titulo[i]

  cat("\n\n")
  cat("╔═══════════════════════════════════════════════════════╗\n")
  cat("║  MODELO:", toupper(titulo_i), "\n")
  cat("╚═══════════════════════════════════════════════════════╝\n")

  tabla_modelo_i <- tabla_apellidos_clusters_presidencia |>
    dplyr::filter(modelo == modelo_i) |>
    dplyr::arrange(cluster)

  for (j in seq_len(nrow(tabla_modelo_i))) {

    cat("\n")
    cat("── Clúster", tabla_modelo_i$cluster[j],
        "[n =", tabla_modelo_i$n_apellidos_cluster[j], "]",
        "—", tabla_modelo_i$tipo_cluster[j], "──\n")

    apellidos_j <- strwrap(tabla_modelo_i$apellidos[j], width = 120)
    writeLines(apellidos_j)
  }
}

lista_apellidos_clusters_presidencia <- apellidos_clusters_presidencia |>
  dplyr::arrange(modelo, cluster, primer_apellido) |>
  dplyr::group_by(modelo, titulo, cluster, tipo_cluster) |>
  dplyr::summarise(
    n_apellidos = dplyr::n(),
    apellidos = list(primer_apellido),
    .groups = "drop"
  ) |>
  dplyr::arrange(modelo, cluster)

print(lista_apellidos_clusters_presidencia, n = Inf)

# Objetos equivalentes a los nombres usados en el script presidencial anterior.
# Se crean para que el resto de gráficas y consultas sean compatibles.

# Bloque de paneles de validación trasladado a 05_descriptive; usa los objetos guardados por este modelo.

res_pres_total <- resultados_presidencia$Nacional
km_pres_total <- resultados_presidencia$Nacional$km_df |>
  dplyr::transmute(unidad = primer_apellido, cluster)

resultados_regiones_presidencia <- resultados_presidencia[names(resultados_presidencia) != "Nacional"]
km_regiones_presidencia <- purrr::map(resultados_regiones_presidencia, ~ {
  .x$km_df |>
    dplyr::transmute(unidad = primer_apellido, cluster)
})

km_pres_total_graf <- km_pres_total |>
  dplyr::rename(primer_apellido = unidad)

km_regiones_pres_graf <- purrr::map(km_regiones_presidencia, ~ {
  .x |>
    dplyr::rename(primer_apellido = unidad)
})

# Bloque trasladado a 05_descriptive/scr/03_presidencia_final_depurado_validacion.R (ver log/00_bloques_descriptivos.csv).
# ------------------------------------------------------------
# >>> CRISP-DM | DOCUMENTACIÓN TÉCNICA (no corresponde a una fase CRISP-DM específica)
# ------------------------------------------------------------
# ============================================================
# 12. LECTURA FINAL AUTOMÁTICA
# ============================================================

imprimir_titulo("7. LECTURA FINAL PARA INTERPRETACIÓN")

tabla_lectura_presidencia <- tabla_validacion_presidencia |>
  dplyr::transmute(
    modelo,
    titulo,
    k_final,
    n_apellidos,
    n_comp_usados,
    kmo,
    k_gap_1se,
    k_nbclust,
    silueta_promedio,
    davies_bouldin,
    min_cluster,
    kw_prop_p,
    kw_municipios_p,
    kw_dptos_p,
    interpretacion
  ) |>
  dplyr::arrange(modelo)

print(tabla_lectura_presidencia, n = Inf)

cat("\nGuía de interpretación:\n")
cat("1. KMO >= 0.60 respalda el uso del PCA; si es menor, el resultado debe leerse con cautela.\n")
cat("2. Bartlett p < 0.05 indica que existe correlación global suficiente para aplicar PCA.\n")
cat("3. El análisis paralelo define una referencia estadística para decidir cuántos componentes conservar.\n")
cat("4. Gap, NbClust y las métricas internas no siempre coinciden; por eso se conserva k_final y se reporta k automático.\n")
cat("5. Silueta alta, Davies-Bouldin bajo y Dunn alto sugieren mejor separación interna.\n")
cat("6. Clústeres con menos de 3 apellidos/candidatos deben leerse como atípicos u outliers.\n")
cat("7. Kruskal-Wallis p < 0.05 en votación o cobertura aporta evidencia sustantiva de diferencias entre clústeres.\n")
cat("8. La interpretación política debe combinar validación estadística, tamaño del clúster, nombres de candidatos y mapa.\n")

# ------------------------------------------------------------
# >>> EXPORTACIÓN FINAL DE TABLAS (inserción añadida, no cambia resultados)
#     Guarda en 03_model/output/03_presidencia_final_depurado_validacion/tablas/ todas las tablas y listados de apellidos
#     que este script ya calculó a lo largo de la ejecución.
# ------------------------------------------------------------
if (guardar_resultados) cat("\nGuardando tablas de Presidencia en:", normalizePath(carpeta_tablas, mustWork = FALSE), "\n")
if (exists("pres_base")) guardar_tabla(pres_base, "00_presidencia_base_cruda")
if (exists("base_presidencia")) guardar_tabla(base_presidencia, "01_base_presidencia_completa")
if (exists("matriz_presidencia")) guardar_tabla(matriz_presidencia, "02_matriz_presidencia")
if (exists("tabla_cobertura_presidencia_region_periodo")) guardar_tabla(tabla_cobertura_presidencia_region_periodo, "03_cobertura_region_periodo_presidencia")
if (exists("tabla_validacion_presidencia")) guardar_tabla(tabla_validacion_presidencia, "04_tabla_validacion_presidencia")
if (exists("tabla_comparacion_k_presidencia")) guardar_tabla(tabla_comparacion_k_presidencia, "05_comparacion_k_final_presidencia")
if (exists("perfil_clusters_presidencia")) guardar_tabla(perfil_clusters_presidencia, "06_perfil_clusters_presidencia")
if (exists("tabla_apellidos_clusters_presidencia")) guardar_tabla(tabla_apellidos_clusters_presidencia, "07_apellidos_por_cluster_presidencia")
if (exists("lista_apellidos_clusters_presidencia")) guardar_tabla(lista_apellidos_clusters_presidencia, "08_listado_apellidos_clusters_presidencia")
if (exists("tabla_lectura_presidencia")) guardar_tabla(tabla_lectura_presidencia, "09_lectura_final_presidencia")
if (guardar_resultados) cat("Listo. Revisa las tablas y objetos del modelo en 03_model/output/03_presidencia_final_depurado_validacion/. Las gráficas se generan en 05_descriptive.\n")
# Objetos calculados por este análisis para sus bloques descriptivos originales.
# La etapa 05 los carga sin volver a estimar PCA ni k-means.
dir.create("03_model/output/03_presidencia_final_depurado_validacion", recursive = TRUE, showWarnings = FALSE)
trazabilidad_presidencia <- data.table::data.table(
  tipo_cargo="presidencia", ano=NA_integer_, filas_entrada=c(nrow(base_presidencia), dplyr::n_distinct(matriz_presidencia$primer_apellido)), registros_origen_entrada=c(sum(base_presidencia$n_origen, na.rm=TRUE), dplyr::n_distinct(matriz_presidencia$primer_apellido)), votos_entrada=c(sum(base_presidencia$votos, na.rm=TRUE), NA_real_),
  filas_salida=c(nrow(matriz_presidencia), dplyr::n_distinct(apellidos_clusters_presidencia$primer_apellido)), registros_origen_salida=c(sum(matriz_presidencia$n_origen, na.rm=TRUE), dplyr::n_distinct(apellidos_clusters_presidencia$primer_apellido)), votos_salida=c(sum(matriz_presidencia$votos, na.rm=TRUE), NA_real_),
  paso=c("presidencia_region", "presidencia_cluster"), motivo=c("Solo macroregiones definidas por la metodología", "Asignación de clúster a los apellidos que entran en las matrices"), naturaleza=c("filtro", "asignacion")
)
trazabilidad_presidencia[, `:=`(diferencia_filas=filas_entrada-filas_salida, script="03_presidencia_final_depurado_validacion", etapa="03_model")]
data.table::fwrite(trazabilidad_presidencia, "03_model/output/03_presidencia_final_depurado_validacion/trazabilidad.csv", bom=TRUE)
save(
  guardar_resultados, semilla_modelos, resultados_presidencia,
  config_modelos_presidencia, perfil_clusters_presidencia, base_presidencia, matriz_presidencia, apellidos_clusters_presidencia,
  file = "03_model/output/03_presidencia_final_depurado_validacion/objetos_descriptivos.RData"
)

if (guardar_resultados) sink()

# ============================================================
# FIN DEL SCRIPT
# ============================================================
