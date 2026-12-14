#============================#
# 00_funciones_correcciones.R
#============================#

#============================#
# parámetros
#============================#
options(stringsAsFactors = FALSE, scipen = 999)
semilla <- 123

hhi_minimo <- 0.25
umbral_varianza_pca <- 0.80
B_bootstrap <- 100
n_boot_k <- 100
umbral_jaccard_k <- 0.60
B_permutaciones <- 2000
umbrales_hhi <- c(0.15, 0.25, 0.35)
dptos_caribe <- c(8, 13, 20, 23, 44, 47, 70, 88)
n_max_pam <- 2000
n_max_distancias <- 4000

k_piloto_individuo <- NA
k_piloto_senado <- NA
k_piloto_partidos <- NA

periodos_modelo <- tibble::tribble(
  ~periodo,                              ~desde, ~hasta,
  "Post-Constitución 1991 (1991-2002)",  1991,   2002,
  "Consolidación (2003-2014)",           2003,   2014,
  "Período reciente (2015-2023)",        2015,   2023
)

grupos_documentados <- tibble::tribble(
  ~grupo,                               ~apellido,    ~referencias_tesis,
  "Bloque Char (Atlántico)",            "CHAR",       "[62][63][64]",
  "Bloque Char (Atlántico)",            "NOGUERA",    "[62][63][64]",
  "Bloque Char (Atlántico)",            "VERANO",     "[62][63][64]",
  "Casa Gnecco (Cesar)",                "GNECCO",     "[59][66][67][68]",
  "Casa Gnecco (Cesar)",                "MONSALVO",   "[66][68]",
  "Casa Gnecco (Cesar)",                "OVALLE",     "[59][68]",
  "Casa Gnecco (Cesar)",                "LOBO",       "[59][68]",
  "El Sindicato (Córdoba)",             "JATTIN",     "[73]",
  "El Sindicato (Córdoba)",             "MANZUR",     "[73]",
  "El Sindicato (Córdoba)",             "ESPRIELLA",  "[73]",
  "El Sindicato (Córdoba)",             "BESAILE",    "[73]",
  "Grupo Blel (Bolívar)",               "BLEL",       "[74][75][76]",
  "Grupo Blel (Bolívar)",               "ARANA",      "[74]",
  "Grupo Rangel-Villadiego (Bolívar)",  "VILLADIEGO", "[77][78]",
  "Grupo Rangel-Villadiego (Bolívar)",  "RANGEL",     "[77][78]",
  "Grupo Cotes (Magdalena)",            "COTES",      "[84][85]",
  "Grupo Cotes (Magdalena)",            "FARELO",     "[82][83]"
)
pares_documentados <- grupos_documentados |>
  dplyr::inner_join(grupos_documentados, by = "grupo", suffix = c("_a", "_b"), relationship = "many-to-many") |>
  dplyr::filter(apellido_a < apellido_b) |>
  dplyr::select(grupo, apellido_a, apellido_b)

exportar <- function(tabla, nombre) {
  data.table::fwrite(tabla, file.path(salida, paste0(nombre, ".csv")), bom = TRUE)
  invisible(tabla)
}
tamanos <- function(cl) paste(sort(as.integer(table(cl)), decreasing = TRUE), collapse = "/")
en_cache <- function(nombre, expr) {
  ruta <- file.path(carpeta_cache, paste0(nombre, ".rds"))
  if (file.exists(ruta)) return(readRDS(ruta))
  valor <- expr
  saveRDS(valor, ruta)
  valor
}

#============================#
# funciones copiadas de 02_prepare_data y 03_model
#============================#
candidatos_excluir <- c("", "NULO", "NULOS", "VOTO NULO", "VOTOS NULOS", "EN BLANCO", "VOTO EN BLANCO", "VOTOS EN BLANCO", "NO MARCADO", "NO MARCADOS", "VOTO NO MARCADO", "VOTOS NO MARCADOS", "TARJETA NO MARCADA", "TARJETAS NO MARCADAS", "PROMOTORES VOTO EN BLANCO", "LISTAS NO INSCRITAS", "OTROS")

limpiar_texto <- function(x) {
  original <- as.character(x)
  valores <- unique(original)
  limpios <- stringi::stri_trans_general(valores, "Latin-ASCII") |>
    stringr::str_to_upper() |>
    stringr::str_squish()
  limpios[match(original, valores)]
}

normalizar_apellido <- function(x) {
  x <- limpiar_texto(x)
  x <- dplyr::case_when(
    x == "DIAZ GRANADOS" ~ "DIAZGRANADOS",
    x == "GARCIA HERREROS" ~ "GARCIAHERREROS",
    x == "SAN JUAN" ~ "SANJUAN",
    x == "DE LUQUE" ~ "DELUQUE",
    TRUE ~ x
  )
  x <- stringr::str_replace(x, "^(DE LAS|DE LOS|DE LA|DEL|DE)\\s+(?=\\S)", "")
  dplyr::case_when(x == "GUSTAVO" ~ "PETRO", x == "RODOLFO" ~ "HERNANDEZ", x == "INGRID" ~ "BETANCOURT", x == "FEDERICO" ~ "GUTIERREZ", x == "SERGIO" ~ "FAJARDO", x == "BETANCOUR" ~ "BETANCOURT", TRUE ~ x)
}

parsear_fecha <- function(x, ano=NA_integer_) {
  if (inherits(x, "Date")) return(x)
  texto <- as.character(x)
  meses <- c(ene="01", feb="02", mar="03", abr="04", may="05", jun="06", jul="07", ago="08", sep="09", oct="10", nov="11", dic="12")
  texto <- stringi::stri_trans_general(tolower(texto), "Latin-ASCII")
  texto <- sub("^marzo 12$", "mar-12", texto)
  fecha_directa <- suppressWarnings(as.Date(texto, format="%Y-%m-%d"))
  piezas <- strsplit(texto, "-", fixed=TRUE)
  fecha_historica <- vapply(seq_along(piezas), function(i) {
    p <- piezas[[i]]
    if (length(p) < 2 || is.na(ano[i])) return(NA_character_)
    mes <- if (p[1] %in% names(meses)) meses[p[1]] else if (p[2] %in% names(meses)) meses[p[2]] else NA_character_
    dia <- if (p[1] %in% names(meses)) p[2] else p[1]
    if (is.na(mes)) return(NA_character_)
    sprintf("%04d-%02d-%02d", as.integer(ano[i]), as.integer(mes), as.integer(dia))
  }, character(1))
  dplyr::coalesce(fecha_directa, suppressWarnings(as.Date(fecha_historica)))
}

asignar_region <- function(cod_dpto) {
  dplyr::case_when(
    cod_dpto %in% c(8, 13, 20, 23, 44, 47, 70, 88) ~ "caribe",
    cod_dpto %in% c(5, 17, 63, 66) ~ "antioquia_eje_cafetero",
    cod_dpto %in% c(11, 15, 25, 41, 54, 68, 73) ~ "andina_centro",
    cod_dpto %in% c(19, 27, 52, 76) ~ "pacifico",
    cod_dpto %in% c(50, 81, 85, 99) ~ "llanos",
    cod_dpto %in% c(18, 86, 91, 94, 95, 97) ~ "amazonia",
    TRUE ~ "otros"
  )
}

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

construir_matriz <- function(datos, columna_id, resumen = mean) {
  mat <- datos |>
    dplyr::group_by(id = .data[[columna_id]], cod_mpio) |>
    dplyr::summarise(valor = resumen(prop_votacion, na.rm = TRUE), .groups = "drop") |>
    tidyr::pivot_wider(id_cols = id, names_from = cod_mpio, values_from = valor, values_fill = 0) |>
    tibble::column_to_rownames("id") |>
    as.matrix()
  mat <- mat[rowSums(mat, na.rm = TRUE) > 0, , drop = FALSE]
  if (ncol(mat) >= 2) {
    vars <- apply(mat, 2, var, na.rm = TRUE)
    mat <- mat[, vars > 0, drop = FALSE]
  }
  mat[!is.finite(mat)] <- 0
  mat
}

escalar_matriz <- function(mat) {
  mat_scaled <- scale(mat)
  mat_scaled[!is.finite(mat_scaled)] <- 0
  as.matrix(mat_scaled)
}

calcular_pca <- function(mat_scaled, umbral_var = 0.80) {
  pca_res <- prcomp(mat_scaled, center = FALSE, scale. = FALSE)
  var_acumulada <- summary(pca_res)$importance[3, ]
  n_comp_80 <- min(which(var_acumulada >= umbral_var))
  n_comp_80 <- max(1, min(n_comp_80, ncol(pca_res$x), nrow(mat_scaled) - 1))
  list(pca = pca_res, n_comp_80 = n_comp_80)
}

calcular_componentes_paralelo <- function(mat_scaled) {
  n <- NA_integer_
  tryCatch({
    set.seed(semilla)
    ap <- psych::fa.parallel(mat_scaled, fa = "pc", n.iter = 100, plot = FALSE, show.legend = FALSE)
    n <- as.integer(ap$ncomp)
  }, error = function(e) message("Análisis paralelo con error: ", conditionMessage(e)))
  n
}

davies_bouldin_manual <- function(scores, cluster) {
  scores <- as.matrix(scores)
  ids <- sort(unique(cluster))
  if (length(ids) < 2) return(NA_real_)
  centroids <- do.call(rbind, lapply(ids, function(i) colMeans(scores[cluster == i, , drop = FALSE])))
  s_i <- sapply(seq_along(ids), function(j) {
    pts <- scores[cluster == ids[j], , drop = FALSE]
    if (nrow(pts) <= 1) return(0)
    mean(sqrt(rowSums(sweep(pts, 2, centroids[j, ])^2)))
  })
  d_c <- as.matrix(dist(centroids))
  diag(d_c) <- Inf
  db <- mean(sapply(seq_along(ids), function(i) {
    max(sapply(setdiff(seq_along(ids), i), function(j) (s_i[i] + s_i[j]) / d_c[i, j]), na.rm = TRUE)
  }), na.rm = TRUE)
  round(db, 4)
}

ari_manual <- function(a, b) {
  tab <- table(a, b); n <- sum(tab)
  sc <- sum(choose(tab, 2)); sa <- sum(choose(rowSums(tab), 2)); sb <- sum(choose(colSums(tab), 2))
  esperado <- sa * sb / choose(n, 2); maximo <- (sa + sb) / 2
  if (maximo == esperado) return(NA_real_)
  (sc - esperado) / (maximo - esperado)
}

#============================#
# funciones de esta corrida
#============================#
pares <- function(n) {
  list(r = unlist(lapply(seq_len(n - 1), function(c) (c + 1):n)), c = rep(seq_len(n - 1), (n - 1):1))
}

muestra_aleatoria <- function(n) {
  if (n <= n_max_distancias) return(seq_len(n))
  set.seed(semilla)
  sort(sample.int(n, n_max_distancias))
}

muestra_estratificada <- function(cl) {
  n <- length(cl)
  if (n <= n_max_distancias) return(seq_len(n))
  fraccion <- n_max_distancias / n
  set.seed(semilla)
  sort(unlist(lapply(split(seq_len(n), cl), function(i) {
    if (length(i) <= 100) return(i)
    sample(i, max(100, round(length(i) * fraccion)))
  }), use.names = FALSE))
}

dunn_rapido <- function(dv, pr, cl) {
  misma <- cl[pr$r] == cl[pr$c]
  if (!any(misma) || all(misma)) return(NA_real_)
  min(dv[!misma]) / max(dv[misma])
}

evaluar_kmeans <- function(scores, k, idx, d, dv, pr) {
  set.seed(semilla)
  km <- kmeans(scores, centers = k, nstart = 50, iter.max = 50)
  n <- nrow(scores)
  tam <- tabulate(km$cluster, k)
  cl_m <- km$cluster[idx]
  tibble::tibble(
    k = k, wss = km$tot.withinss,
    calinski_harabasz = round((km$betweenss / (k - 1)) / (km$tot.withinss / (n - k)), 4),
    davies_bouldin = davies_bouldin_manual(scores, km$cluster), dunn = round(dunn_rapido(dv, pr, cl_m), 4),
    silueta_promedio = if (length(unique(cl_m)) > 1) round(mean(cluster::silhouette(cl_m, d)[, 3]), 4) else NA_real_,
    min_cluster = min(tam), max_cluster = max(tam), n_clusters_pequenos = sum(tam < 3), n_filas = n, n_muestra_distancias = length(idx)
  )
}

sin_textos_figura <- function(p) {
  if (inherits(p, "patchwork")) return((p + patchwork::plot_annotation(title = NULL, subtitle = NULL, caption = NULL)) & ggplot2::labs(title = NULL, subtitle = NULL, caption = NULL))
  if (inherits(p, "ggplot")) return(p + ggplot2::labs(title = NULL, subtitle = NULL, caption = NULL))
  p
}

kmeans_cbi_tesis <- function(data, k) {
  km <- tryCatch(
    kmeans(data, centers = k, nstart = 50, iter.max = 50),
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
        seed = semilla, count = FALSE, showplots = FALSE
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

elegir_k_regla <- function(tabla_k) {
  admisibles <- tabla_k$k[!is.na(tabla_k$admisible_estabilidad) & tabla_k$admisible_estabilidad]
  if (length(admisibles) == 0) return(as.integer(min(tabla_k$k)))
  as.integer(max(admisibles))
}

modelar_matriz <- function(mat, k_candidatos, k_fijo, avisar = FALSE) {
  if (avisar) message("   matriz: ", nrow(mat), " filas x ", ncol(mat), " municipios")
  mat_scaled <- escalar_matriz(mat)
  pca_obj <- calcular_pca(mat_scaled, umbral_varianza_pca)
  n_par <- calcular_componentes_paralelo(mat_scaled)
  if (is.na(n_par) || n_par < 1) n_par <- pca_obj$n_comp_80
  n_comp <- max(1, min(n_par, ncol(pca_obj$pca$x), nrow(mat_scaled) - 1))
  scores <- as.matrix(pca_obj$pca$x[, 1:n_comp, drop = FALSE])
  if (avisar) message("   componentes: ", n_comp)
  idx <- muestra_aleatoria(nrow(scores))
  d <- dist(scores[idx, , drop = FALSE])
  dv <- as.vector(d)
  pr <- pares(length(idx))
  k_candidatos <- k_candidatos[k_candidatos >= 2 & k_candidatos < nrow(scores)]
  tabla_k <- purrr::map_dfr(k_candidatos, function(k) {
    if (avisar) message("   evaluando k = ", k)
    evaluar_kmeans(scores, k, idx, d, dv, pr)
  })
  if (is.na(k_fijo)) tabla_k <- dplyr::left_join(tabla_k, estabilidad_por_k(scores, tabla_k$k), by = "k")
  k <- if (is.na(k_fijo)) elegir_k_regla(tabla_k) else k_fijo
  set.seed(semilla)
  km <- kmeans(scores, centers = k, nstart = 50, iter.max = 50)
  varianza <- pca_obj$pca$sdev^2 / sum(pca_obj$pca$sdev^2)
  cl_m <- km$cluster[idx]
  list(
    mat = mat, mat_scaled = mat_scaled, scores = scores, n_comp_80 = pca_obj$n_comp_80, n_comp_paralelo = n_par, n_comp = n_comp,
    varianza_usados = sum(varianza[1:n_comp]), tabla_k = tabla_k, k = k, km = km,
    silueta = if (length(unique(cl_m)) > 1) mean(cluster::silhouette(cl_m, d)[, 3]) else NA_real_,
    davies_bouldin = davies_bouldin_manual(scores, km$cluster),
    asignacion = tibble::tibble(id = rownames(mat), cluster = as.integer(km$cluster))
  )
}

cluster_mayor <- function(cluster) as.integer(names(which.max(table(cluster))))

persistencia_pequenos <- function(referencia, nueva) {
  mayor_ref <- cluster_mayor(referencia$cluster)
  grupos_nuevos <- split(nueva$id, nueva$cluster)
  purrr::map_dfr(setdiff(sort(unique(referencia$cluster)), mayor_ref), function(cl) {
    A <- referencia$id[referencia$cluster == cl]
    presentes <- intersect(A, nueva$id)
    jac <- if (length(presentes) == 0) NA_real_ else max(sapply(grupos_nuevos, function(B) length(intersect(presentes, B)) / length(union(presentes, B))))
    tibble::tibble(
      cluster_original = cl, n_original = length(A), miembros_originales = paste(sort(A), collapse = ", "),
      n_presentes = length(presentes), jaccard_max = round(jac, 3),
      salen_de_la_matriz = paste(sort(setdiff(A, nueva$id)), collapse = ", ")
    )
  })
}

ari_comunes <- function(referencia, nueva) {
  comunes <- intersect(referencia$id, nueva$id)
  ari_manual(referencia$cluster[match(comunes, referencia$id)], nueva$cluster[match(comunes, nueva$id)])
}

silueta_resumen <- function(scores, cl) {
  idx <- muestra_aleatoria(nrow(scores))
  mayor <- cluster_mayor(cl)
  cl <- cl[idx]
  sil <- cluster::silhouette(cl, dist(scores[idx, , drop = FALSE]))[, "sil_width"]
  tibble::tibble(
    k = length(unique(cl)), pct_filas_en_nucleo = round(100 * mean(cl == mayor), 1),
    silueta_global = round(mean(sil), 3), silueta_nucleo = round(mean(sil[cl == mayor]), 3),
    silueta_sin_nucleo = round(mean(sil[cl != mayor]), 3), silueta_promedio_de_clusters = round(mean(tapply(sil, cl, mean)), 3)
  )
}

evaluar_clusters <- function(ids, scores, cl) {
  idx <- muestra_estratificada(cl)
  cl_m <- cl[idx]
  d <- dist(scores[idx, , drop = FALSE])
  dv <- as.vector(d)
  pr <- pares(length(idx))
  a <- cl_m[pr$r]
  b <- cl_m[pr$c]
  sil <- cluster::silhouette(cl_m, d)
  silueta <- tibble::tibble(cluster = sil[, "cluster"], sil = sil[, "sil_width"]) |>
    dplyr::group_by(cluster) |>
    dplyr::summarise(silueta_media = round(mean(sil), 3), silueta_minima = round(min(sil), 3), pct_silueta_negativa = round(100 * mean(sil < 0), 1), .groups = "drop")
  mayor <- cluster_mayor(cl)
  purrr::map_dfr(sort(unique(cl)), function(j) {
    dentro <- a == j & b == j
    entre <- xor(a == j, b == j)
    n_j <- sum(cl == j)
    tibble::tibble(
      cluster = j, n = n_j, n_evaluados = sum(cl_m == j), es_nucleo = j == mayor,
      diametro = if (any(dentro)) round(max(dv[dentro]), 3) else 0,
      distancia_media_interna = if (any(dentro)) round(mean(dv[dentro]), 3) else 0,
      separacion_minima = round(min(dv[entre]), 3), distancia_media_a_otros = round(mean(dv[entre]), 3),
      razon_separacion_diametro = if (any(dentro)) round(min(dv[entre]) / max(dv[dentro]), 3) else NA_real_,
      miembros = if (n_j <= 25) paste(sort(ids[cl == j]), collapse = ", ") else paste0("Núcleo (", n_j, ")")
    )
  }) |>
    dplyr::left_join(silueta, by = "cluster")
}

medoides <- function(scores, k, metrica) {
  if (nrow(scores) <= n_max_pam) return(as.integer(cluster::pam(scores, k = k, metric = metrica, cluster.only = TRUE)))
  set.seed(semilla)
  as.integer(cluster::clara(scores, k = k, metric = metrica, samples = 50, pamLike = TRUE)$clustering)
}

metodos_alternativos <- function(ids, scores, mat, mat_scaled, cl) {
  idx <- muestra_estratificada(cl)
  ids <- ids[idx]
  scores <- scores[idx, , drop = FALSE]
  mat <- mat[idx, , drop = FALSE]
  mat_scaled <- mat_scaled[idx, , drop = FALSE]
  cl <- cl[idx]
  k <- length(unique(cl))
  referencia <- tibble::tibble(id = ids, cluster = cl)
  d <- dist(scores)
  correlacion <- suppressWarnings(stats::cor(t(mat)))
  correlacion[is.na(correlacion)] <- 0
  set.seed(semilla)
  particiones <- list(
    kmeans_sin_pca = as.integer(kmeans(mat_scaled, centers = k, nstart = 50, iter.max = 50)$cluster),
    ward_pca = as.integer(stats::cutree(stats::hclust(d, method = "ward.D2"), k = k)),
    pam_euclidea_pca = medoides(scores, k, "euclidean"),
    pam_manhattan_pca = medoides(scores, k, "manhattan"),
    promedio_correlacion = as.integer(stats::cutree(stats::hclust(stats::as.dist(1 - correlacion), method = "average"), k = k))
  )
  rm(correlacion)
  list(
    resumen = purrr::imap_dfr(particiones, function(p, metodo) tibble::tibble(
      metodo = metodo, k = k, n_muestra = length(idx), ari_vs_kmeans = round(ari_manual(cl, p), 3),
      silueta_en_componentes = round(mean(cluster::silhouette(p, d)[, 3]), 3), tamanos = tamanos(p)
    )),
    persistencia = purrr::imap_dfr(particiones, function(p, metodo) persistencia_pequenos(referencia, tibble::tibble(id = ids, cluster = p)) |>
      dplyr::mutate(metodo = metodo, .before = 1))
  )
}

anclaje_departamental <- function(ids, cl, datos) {
  principal <- datos |>
    dplyr::group_by(id, cod_dpto) |>
    dplyr::summarise(peso = sum(prop_votacion, na.rm = TRUE), .groups = "drop") |>
    dplyr::group_by(id) |>
    dplyr::slice_max(order_by = peso, n = 1, with_ties = FALSE) |>
    dplyr::ungroup()
  dpto <- principal$cod_dpto[match(ids, principal$id)]
  if (anyNA(dpto)) stop("Hay elementos sin departamento principal")
  niveles <- sort(unique(dpto))
  dp <- match(dpto, niveles)
  D <- length(niveles)
  etiquetas <- sort(unique(cl))
  ci <- match(cl, etiquetas)
  K <- length(etiquetas)
  mayor <- match(cluster_mayor(cl), etiquetas)
  pureza <- function(cx) {
    sel <- cx != mayor
    if (!any(sel)) return(NA_real_)
    tab <- matrix(tabulate((cx[sel] - 1L) * D + dp[sel], K * D), nrow = D)
    sum(apply(tab, 2, max)) / sum(sel)
  }
  set.seed(semilla)
  observado <- pureza(ci)
  nulo <- replicate(B_permutaciones, pureza(sample(ci)))
  clusters <- purrr::map_dfr(setdiff(seq_len(K), mayor), function(j) {
    miembros <- which(ci == j)
    m <- length(miembros)
    cuenta <- tabulate(dp[miembros], D)
    pureza_j <- max(cuenta) / m
    p_j <- NA_real_
    if (m >= 2) {
      nulo_j <- replicate(B_permutaciones, max(tabulate(dp[sample.int(length(dp), m)], D))) / m
      p_j <- (1 + sum(nulo_j >= pureza_j)) / (B_permutaciones + 1)
    }
    tibble::tibble(cluster = etiquetas[j], n = m, dpto_modal = as.integer(niveles[which.max(cuenta)]), pureza = round(pureza_j, 3), p_permutacion = p_j)
  })
  list(
    global = tibble::tibble(pureza_observada = round(observado, 3), pureza_esperada_azar = round(mean(nulo), 3), p_permutacion = (1 + sum(nulo >= observado)) / (B_permutaciones + 1)),
    clusters = clusters |> dplyr::left_join(catalogo_dptos, by = c("dpto_modal" = "cod_dpto")),
    dpto = dpto
  )
}

correspondencia_documental <- function(ids, cl) {
  pares_doc <- pares_documentados |>
    dplyr::filter(apellido_a %in% ids, apellido_b %in% ids)
  ia <- match(pares_doc$apellido_a, ids)
  ib <- match(pares_doc$apellido_b, ids)
  mayor <- cluster_mayor(cl)
  juntos <- function(x) x[ia] == x[ib] & x[ia] != mayor
  set.seed(semilla)
  observado <- sum(juntos(cl))
  nulo <- replicate(B_permutaciones, sum(juntos(sample(cl))))
  tibble::tibble(
    pares_evaluables = nrow(pares_doc), pares_juntos_observados = observado, pares_juntos_esperados_azar = round(mean(nulo), 3),
    p_permutacion = (1 + sum(nulo >= observado)) / (B_permutaciones + 1),
    pares_juntos = paste(paste(pares_doc$apellido_a, pares_doc$apellido_b, sep = "-")[juntos(cl)], collapse = "; ")
  )
}

asignar_centroide <- function(scores, centros) {
  distancias <- sapply(seq_len(nrow(centros)), function(j) rowSums(sweep(scores, 2, centros[j, ])^2))
  max.col(-matrix(distancias, nrow = nrow(scores)), ties.method = "first")
}

estabilidad_conjunta <- function(ids_t, scores_t, cl_t, ids_s, scores_s, cl_s) {
  pequenos_de <- function(ids, cl) ids[cl != cluster_mayor(cl)]
  k_t <- length(unique(cl_t))
  k_s <- length(unique(cl_s))
  comunes <- intersect(ids_t, ids_s)
  doble <- intersect(pequenos_de(ids_t, cl_t), pequenos_de(ids_s, cl_s))
  set.seed(semilla)
  replicas <- purrr::map_dfr(seq_len(B_bootstrap), function(b) {
    km_t <- kmeans(scores_t[sample(nrow(scores_t), replace = TRUE), , drop = FALSE], centers = k_t, nstart = 20, iter.max = 50)
    km_s <- kmeans(scores_s[sample(nrow(scores_s), replace = TRUE), , drop = FALSE], centers = k_s, nstart = 20, iter.max = 50)
    peq_t <- pequenos_de(ids_t, asignar_centroide(scores_t, km_t$centers))
    peq_s <- pequenos_de(ids_s, asignar_centroide(scores_s, km_s$centers))
    doble_b <- intersect(peq_t, peq_s)
    union_b <- union(doble_b, doble)
    tibble::tibble(
      replica = b, primer_apellido = comunes, pequeno_territorial = comunes %in% peq_t, pequeno_senado = comunes %in% peq_s,
      doble = comunes %in% doble_b, n_doble = length(doble_b),
      jaccard = if (length(union_b) == 0) NA_real_ else length(intersect(doble_b, doble)) / length(union_b)
    )
  })
  list(
    por_apellido = replicas |>
      dplyr::group_by(primer_apellido) |>
      dplyr::summarise(frec_pequeno_territorial = mean(pequeno_territorial), frec_pequeno_senado = mean(pequeno_senado), frec_doble_pertenencia = mean(doble), .groups = "drop") |>
      dplyr::mutate(doble_en_modelo = primer_apellido %in% doble) |>
      dplyr::filter(doble_en_modelo | frec_doble_pertenencia >= 0.10 | frec_pequeno_territorial >= 0.50) |>
      dplyr::arrange(dplyr::desc(frec_doble_pertenencia)),
    resumen = replicas |>
      dplyr::distinct(replica, n_doble, jaccard) |>
      dplyr::summarise(
        n_doble_original = length(doble), doble_original = paste(sort(doble), collapse = ", "),
        n_doble_medio_replicas = round(mean(n_doble), 2), jaccard_medio_con_original = round(mean(jaccard, na.rm = TRUE), 3),
        pct_replicas_identicas = round(100 * mean(jaccard == 1, na.rm = TRUE), 1)
      )
  )
}

estabilidad_bootstrap <- function(modelo) {
  cb <- fpc::clusterboot(
    modelo$scores, B = B_bootstrap, bootmethod = "boot",
    clustermethod = fpc::kmeansCBI, k = modelo$k, runs = 50,
    seed = semilla, count = FALSE, showplots = FALSE
  )
  tab <- table(cb$partition, modelo$km$cluster)
  tibble::tibble(cluster = as.integer(colnames(tab)[apply(tab, 1, which.max)]), jaccard_bootstrap = round(cb$bootmean, 3)) |>
    dplyr::distinct(cluster, .keep_all = TRUE)
}

consolidar_personas <- function(base) {
  base <- base |>
    dplyr::mutate(
      nombre1 = dplyr::coalesce(sub(" .*", "", nombres), ""),
      seg5 = dplyr::coalesce(substr(segundo_apellido, 1, 5), "")
    )
  unicos <- base |>
    dplyr::filter(seg5 != "") |>
    dplyr::distinct(primer_apellido, nombre1, seg5) |>
    dplyr::add_count(primer_apellido, nombre1, name = "n_personas") |>
    dplyr::filter(n_personas == 1) |>
    dplyr::transmute(primer_apellido, nombre1, seg5_imputado = seg5)
  base |>
    dplyr::left_join(unicos, by = c("primer_apellido", "nombre1")) |>
    dplyr::mutate(
      seg5 = dplyr::if_else(seg5 == "" & !is.na(seg5_imputado), seg5_imputado, seg5),
      persona = paste(primer_apellido, nombre1, seg5, sep = "|")
    ) |>
    dplyr::select(-seg5_imputado)
}

ganadores_persona <- function(base) {
  alcaldia <- base |>
    dplyr::filter(tipo_cargo == "alcaldia") |>
    dplyr::group_by(cod_mpio, fecha_eleccion) |>
    dplyr::slice_max(order_by = votos, n = 1, with_ties = FALSE) |>
    dplyr::ungroup() |>
    dplyr::transmute(persona, primer_apellido, fecha_eleccion, tipo_cargo, cod_dpto, cod_mpio, codigo_partido)
  gobernacion <- base |>
    dplyr::filter(tipo_cargo == "gobernacion") |>
    dplyr::group_by(cod_dpto, fecha_eleccion, persona, primer_apellido) |>
    dplyr::summarise(votos = sum(votos, na.rm = TRUE), codigo_partido = dplyr::first(codigo_partido), .groups = "drop") |>
    dplyr::group_by(cod_dpto, fecha_eleccion) |>
    dplyr::slice_max(order_by = votos, n = 1, with_ties = FALSE) |>
    dplyr::ungroup() |>
    dplyr::transmute(persona, primer_apellido, fecha_eleccion, tipo_cargo = "gobernacion", cod_dpto, cod_mpio = NA_integer_, codigo_partido)
  listas <- base |>
    dplyr::filter(tipo_cargo %in% c("asamblea", "camara"), curules == 1) |>
    dplyr::distinct(persona, primer_apellido, fecha_eleccion, tipo_cargo, cod_dpto, codigo_partido) |>
    dplyr::mutate(cod_mpio = NA_integer_)
  dplyr::bind_rows(alcaldia, gobernacion, listas)
}

ganadores_apellido <- function(base) {
  alcaldia <- base |>
    dplyr::filter(tipo_cargo == "alcaldia") |>
    dplyr::group_by(cod_mpio, fecha_eleccion) |>
    dplyr::slice_max(order_by = votos, n = 1, with_ties = FALSE) |>
    dplyr::ungroup() |>
    dplyr::transmute(primer_apellido, fecha_eleccion, tipo_cargo, cod_dpto, cod_mpio, codigo_partido)
  gobernacion <- base |>
    dplyr::filter(tipo_cargo == "gobernacion") |>
    dplyr::group_by(cod_dpto, fecha_eleccion, primer_apellido, segundo_apellido, nombres) |>
    dplyr::summarise(votos = sum(votos, na.rm = TRUE), codigo_partido = dplyr::first(codigo_partido), .groups = "drop") |>
    dplyr::group_by(cod_dpto, fecha_eleccion) |>
    dplyr::slice_max(order_by = votos, n = 1, with_ties = FALSE) |>
    dplyr::ungroup() |>
    dplyr::transmute(primer_apellido, fecha_eleccion, tipo_cargo = "gobernacion", cod_dpto, cod_mpio = NA_integer_, codigo_partido)
  listas <- base |>
    dplyr::filter(tipo_cargo %in% c("asamblea", "camara"), curules == 1) |>
    dplyr::distinct(primer_apellido, fecha_eleccion, tipo_cargo, cod_dpto, codigo_partido) |>
    dplyr::mutate(cod_mpio = NA_integer_)
  dplyr::bind_rows(alcaldia, gobernacion, listas)
}

universo_apellidos <- function(ganadores, umbral) {
  multicargo <- ganadores |>
    dplyr::group_by(primer_apellido) |>
    dplyr::summarise(n_tipos_cargo = dplyr::n_distinct(tipo_cargo), .groups = "drop") |>
    dplyr::filter(n_tipos_cargo > 1)
  hhi <- ganadores |>
    dplyr::filter(!is.na(cod_dpto)) |>
    dplyr::count(primer_apellido, cod_dpto, name = "victorias_dpto") |>
    dplyr::group_by(primer_apellido) |>
    dplyr::summarise(hhi = sum((victorias_dpto / sum(victorias_dpto))^2), .groups = "drop")
  intersect(multicargo$primer_apellido, hhi$primer_apellido[hhi$hhi >= umbral])
}

huella_estricta <- function(base, ganadores) {
  votos <- base |>
    dplyr::filter(votos > 0, !is.na(cod_mpio), !is.na(primer_apellido)) |>
    dplyr::group_by(primer_apellido, fecha_eleccion, tipo_cargo, cod_dpto, cod_mpio) |>
    dplyr::summarise(votos = sum(votos, na.rm = TRUE), votos_total_mpio = dplyr::first(votos_total_mpio), .groups = "drop") |>
    dplyr::mutate(prop_votacion = votos / votos_total_mpio)
  municipal <- ganadores |>
    dplyr::filter(tipo_cargo == "alcaldia") |>
    dplyr::distinct(primer_apellido, fecha_eleccion, tipo_cargo, cod_mpio) |>
    dplyr::inner_join(votos, by = c("primer_apellido", "fecha_eleccion", "tipo_cargo", "cod_mpio"))
  departamental <- ganadores |>
    dplyr::filter(tipo_cargo != "alcaldia") |>
    dplyr::distinct(primer_apellido, fecha_eleccion, tipo_cargo, cod_dpto) |>
    dplyr::inner_join(votos, by = c("primer_apellido", "fecha_eleccion", "tipo_cargo", "cod_dpto"))
  dplyr::bind_rows(municipal, departamental) |>
    dplyr::mutate(region = asignar_region(cod_dpto))
}

resumir_piloto <- function(modelo, datos, etiquetas, estabilidad) {
  dpto_id <- datos |>
    dplyr::group_by(id, cod_dpto) |>
    dplyr::summarise(peso = sum(prop_votacion, na.rm = TRUE), .groups = "drop") |>
    dplyr::group_by(id) |>
    dplyr::slice_max(order_by = peso, n = 1, with_ties = FALSE) |>
    dplyr::ungroup() |>
    dplyr::select(id, dpto_principal = cod_dpto)
  prop_id <- datos |>
    dplyr::group_by(id) |>
    dplyr::summarise(prop_media = mean(prop_votacion, na.rm = TRUE), n_municipios = dplyr::n_distinct(cod_mpio), .groups = "drop")
  miembros <- modelo$asignacion |>
    dplyr::left_join(dpto_id, by = "id") |>
    dplyr::left_join(prop_id, by = "id") |>
    dplyr::left_join(etiquetas, by = "id") |>
    dplyr::mutate(es_nucleo = cluster == cluster_mayor(cluster))
  clusters <- miembros |>
    dplyr::group_by(cluster, es_nucleo) |>
    dplyr::summarise(
      n = dplyr::n(), prop_media = round(mean(prop_media), 3),
      dpto_modal = as.integer(names(which.max(table(dpto_principal)))),
      pureza_dpto = round(max(table(dpto_principal)) / dplyr::n(), 3),
      miembros = if (dplyr::n() <= 25) paste(sort(etiqueta), collapse = "; ") else paste0("Núcleo (", dplyr::n(), ")"),
      .groups = "drop"
    ) |>
    dplyr::left_join(estabilidad, by = "cluster") |>
    dplyr::left_join(catalogo_dptos, by = c("dpto_modal" = "cod_dpto"))
  list(miembros = miembros, clusters = clusters)
}

mapa_cluster_dominante <- function(datos, asignacion, titulo, archivo) {
  cluster_mpio <- datos |>
    dplyr::inner_join(asignacion, by = "id") |>
    dplyr::group_by(cod_mpio, cluster) |>
    dplyr::summarise(peso = mean(prop_votacion, na.rm = TRUE), .groups = "drop") |>
    dplyr::group_by(cod_mpio) |>
    dplyr::slice_max(order_by = peso, n = 1, with_ties = FALSE) |>
    dplyr::ungroup() |>
    dplyr::mutate(clave = as.character(cluster))
  tamanos_cl <- table(as.character(asignacion$cluster))
  claves <- names(tamanos_cl)[order(as.numeric(names(tamanos_cl)))]
  nucleo <- names(tamanos_cl)[which.max(tamanos_cl)]
  otros <- setdiff(claves, nucleo)
  colores <- stats::setNames(rep("#C498C9", length(claves)), claves)
  colores[otros] <- rep_len(c("#2C5697", "#F8CD00", "#00A274", "#EE620A", "#008CA7", "#C8177E", "#1F3F70", "#9DB3D9", "#5F82BC", "#7A5C99", "#B79A00", "#5A5A5A"), length(otros))
  etiquetas <- stats::setNames(paste0("Clúster ", claves, " · ", ifelse(claves == nucleo, "núcleo mayoritario", paste0(as.integer(tamanos_cl[claves]), " miembros"))), claves)
  mapa <- caribe_sf |>
    dplyr::left_join(cluster_mpio, by = "cod_mpio")
  grafica <- ggplot2::ggplot(mapa) +
    ggplot2::geom_sf(ggplot2::aes(fill = clave), color = "white", linewidth = 0.06) +
    ggplot2::geom_sf(data = contorno_caribe, fill = NA, color = "white", linewidth = 0.5) +
    ggplot2::scale_fill_manual(values = colores, breaks = claves, labels = etiquetas, na.value = "#EFEFEF", name = NULL) +
    ggplot2::labs(title = titulo, subtitle = "Clúster con mayor proporción promedio de votación en cada municipio; en morado claro, el núcleo mayoritario", caption = "Fuente: elaboración propia con datos del CEDAE-Registraduría.") +
    ggplot2::theme_void(base_family = "sans") +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", color = "#2C5697", size = 14),
      plot.subtitle = ggplot2::element_text(color = "#444444", size = 10, margin = ggplot2::margin(t = 4, b = 8)),
      plot.caption = ggplot2::element_text(color = "#444444", size = 8, hjust = 0),
      legend.position = "right",
      legend.text = ggplot2::element_text(size = 9, color = "#1A1A1A"),
      plot.background = ggplot2::element_rect(fill = "white", color = NA),
      plot.margin = ggplot2::margin(12, 12, 12, 12)
    )
  ggplot2::ggsave(file.path(carpeta_graficas, archivo), sin_textos_figura(grafica), width = 9, height = 7, dpi = 300)
}

#============================#
# carga de los modelos
#============================#
k_de <- function(res) length(unique(res$km_obj$cluster))

columnas_base <- c("fecha_eleccion", "tipo_cargo", "cod_dpto", "cod_mpio", "codigo_partido", "primer_apellido", "segundo_apellido", "nombres", "votos", "curules", "votos_total_mpio", "prop_votacion", "region")

cargar_modelos <- function() {
  rutas <- c(
    terr = "03_model/output/01_analisis_territorial_final_depurado/objetos_descriptivos.RData",
    sen = "03_model/output/02_senado_final_depurado_validacion/objetos_descriptivos.RData",
    pres = "03_model/output/03_presidencia_final_depurado_validacion/objetos_descriptivos.RData"
  )
  faltan <- rutas[!file.exists(rutas)]
  if (length(faltan) > 0) stop("Faltan los objetos de 03_model: ", paste(faltan, collapse = ", "))
  env_terr <- new.env(); load(rutas[["terr"]], envir = env_terr)
  env_sen <- new.env(); load(rutas[["sen"]], envir = env_sen)
  env_pres <- new.env(); load(rutas[["pres"]], envir = env_pres)
  equivalencia_regiones <- tibble::tibble(
    region_modelo = names(env_terr$config_regiones),
    region = purrr::map_chr(env_terr$config_regiones, "filtro"),
    modelo_senado = c("Caribe", "Antioquia_Eje", "Andina_Centro", "Pacifico", "Llanos", "Amazonia")
  )
  if (!identical(equivalencia_regiones$region_modelo, c("caribe", "antioquia", "andina", "pacifico", "llanos", "amazonia"))) stop("Cambió el orden de config_regiones")
  modelos <- c(
    purrr::imap(env_terr$resultados_regionales, ~ list(flujo = "Territorial", modelo = .y, res = .x, datos = .x$datos_region)),
    purrr::imap(env_sen$resultados_senado, ~ list(flujo = "Senado", modelo = .y, res = .x, datos = .x$datos_modelo)),
    purrr::imap(env_pres$resultados_presidencia, ~ list(flujo = "Presidencia", modelo = .y, res = .x, datos = .x$datos_modelo))
  )
  names(modelos) <- paste(purrr::map_chr(modelos, "flujo"), purrr::map_chr(modelos, "modelo"), sep = "_")
  if (length(modelos) != 20) stop("Se esperaban 20 modelos")
  list2env(list(
    env_terr = env_terr, env_sen = env_sen, env_pres = env_pres,
    catalogo_dptos = env_terr$catalogo_dptos, equivalencia_regiones = equivalencia_regiones,
    modelos = modelos, modelos_sin_pres = modelos[purrr::map_chr(modelos, "flujo") != "Presidencia"]
  ), envir = .GlobalEnv)
  invisible(TRUE)
}

obtener_ganadores_nacional <- function() en_cache("ganadores_personas_nacional", ganadores_persona(consolidar_personas(env_terr$base_total |> dplyr::select(dplyr::all_of(columnas_base)))) |> dplyr::mutate(region = asignar_region(cod_dpto)))

cargar_caribe_sf <- function() {
  sf::sf_use_s2(FALSE)
  caribe <- rio::import("01_import_data/input/geografia/db_sf_mpio.rds") |>
    sf::st_as_sf() |>
    dplyr::select(cod_dpto, cod_mpio, geometry) |>
    dplyr::mutate(cod_dpto = as.integer(cod_dpto), cod_mpio = as.integer(cod_mpio)) |>
    dplyr::filter(cod_dpto %in% dptos_caribe)
  list2env(list(
    caribe_sf = caribe,
    contorno_caribe = caribe |> dplyr::group_by(cod_dpto) |> dplyr::summarise(.groups = "drop")
  ), envir = .GlobalEnv)
  invisible(TRUE)
}

obtener_base_senado <- function() en_cache("base_senado_personas", consolidar_personas(env_sen$base_senado))

filtrar_territorio_ganado <- function(datos, ganadores, unidad) {
  dplyr::bind_rows(
    datos |>
      dplyr::filter(tipo_cargo == "alcaldia") |>
      dplyr::semi_join(ganadores |> dplyr::filter(tipo_cargo == "alcaldia") |> dplyr::distinct(dplyr::across(dplyr::all_of(c(unidad, "fecha_eleccion", "tipo_cargo", "cod_mpio")))), by = c(unidad, "fecha_eleccion", "tipo_cargo", "cod_mpio")),
    datos |>
      dplyr::filter(tipo_cargo != "alcaldia") |>
      dplyr::semi_join(ganadores |> dplyr::filter(tipo_cargo != "alcaldia") |> dplyr::distinct(dplyr::across(dplyr::all_of(c(unidad, "fecha_eleccion", "tipo_cargo", "cod_dpto")))), by = c(unidad, "fecha_eleccion", "tipo_cargo", "cod_dpto"))
  )
}
