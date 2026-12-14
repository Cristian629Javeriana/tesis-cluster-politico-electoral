rm(list = ls())
source("00_packages.R")
# ============================================================
# 04 — ESTABILIDAD BOOTSTRAP DE LOS CLÚSTERES
# Ubicación: 04_analysis/scr/04_estabilidad_bootstrap.R
# Jaccard bootstrap por clúster (Hennig, 2007) para los modelos territorial y
# del Senado. Solo lee los objetos guardados por 03_model; no modifica nada.
# Uso en la tesis: Cap. 5 (§5.1.2 y §5.4).
# Lectura: >= 0,85 muy estable; 0,75-0,85 estable; 0,60-0,75 patrón con
# cautela; 0,50-0,60 débil; < 0,50 el clúster se disuelve.
# ============================================================
options(stringsAsFactors = FALSE, scipen = 999)
B_boot  <- 100
semilla <- 123
salida  <- "04_analysis/output/04_estabilidad_bootstrap"
dir.create(salida, recursive = TRUE, showWarnings = FALSE)

rdata_terr <- "03_model/output/01_analisis_territorial_final_depurado/objetos_descriptivos.RData"
rdata_sen  <- "03_model/output/02_senado_final_depurado_validacion/objetos_descriptivos.RData"
if (!file.exists(rdata_terr) || !file.exists(rdata_sen)) stop("Faltan los objetos de 03_model. Corre primero los modelos.")

env_terr <- new.env(); load(rdata_terr, envir = env_terr)
env_sen  <- new.env(); load(rdata_sen,  envir = env_sen)

kmeans_cbi_tesis <- function(data, k) {
  km <- tryCatch(
    kmeans(data, centers = k, nstart = 50),
    error = function(e) kmeans(data, centers = k, nstart = 50, iter.max = 100, algorithm = "Lloyd")
  )
  list(result = km, nc = k, clusterlist = lapply(seq_len(k), function(i) km$cluster == i), partition = km$cluster, clustermethod = "kmeans")
}

estabilidad_modelo <- function(res, flujo, modelo) {
  scores <- as.matrix(res$scores)
  km_df  <- res$km_df
  k      <- length(unique(km_df$cluster))

  cb <- fpc::clusterboot(
    scores, B = B_boot, bootmethod = "boot",
    clustermethod = kmeans_cbi_tesis, k = k,
    seed = semilla, count = FALSE, showplots = FALSE
  )

  # Emparejar cada clúster del bootstrap con el clúster original por mayoría de apellidos
  tab   <- table(cb$partition, km_df$cluster)
  orig  <- as.integer(colnames(tab)[apply(tab, 1, which.max)])
  coinc <- apply(tab, 1, max) / rowSums(tab)

  purrr::map_dfr(seq_len(nrow(tab)), function(j) {
    ap  <- km_df$primer_apellido[km_df$cluster == orig[j]]
    jac <- cb$bootmean[j]
    tibble::tibble(
      flujo = flujo,
      modelo = modelo,
      cluster = orig[j],
      n_apellidos = length(ap),
      jaccard_medio = round(jac, 3),
      veces_disuelto = cb$bootbrd[j],
      veces_recuperado = cb$bootrecover[j],
      b_replicas = B_boot,
      coincidencia_con_particion_original = round(coinc[j], 3),
      lectura = dplyr::case_when(
        jac >= 0.85 ~ "Muy estable",
        jac >= 0.75 ~ "Estable",
        jac >= 0.60 ~ "Patrón con cautela",
        jac >= 0.50 ~ "Débil",
        TRUE        ~ "Se disuelve"
      ),
      apellidos = if (length(ap) <= 20) paste(sort(ap), collapse = ", ") else paste0("Núcleo mayoritario (", length(ap), " apellidos)")
    )
  })
}

resultados <- list()
for (r in names(env_terr$resultados_regionales)) {
  cat("Bootstrap territorial:", r, "\n")
  resultados[[paste0("terr_", r)]] <- tryCatch(
    estabilidad_modelo(env_terr$resultados_regionales[[r]], "Territorial", r),
    error = function(e) { cat("  Error:", conditionMessage(e), "\n"); NULL })
}
for (m in names(env_sen$resultados_senado)) {
  cat("Bootstrap Senado:", m, "\n")
  resultados[[paste0("sen_", m)]] <- tryCatch(
    estabilidad_modelo(env_sen$resultados_senado[[m]], "Senado", m),
    error = function(e) { cat("  Error:", conditionMessage(e), "\n"); NULL })
}

tabla <- dplyr::bind_rows(resultados) |> dplyr::arrange(flujo, modelo, cluster)
data.table::fwrite(tabla, file.path(salida, "01_estabilidad_bootstrap_clusters.csv"), bom = TRUE)

tabla_pequenos <- tabla |> dplyr::filter(n_apellidos <= 20)
data.table::fwrite(tabla_pequenos, file.path(salida, "02_estabilidad_clusters_pequenos.csv"), bom = TRUE)

cat("\n=== Estabilidad de los clústeres pequeños ===\n")
print(tabla_pequenos |> dplyr::select(flujo, modelo, cluster, n_apellidos, jaccard_medio, lectura, apellidos), n = Inf)
