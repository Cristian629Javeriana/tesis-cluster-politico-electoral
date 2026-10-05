rm(list = ls())
source("00_packages.R")
# ============================================================
# 05 — COMPOSICIÓN DE LOS CLÚSTERES PARA CADA k CANDIDATO
# Ubicación: 04_analysis/scr/05_clusters_por_k.R
# Reajusta k-means (misma semilla y nstart que 03_model) para cada k evaluado
# y mide si los clústeres pequeños del k final reaparecen con otros k.
# Uso en la tesis: Cap. 5, §5.3 (robustez de la elección de k).
# Control: en el k final, jaccard_max debe ser 1 (reproduce el modelo original).
# ============================================================
options(stringsAsFactors = FALSE, scipen = 999)
semilla <- 123
salida  <- "04_analysis/output/05_clusters_por_k"
dir.create(salida, recursive = TRUE, showWarnings = FALSE)

rdata_terr <- "03_model/output/01_analisis_territorial_final_depurado/objetos_descriptivos.RData"
rdata_sen  <- "03_model/output/02_senado_final_depurado_validacion/objetos_descriptivos.RData"
if (!file.exists(rdata_terr) || !file.exists(rdata_sen)) stop("Faltan los objetos de 03_model.")

env_terr <- new.env(); load(rdata_terr, envir = env_terr)
env_sen  <- new.env(); load(rdata_sen,  envir = env_sen)

persistencia_modelo <- function(res, flujo, modelo) {
  scores    <- as.matrix(res$scores)
  km_df     <- res$km_df
  apellidos <- km_df$primer_apellido
  k_final   <- length(unique(km_df$cluster))
  k_cand    <- sort(unique(c(res$config$k_candidatos, k_final)))
  k_cand    <- k_cand[k_cand >= 2 & k_cand < nrow(scores)]

  pertenencia <- purrr::map_dfr(k_cand, function(k) {
    set.seed(semilla)
    km <- kmeans(scores, centers = k, nstart = 50)
    tibble::tibble(flujo = flujo, modelo = modelo, k = k,
                   primer_apellido = apellidos, cluster = as.integer(km$cluster)) |>
      dplyr::add_count(k, cluster, name = "tamano_cluster")
  })

  tam      <- table(km_df$cluster)
  mayor    <- as.integer(names(tam)[which.max(tam)])
  pequenos <- setdiff(sort(unique(km_df$cluster)), mayor)

  persistencia <- purrr::map_dfr(pequenos, function(cl) {
    A <- km_df$primer_apellido[km_df$cluster == cl]
    purrr::map_dfr(k_cand, function(kk) {
      pk  <- pertenencia[pertenencia$k == kk, ]
      jac <- sapply(split(pk$primer_apellido, pk$cluster),
                    function(Bset) length(intersect(A, Bset)) / length(union(A, Bset)))
      tibble::tibble(flujo = flujo, modelo = modelo, k_final = k_final,
                     cluster_final = cl, n_apellidos = length(A),
                     apellidos = paste(sort(A), collapse = ", "),
                     k = kk, jaccard_max = round(max(jac), 3), identico = max(jac) == 1)
    })
  })

  list(pertenencia = pertenencia, persistencia = persistencia)
}

res_list <- list()
for (r in names(env_terr$resultados_regionales)) {
  cat("Territorial:", r, "\n")
  res_list[[paste0("terr_", r)]] <- persistencia_modelo(env_terr$resultados_regionales[[r]], "Territorial", r)
}
for (m in names(env_sen$resultados_senado)) {
  cat("Senado:", m, "\n")
  res_list[[paste0("sen_", m)]] <- persistencia_modelo(env_sen$resultados_senado[[m]], "Senado", m)
}

pertenencia  <- dplyr::bind_rows(lapply(res_list, `[[`, "pertenencia"))
persistencia <- dplyr::bind_rows(lapply(res_list, `[[`, "persistencia"))

persistencia_ancha <- persistencia |>
  tidyr::pivot_wider(id_cols = c(flujo, modelo, k_final, cluster_final, n_apellidos, apellidos),
                     names_from = k, names_prefix = "k_", values_from = jaccard_max)

data.table::fwrite(pertenencia,        file.path(salida, "01_pertenencia_por_k.csv"), bom = TRUE)
data.table::fwrite(persistencia,       file.path(salida, "02_persistencia_clusters_pequenos_larga.csv"), bom = TRUE)
data.table::fwrite(persistencia_ancha, file.path(salida, "03_persistencia_clusters_pequenos_ancha.csv"), bom = TRUE)

cat("\n=== Control: en el k final todos deben ser idénticos ===\n")
print(persistencia |> dplyr::filter(k == k_final) |> dplyr::count(flujo, modelo, identico), n = Inf)
cat("\n=== Jaccard máximo de cada clúster pequeño según k (territorial) ===\n")
print(persistencia_ancha |> dplyr::filter(flujo == "Territorial"), n = Inf, width = Inf)
