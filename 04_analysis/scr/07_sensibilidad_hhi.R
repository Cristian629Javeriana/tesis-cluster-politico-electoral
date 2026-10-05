rm(list = ls())
source("00_packages.R")
# ============================================================
# 07 — SENSIBILIDAD DEL UMBRAL HHI (0,15 / 0,25 / 0,35)
# Ubicación: 04_analysis/scr/07_sensibilidad_hhi.R
# Reconstruye la matriz regional con cada umbral usando los objetos guardados
# por 03_model (base_total, ganadores_final, HHI) y las mismas funciones del
# modelo territorial. k fijo por región (config_regiones), sin reajustarlo.
# Control: con 0,25 el ARI frente al modelo original debe ser 1.
# Uso en la tesis: Cap. 5, §5.5 o Discusión (robustez del filtro).
# ============================================================
options(stringsAsFactors = FALSE, scipen = 999)
semilla_modelos <- 123
umbrales        <- c(0.15, 0.25, 0.35)
regiones_sens   <- c("caribe", "pacifico")   # usar names(config_regiones) para las seis
umbral_varianza_pca <- 0.80
salida <- "04_analysis/output/07_sensibilidad_hhi"
dir.create(salida, recursive = TRUE, showWarnings = FALSE)

rdata_terr <- "03_model/output/01_analisis_territorial_final_depurado/objetos_descriptivos.RData"
if (!file.exists(rdata_terr)) stop("Faltan los objetos de 03_model.")
env <- new.env(); load(rdata_terr, envir = env)
config_regiones <- env$config_regiones

# --- Funciones copiadas de 03_model/scr/01_analisis_territorial_final_depurado.R ---
construir_matriz_apellido_mpio <- function(datos_region) {
  mat <- datos_region |>
    group_by(primer_apellido, cod_mpio) |>
    summarise(valor = mean(prop_votacion, na.rm = TRUE), .groups = "drop") |>
    tidyr::pivot_wider(id_cols = primer_apellido, names_from = cod_mpio,
                       values_from = valor, values_fill = 0) |>
    tibble::column_to_rownames("primer_apellido") |>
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
  mat_scaled <- scale(mat); mat_scaled[!is.finite(mat_scaled)] <- 0; as.matrix(mat_scaled)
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
    set.seed(semilla_modelos)
    ap <- psych::fa.parallel(mat_scaled, fa = "pc", n.iter = 100, plot = FALSE, show.legend = FALSE)
    n <- as.integer(ap$ncomp)
  }, error = function(e) cat("Análisis paralelo con error:", conditionMessage(e), "\n"))
  n
}
ari_manual <- function(a, b) {
  tab <- table(a, b); n <- sum(tab)
  sc <- sum(choose(tab, 2)); sa <- sum(choose(rowSums(tab), 2)); sb <- sum(choose(colSums(tab), 2))
  esperado <- sa * sb / choose(n, 2); maximo <- (sa + sb) / 2
  if (maximo == esperado) return(NA_real_)
  (sc - esperado) / (maximo - esperado)
}

# --- Reconstrucción de ganadores_con_mpio (igual que en 03_model) ---
votos_municipio <- env$base_total |>
  filter(votos > 0, !is.na(cod_mpio), !is.na(primer_apellido)) |>
  group_by(primer_apellido, fecha_eleccion, tipo_cargo, cod_dpto, cod_mpio) |>
  summarise(votos = sum(votos, na.rm = TRUE),
            votos_total_mpio = first(votos_total_mpio),
            prop_votacion = sum(votos, na.rm = TRUE) / first(votos_total_mpio),
            .groups = "drop")

ganadores_con_mpio <- env$ganadores_final |>
  distinct(primer_apellido, fecha_eleccion, tipo_cargo, codigo_partido) |>
  inner_join(votos_municipio, by = c("primer_apellido", "fecha_eleccion", "tipo_cargo"))

catalogo_regiones <- tibble::tibble(
  cod_dpto = c(8, 13, 20, 23, 44, 47, 70, 88, 5, 17, 63, 66, 11, 25, 15, 68, 54, 73, 41,
               27, 76, 19, 52, 50, 81, 85, 99, 18, 86, 91, 94, 95, 97),
  region = c(rep("caribe", 8), rep("antioquia_eje_cafetero", 4), rep("andina_centro", 7),
             rep("pacifico", 4), rep("llanos", 4), rep("amazonia", 6))
)

resumen <- tibble::tibble(); persistencia <- tibble::tibble(); pertenencia <- tibble::tibble()

for (u in umbrales) {
  apellidos_u <- env$apellidos_multicargo |>
    filter(primer_apellido %in% env$concentracion_apellidos$primer_apellido[env$concentracion_apellidos$hhi >= u])

  gmr <- ganadores_con_mpio |>
    filter(primer_apellido %in% apellidos_u$primer_apellido) |>
    left_join(catalogo_regiones, by = "cod_dpto") |>
    mutate(region = coalesce(region, "otros")) |>
    filter(region != "otros")

  for (r in regiones_sens) {
    cfg <- config_regiones[[r]]
    cat("Umbral", u, "- región", r, "\n")
    mat <- construir_matriz_apellido_mpio(gmr |> filter(region == cfg$filtro))
    mat_scaled <- escalar_matriz(mat)
    pca_obj <- calcular_pca(mat_scaled, umbral_varianza_pca)
    n_par <- calcular_componentes_paralelo(mat_scaled)
    if (is.na(n_par) || n_par < 1) n_par <- pca_obj$n_comp_80
    n_comp <- max(1, min(n_par, ncol(pca_obj$pca$x), nrow(mat_scaled) - 1))
    scores <- as.matrix(pca_obj$pca$x[, 1:n_comp, drop = FALSE])

    set.seed(semilla_modelos)
    km <- kmeans(scores, centers = cfg$k_final, nstart = 50)
    sil <- mean(cluster::silhouette(km$cluster, dist(scores))[, 3])
    km_u <- tibble::tibble(primer_apellido = rownames(mat), cluster = as.integer(km$cluster))
    pertenencia <- bind_rows(pertenencia, km_u |> mutate(umbral = u, region = r, .before = 1))

    tam <- table(km_u$cluster)
    mayor <- as.integer(names(tam)[which.max(tam)])
    peq <- km_u |> filter(cluster != mayor) |> group_by(cluster) |>
      summarise(ap = paste(sort(primer_apellido), collapse = ", "), .groups = "drop")

    # Referencia: modelo original (umbral 0,25)
    ref <- env$resultados_regionales[[r]]$km_df
    comunes <- intersect(ref$primer_apellido, km_u$primer_apellido)
    ari <- ari_manual(ref$cluster[match(comunes, ref$primer_apellido)],
                      km_u$cluster[match(comunes, km_u$primer_apellido)])

    resumen <- bind_rows(resumen, tibble::tibble(
      umbral = u, region = r, k = cfg$k_final, n_apellidos = nrow(mat), n_comp_usados = n_comp,
      silueta = round(sil, 3), tamanos = paste(sort(as.integer(tam), decreasing = TRUE), collapse = "/"),
      ari_vs_original_apellidos_comunes = round(ari, 3),
      clusters_pequenos = paste(paste0("{", peq$ap, "}"), collapse = " ; ")
    ))

    tam_ref <- table(ref$cluster)
    mayor_ref <- as.integer(names(tam_ref)[which.max(tam_ref)])
    for (cl in setdiff(sort(unique(ref$cluster)), mayor_ref)) {
      A <- ref$primer_apellido[ref$cluster == cl]
      presentes <- intersect(A, km_u$primer_apellido)
      jac <- sapply(split(km_u$primer_apellido, km_u$cluster),
                    function(Bset) length(intersect(A, Bset)) / length(union(A, Bset)))
      jac_pres <- if (length(presentes) > 0) {
        sapply(split(km_u$primer_apellido, km_u$cluster),
               function(Bset) length(intersect(presentes, Bset)) / length(union(presentes, Bset)))
      } else NA_real_
      persistencia <- bind_rows(persistencia, tibble::tibble(
        umbral = u, region = r, cluster_original = cl,
        apellidos_originales = paste(sort(A), collapse = ", "),
        n_presentes_en_matriz = length(presentes), n_originales = length(A),
        jaccard_max = round(max(jac), 3),
        jaccard_max_solo_presentes = round(max(jac_pres), 3),
        salen_de_la_matriz = paste(sort(setdiff(A, km_u$primer_apellido)), collapse = ", ")
      ))
    }
  }
}

data.table::fwrite(resumen,      file.path(salida, "01_resumen_sensibilidad_hhi.csv"), bom = TRUE)
data.table::fwrite(persistencia, file.path(salida, "02_persistencia_clusters_por_umbral.csv"), bom = TRUE)
data.table::fwrite(pertenencia,  file.path(salida, "03_pertenencia_por_umbral.csv"), bom = TRUE)

cat("\n=== Resumen por umbral (con 0,25 el ARI debe ser 1) ===\n")
print(resumen, n = Inf, width = Inf)
cat("\n=== Persistencia de los clústeres pequeños originales ===\n")
print(persistencia |> select(umbral, region, cluster_original, n_presentes_en_matriz, n_originales,
                             jaccard_max, jaccard_max_solo_presentes, salen_de_la_matriz), n = Inf)
