rm(list = ls())
source("00_packages.R")
# ============================================================
# 06 — LÍNEA BASE SIMPLE VS. K-MEANS (flujo territorial)
# Ubicación: 04_analysis/scr/06_linea_base.R
# Regla simple: un apellido es "élite" si su proporción promedio de votación
# está en el percentil q de su región; se agrupa por su departamento principal.
# Se compara con los clústeres pequeños de k-means (coincidencia y ARI).
# Uso en la tesis: Cap. 5 (qué agrega k-means frente a una regla simple).
# ============================================================
options(stringsAsFactors = FALSE, scipen = 999)
salida <- "04_analysis/output/06_linea_base"
dir.create(salida, recursive = TRUE, showWarnings = FALSE)
cuantiles <- c(0.80, 0.90, 0.95)

rdata_terr <- "03_model/output/01_analisis_territorial_final_depurado/objetos_descriptivos.RData"
if (!file.exists(rdata_terr)) stop("Faltan los objetos de 03_model.")
env_terr <- new.env(); load(rdata_terr, envir = env_terr)

ari_manual <- function(a, b) {
  tab <- table(a, b); n <- sum(tab)
  sc <- sum(choose(tab, 2)); sa <- sum(choose(rowSums(tab), 2)); sb <- sum(choose(colSums(tab), 2))
  esperado <- sa * sb / choose(n, 2); maximo <- (sa + sb) / 2
  if (maximo == esperado) return(NA_real_)
  (sc - esperado) / (maximo - esperado)
}

linea_base_region <- function(res, region) {
  km_df <- res$km_df
  tam   <- table(km_df$cluster)
  mayor <- as.integer(names(tam)[which.max(tam)])

  perfil <- res$datos_region |>
    dplyr::filter(primer_apellido %in% km_df$primer_apellido) |>
    dplyr::group_by(primer_apellido) |>
    dplyr::summarise(
      prop_media = mean(prop_votacion, na.rm = TRUE),
      n_mpios    = dplyr::n_distinct(cod_mpio),
      dpto_ppal  = { s <- tapply(prop_votacion, cod_dpto, sum, na.rm = TRUE); as.integer(names(s)[which.max(s)]) },
      .groups = "drop"
    ) |>
    dplyr::left_join(km_df |> dplyr::select(primer_apellido, cluster), by = "primer_apellido") |>
    dplyr::mutate(
      pequeno_kmeans = cluster != mayor,
      grupo_kmeans   = dplyr::if_else(pequeno_kmeans, paste0("C", cluster), "nucleo")
    )

  resumen <- purrr::map_dfr(cuantiles, function(q) {
    umbral <- stats::quantile(perfil$prop_media, q, na.rm = TRUE)
    p <- perfil |>
      dplyr::mutate(elite = prop_media >= umbral,
                    grupo_base = dplyr::if_else(elite, paste0("D", dpto_ppal), "nucleo"))
    n_peq   <- sum(p$pequeno_kmeans)
    n_elite <- sum(p$elite)
    n_ambos <- sum(p$pequeno_kmeans & p$elite)
    tibble::tibble(
      region = region, cuantil = q, umbral_prop = round(umbral, 3),
      n_apellidos = nrow(p), n_pequenos_kmeans = n_peq, n_elite_base = n_elite, n_en_ambos = n_ambos,
      pct_pequenos_captados_por_base = round(100 * n_ambos / max(n_peq, 1), 1),
      pct_elite_en_pequenos_kmeans   = round(100 * n_ambos / max(n_elite, 1), 1),
      ari_particiones = round(ari_manual(p$grupo_base, p$grupo_kmeans), 3),
      pequenos_no_elite = paste(sort(p$primer_apellido[p$pequeno_kmeans & !p$elite]), collapse = ", "),
      n_elite_fuera_pequenos = sum(p$elite & !p$pequeno_kmeans)
    )
  })

  umbral90 <- stats::quantile(perfil$prop_media, 0.90, na.rm = TRUE)
  detalle <- perfil |>
    dplyr::mutate(region = region, elite_p90 = prop_media >= umbral90) |>
    dplyr::filter(pequeno_kmeans | elite_p90) |>
    dplyr::arrange(dplyr::desc(prop_media))

  list(resumen = resumen, detalle = detalle)
}

res_list <- lapply(names(env_terr$resultados_regionales), function(r) {
  cat("Línea base:", r, "\n")
  linea_base_region(env_terr$resultados_regionales[[r]], r)
})

resumen <- dplyr::bind_rows(lapply(res_list, `[[`, "resumen"))
detalle <- dplyr::bind_rows(lapply(res_list, `[[`, "detalle")) |>
  dplyr::left_join(env_terr$catalogo_dptos, by = c("dpto_ppal" = "cod_dpto"))

data.table::fwrite(resumen, file.path(salida, "01_comparacion_linea_base_resumen.csv"), bom = TRUE)
data.table::fwrite(detalle, file.path(salida, "02_detalle_apellidos_p90.csv"), bom = TRUE)

cat("\n=== Línea base vs. k-means ===\n")
print(resumen |> dplyr::select(region, cuantil, n_pequenos_kmeans, n_elite_base, n_en_ambos,
                               pct_pequenos_captados_por_base, ari_particiones), n = Inf)
