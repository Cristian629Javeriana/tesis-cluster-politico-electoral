rm(list=ls())
source("00_packages.R")
#============================#
# 04_analysis/scr/09_diagnostico_matrices.R
#============================#

#============================#
# setup
#============================#
salida <- "04_analysis/output/09_diagnostico_matrices"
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
exportar(purrr::map_dfr(modelos, function(m) {
  varianza <- m$res$pca$sdev^2 / sum(m$res$pca$sdev^2)
  n <- m$res$n_comp_usados
  tibble::tibble(
    flujo = m$flujo, modelo = m$modelo, n_filas = nrow(m$res$mat), n_municipios = ncol(m$res$mat),
    n_comp_usados = n, varianza_comp1 = round(varianza[1], 4), varianza_comp2 = round(varianza[2], 4),
    varianza_acumulada_usados = round(sum(varianza[1:n]), 4), n_comp_80 = min(which(cumsum(varianza) >= 0.80))
  )
}), "01_varianza_explicada_pca")

exportar(purrr::map_dfr(modelos, function(m) {
  mat <- m$res$mat
  no_nulos_fila <- rowSums(mat > 0)
  tibble::tibble(
    flujo = m$flujo, modelo = m$modelo, n_filas = nrow(mat), n_municipios = ncol(mat), celdas = length(mat),
    pct_ceros = round(100 * mean(mat == 0), 1), mediana_municipios_por_fila = stats::median(no_nulos_fila),
    pct_filas_con_3_o_menos_municipios = round(100 * mean(no_nulos_fila <= 3), 1),
    mediana_filas_por_municipio = stats::median(colSums(mat > 0)), valor_medio_celdas_no_nulas = round(mean(mat[mat > 0]), 4)
  )
}), "02_esparsidad_matrices")
disp_terr <- unique(data.table::as.data.table(env_terr$base_total)[, .(fecha_eleccion, tipo_cargo, cod_mpio)])[, hay_datos := TRUE]
disp_sen <- unique(data.table::as.data.table(env_sen$base_senado)[, .(fecha_eleccion, cod_mpio)])[, hay_datos := TRUE]
tipos_cero <- purrr::map_dfr(modelos_sin_pres, function(m) {
  mat <- m$res$mat
  mp <- data.table::data.table(cod_mpio = as.integer(colnames(mat)))
  mp[, cod_dpto := cod_mpio %/% 1000L]
  datos <- data.table::as.data.table(m$datos)
  if (m$flujo == "Territorial") {
    el <- unique(datos[, .(primer_apellido, fecha_eleccion, tipo_cargo, cod_dpto = as.integer(cod_dpto), cod_mpio = as.integer(cod_mpio))])
    dep <- unique(el[tipo_cargo != "alcaldia", .(primer_apellido, fecha_eleccion, tipo_cargo, cod_dpto)])
    circ <- data.table::rbindlist(list(
      unique(el[tipo_cargo == "alcaldia", .(primer_apellido, fecha_eleccion, tipo_cargo, cod_mpio)]),
      mp[dep, on = "cod_dpto", allow.cartesian = TRUE, nomatch = NULL][, .(primer_apellido, fecha_eleccion, tipo_cargo, cod_mpio)]
    ))
    circ <- disp_terr[circ, on = c("fecha_eleccion", "tipo_cargo", "cod_mpio")]
  } else {
    el <- unique(datos[, .(primer_apellido, fecha_eleccion)])
    circ <- el[, .(cod_mpio = mp$cod_mpio), by = .(primer_apellido, fecha_eleccion)]
    circ <- disp_sen[circ, on = c("fecha_eleccion", "cod_mpio")]
  }
  circ <- circ[, .(con_datos = any(!is.na(hay_datos))), by = .(primer_apellido, cod_mpio)]
  ceros <- data.table::data.table(primer_apellido = rep(rownames(mat), times = ncol(mat)), cod_mpio = rep(as.integer(colnames(mat)), each = nrow(mat)), valor = as.vector(mat))[valor == 0]
  ceros <- circ[ceros, on = c("primer_apellido", "cod_mpio")]
  ceros[, tipo_cero := data.table::fifelse(is.na(con_datos), "estructural", data.table::fifelse(con_datos, "competitivo", "ausencia_informacion"))]
  ceros[, .(n = .N), by = tipo_cero][, `:=`(flujo = m$flujo, modelo = m$modelo, celdas_totales = length(mat), pct_del_total = round(100 * n / length(mat), 1))]
}) |>
  tidyr::pivot_wider(id_cols = c(flujo, modelo, celdas_totales), names_from = tipo_cero, values_from = c(n, pct_del_total), values_fill = 0)
exportar(tipos_cero, "03_tipos_de_cero")
rm(disp_terr, disp_sen)

unlink(carpeta_cache, recursive = TRUE)
message("Resultados en ", salida)
