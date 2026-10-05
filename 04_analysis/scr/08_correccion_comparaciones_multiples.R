rm(list = ls())
source("00_packages.R")
# ============================================================
# 08 — CORRECCIÓN POR COMPARACIONES MÚLTIPLES (Kruskal-Wallis)
# Ubicación: 04_analysis/scr/08_correccion_comparaciones_multiples.R
# Benjamini-Hochberg (tasa de falsos descubrimientos),
# sobre la familia completa y dentro de cada flujo.
# Uso en la tesis: Tabla 5.3 (columnas de p ajustado) y §5.2.
# ============================================================
options(stringsAsFactors = FALSE, scipen = 999)
salida <- "04_analysis/output/08_correccion_comparaciones_multiples"
dir.create(salida, recursive = TRUE, showWarnings = FALSE)

terr <- data.table::fread("03_model/output/01_analisis_territorial_final_depurado/tablas/16_tabla_validacion_territorial.csv")
sen  <- data.table::fread("03_model/output/02_senado_final_depurado_validacion/tablas/11_tabla_validacion_senado.csv")
pres <- data.table::fread("03_model/output/03_presidencia_final_depurado_validacion/tablas/04_tabla_validacion_presidencia.csv")

pruebas <- data.table::rbindlist(list(
  terr[, .(flujo = "Territorial", modelo = region, prueba = "KW HHI",        p = kw_hhi_p)],
  terr[, .(flujo = "Territorial", modelo = region, prueba = "KW proporción", p = kw_prop_p)],
  sen[,  .(flujo = "Senado",      modelo = modelo, prueba = "KW HHI",        p = kw_hhi_p)],
  sen[,  .(flujo = "Senado",      modelo = modelo, prueba = "KW proporción", p = kw_prop_p)],
  pres[, .(flujo = "Presidencia", modelo = modelo, prueba = "KW proporción", p = kw_prop_p)]
))
pruebas <- pruebas[!is.na(p)]

pruebas[, p_bh_global   := p.adjust(p, method = "BH")]
pruebas[, p_bh_flujo    := p.adjust(p, method = "BH"),   by = flujo]
cols <- c("p", "p_bh_global", "p_bh_flujo")
pruebas[, (cols) := lapply(.SD, function(x) signif(x, 4)), .SDcols = cols]
pruebas[, significativo_05_sin_ajuste := p < 0.05]
pruebas[, significativo_05_bh_global  := p_bh_global < 0.05]

data.table::fwrite(pruebas, file.path(salida, "01_kruskal_wallis_p_ajustados.csv"), bom = TRUE)
cat("Número de contrastes en la familia:", nrow(pruebas), "\n\n")
print(pruebas)
