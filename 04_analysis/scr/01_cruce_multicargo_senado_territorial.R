rm(list=ls())
source("00_packages.R")
# Las gráficas descriptivas de este original están en 05_descriptive/scr/04_cruce_multicargo_senado_territorial.R.

# ============================================================
# CRUCE MULTI-CARGO: SENADO x CARGOS TERRITORIALES
# Colombia | Aporte central de la tesis (Fase 5B, Cap. 6)
# ============================================================
# Autor del proyecto: Cristian Camilo Ortega Carmona
# Propósito del script:
#   1. Cargar los resultados ya calculados de Senado y Territorial,
#      cada uno en su propio ambiente aislado.
#   2. Cruzar los apellidos que quedaron en un clúster de Senado con los que
#      quedaron en un clúster territorial (alcaldía+gobernación+asamblea+cámara),
#      región por región.
#   3. Construir las tablas que pide el Cap. 6: apellidos multi-cargo por región,
#      resumen regional y evolución temporal.
#   4. Construir el heatmap de presencia multi-cargo (Cap. 7, §7.4).
#
# IMPORTANTE — por qué se usan ambientes separados:
#   Los archivos objetos_descriptivos.RData contienen objetos con nombres comunes,
#   como guardar_graficas. Cada archivo se carga en su propio ambiente para evitar
#   que un modelo sobrescriba objetos del otro. El PCA y k-means no se ejecutan aquí.
#
# NOTA — exportación (inserción añadida sobre la versión original):
#   Este script ahora también guarda sus tablas y su heatmap en disco, en
#   04_analysis/output/01_cruce_multicargo_senado_territorial/tablas y 04_analysis/output/01_cruce_multicargo_senado_territorial/graficas
#   (además de imprimirlos en consola, como antes). Ver el bloque
#   "EXPORTACIÓN DE RESULTADOS" más abajo si quieres desactivarlo
#   (guardar_graficas <- FALSE).
#
# REQUISITO: ejecutar primero los modelos 01 Territorial y 02 Senado de 03_model.
# ============================================================

options(stringsAsFactors = FALSE, scipen = 999)

ruta_senado <- "03_model/output/02_senado_final_depurado_validacion/objetos_descriptivos.RData"
ruta_territorial <- "03_model/output/01_analisis_territorial_final_depurado/objetos_descriptivos.RData"

# ------------------------------------------------------------
# >>> EXPORTACIÓN DE RESULTADOS (inserción añadida, no cambia cálculos)
#     Guarda en disco, organizadas en 04_analysis/output/01_cruce_multicargo_senado_territorial/graficas y
#     04_analysis/output/01_cruce_multicargo_senado_territorial/tablas, la gráfica y las tablas propias de
#     este script de cruce (Cap. 6 y Cap. 7 §7.4 de la tesis).
#     Los modelos fuente ya deben existir en 03_model/output; esta etapa no los
#     vuelve a ejecutar.
# ------------------------------------------------------------
guardar_graficas <- TRUE
carpeta_resultados <- "04_analysis/output/01_cruce_multicargo_senado_territorial/graficas"
carpeta_tablas     <- "04_analysis/output/01_cruce_multicargo_senado_territorial/tablas"
if (guardar_graficas) {
  if (!dir.exists(carpeta_resultados)) dir.create(carpeta_resultados, recursive = TRUE)
  if (!dir.exists(carpeta_tablas))     dir.create(carpeta_tablas,     recursive = TRUE)
  sink(file.path(carpeta_tablas, "00_log_consola_completo.txt"), split = TRUE)
  cat("=== LOG COMPLETO DE CONSOLA - Cruce Senado x Territorial ===\n")
  cat("Generado:", format(Sys.time()), "\n\n")
}

# Bloque trasladado a 05_descriptive/scr/04_cruce_multicargo_senado_territorial.R (ver log/00_bloques_descriptivos.csv).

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

# ------------------------------------------------------------
# >>> CRISP-DM | FASE 5B — RESULTS & INSIGHTS (cargar los dos modelos fuente)
#     Cada archivo se carga en su propio ambiente y conserva todos sus objetos.
# ------------------------------------------------------------

if (!file.exists(ruta_senado)) stop("Falta el modelo de Senado: ", ruta_senado)
if (!file.exists(ruta_territorial)) stop("Falta el modelo Territorial: ", ruta_territorial)

cat("Cargando resultados del modelo de Senado...\n")
env_senado <- new.env()
load(ruta_senado, envir = env_senado)

cat("Cargando resultados del modelo Territorial...\n")
env_territorial <- new.env()
load(ruta_territorial, envir = env_territorial)

objetos_senado <- c("apellidos_clusters_senado", "base_senado")
objetos_territoriales <- c("apellidos_clusters_regionales", "ganadores_final")
if (!all(vapply(objetos_senado, exists, logical(1), envir = env_senado, inherits = FALSE))) stop("El archivo de Senado no contiene todos los objetos requeridos")
if (!all(vapply(objetos_territoriales, exists, logical(1), envir = env_territorial, inherits = FALSE))) stop("El archivo Territorial no contiene todos los objetos requeridos")

cat("Ambos modelos están cargados. Empieza el cruce.\n\n")

# ------------------------------------------------------------
# 1. TABLA DE EQUIVALENCIA DE NOMBRES DE REGIÓN
# ------------------------------------------------------------
# Los dos scripts nombran las regiones distinto (p. ej. Senado usa
# "Antioquia_Eje" y Territorial usa "antioquia"). Esta tabla los conecta.
# El modelo "Nacional" de Senado no tiene región territorial equivalente,
# así que se excluye del cruce regional (es un universo distinto de análisis).
# ------------------------------------------------------------

equivalencia_regiones <- tibble::tribble(
  ~modelo_senado,    ~region_territorial,
  "Caribe",          "caribe",
  "Antioquia_Eje",   "antioquia",
  "Andina_Centro",   "andina",
  "Pacifico",        "pacifico",
  "Llanos",          "llanos",
  "Amazonia",        "amazonia"
)

# ------------------------------------------------------------
# 2. APELLIDOS DE SENADO POR REGIÓN
# ------------------------------------------------------------

senado_regional <- env_senado$apellidos_clusters_senado |>
  dplyr::inner_join(equivalencia_regiones, by = c("modelo" = "modelo_senado")) |>
  dplyr::transmute(
    region = region_territorial,
    apellido = primer_apellido,
    cluster_senado = cluster,
    tipo_cluster_senado = tipo_cluster
  )

cat("Apellidos de Senado disponibles para el cruce (excluye modelo Nacional):",
    dplyr::n_distinct(senado_regional$apellido), "\n")

# ------------------------------------------------------------
# 3. APELLIDOS DE CARGOS TERRITORIALES POR REGIÓN
# ------------------------------------------------------------
# apellidos_clusters_regionales ya excluye Senado por construcción: el filtro
# multicargo del script territorial solo usa alcaldía, gobernación, asamblea
# y cámara (ver Sección 4 de ese script).
# ------------------------------------------------------------

territorial_regional <- env_territorial$apellidos_clusters_regionales |>
  dplyr::transmute(
    region,
    apellido = primer_apellido,
    cluster_territorial = cluster,
    tipo_cluster_territorial = tipo_cluster
  )

cat("Apellidos territoriales disponibles para el cruce:",
    dplyr::n_distinct(territorial_regional$apellido), "\n\n")

# ------------------------------------------------------------
# 4. CRUCE: APELLIDOS EN UN CLÚSTER DE SENADO Y EN UN CLÚSTER
#    TERRITORIAL, EN LA MISMA REGIÓN (Tesis Cap. 6, §6.1)
# ------------------------------------------------------------

apellidos_multicargo_senado_territorial <- senado_regional |>
  dplyr::inner_join(territorial_regional, by = c("region", "apellido")) |>
  dplyr::distinct()

llaves_multicargo <- apellidos_multicargo_senado_territorial |>
  dplyr::distinct(region, apellido)
senado_cruce_salida <- senado_regional |>
  dplyr::semi_join(llaves_multicargo, by=c("region", "apellido"))
territorial_cruce_salida <- territorial_regional |>
  dplyr::semi_join(llaves_multicargo, by=c("region", "apellido"))
trazabilidad_multicargo <- data.table::data.table(
  tipo_cargo=c("senado", "territorial"), ano=NA_integer_,
  filas_entrada=c(nrow(senado_regional), nrow(territorial_regional)), registros_origen_entrada=c(nrow(senado_regional), nrow(territorial_regional)), votos_entrada=NA_real_,
  filas_salida=c(nrow(senado_cruce_salida), nrow(territorial_cruce_salida)), registros_origen_salida=c(nrow(senado_cruce_salida), nrow(territorial_cruce_salida)), votos_salida=NA_real_,
  paso="filtro_multicargo_senado_territorial", motivo="Conserva apellidos presentes en Senado y cargos territoriales dentro de la misma región", naturaleza="filtro"
)
trazabilidad_multicargo[, `:=`(diferencia_filas=filas_entrada-filas_salida, script="01_cruce_multicargo_senado_territorial", etapa="04_analysis")]
data.table::fwrite(trazabilidad_multicargo, "04_analysis/output/01_cruce_multicargo_senado_territorial/trazabilidad.csv", bom=TRUE)

cat("=== CRUCE SENADO x TERRITORIAL (Cap. 6, aporte central) ===\n")
cat("Apellidos con presencia simultánea en Senado y cargos territoriales:",
    dplyr::n_distinct(apellidos_multicargo_senado_territorial$apellido), "\n\n")
print(apellidos_multicargo_senado_territorial, n = Inf)

# ------------------------------------------------------------
# 5. RESUMEN POR REGIÓN (Tesis Cap. 6, §6.2)
# ------------------------------------------------------------

resumen_multicargo_region <- apellidos_multicargo_senado_territorial |>
  dplyr::group_by(region) |>
  dplyr::summarise(
    n_apellidos_multicargo = dplyr::n_distinct(apellido),
    apellidos = paste(sort(unique(apellido)), collapse = ", "),
    .groups = "drop"
  ) |>
  dplyr::arrange(dplyr::desc(n_apellidos_multicargo))

cat("\n=== RESUMEN POR REGIÓN ===\n")
print(resumen_multicargo_region, n = Inf)

# Nota para el Cap. 6, §6.3 (caracterización de las élites de mayor
# concentración): a partir de aquí el trabajo es de lectura/interpretación
# sobre `apellidos_multicargo_senado_territorial`, no de código adicional.
# El script te deja el listado; la caracterización política/histórica de cada
# familia es un paso analítico-narrativo, no estadístico.

# ------------------------------------------------------------
# 6. EVOLUCIÓN TEMPORAL (Tesis Cap. 6, §6.4)
# ------------------------------------------------------------
# Junta, por apellido multi-cargo, cada fecha electoral en la que aparece,
# tanto en Senado como en cargos territoriales, para poder leer la secuencia
# Frente Nacional -> post-1991 -> período reciente.
# ------------------------------------------------------------

evolucion_multicargo <- env_senado$base_senado |>
  dplyr::filter(primer_apellido %in% apellidos_multicargo_senado_territorial$apellido) |>
  dplyr::transmute(primer_apellido, fecha_eleccion, tipo_cargo = "senado") |>
  dplyr::bind_rows(
    env_territorial$ganadores_final |>
      dplyr::filter(primer_apellido %in% apellidos_multicargo_senado_territorial$apellido) |>
      dplyr::transmute(primer_apellido, fecha_eleccion, tipo_cargo)
  ) |>
  dplyr::distinct() |>
  dplyr::arrange(primer_apellido, fecha_eleccion)

cat("\n=== EVOLUCIÓN TEMPORAL POR APELLIDO MULTI-CARGO ===\n")
print(evolucion_multicargo, n = Inf)

# Bloque trasladado a 05_descriptive/scr/04_cruce_multicargo_senado_territorial.R (ver log/00_bloques_descriptivos.csv).
# ------------------------------------------------------------
# >>> EXPORTACIÓN FINAL DE TABLAS (inserción añadida, no cambia resultados)
#     Guarda en 04_analysis/output/01_cruce_multicargo_senado_territorial/tablas/ el cruce central del Cap. 6
#     y sus tablas derivadas.
# ------------------------------------------------------------
if (guardar_graficas) cat("\nGuardando tablas del cruce en:", normalizePath(carpeta_tablas, mustWork = FALSE), "\n")
if (exists("senado_regional")) guardar_tabla(senado_regional, "00_senado_regional_para_cruce")
if (exists("territorial_regional")) guardar_tabla(territorial_regional, "01_territorial_regional_para_cruce")
if (exists("apellidos_multicargo_senado_territorial")) guardar_tabla(apellidos_multicargo_senado_territorial, "02_apellidos_multicargo_senado_territorial")
if (exists("resumen_multicargo_region")) guardar_tabla(resumen_multicargo_region, "03_resumen_multicargo_por_region")
if (exists("evolucion_multicargo")) guardar_tabla(evolucion_multicargo, "04_evolucion_temporal_multicargo")
# Bloque trasladado a 05_descriptive/scr/04_cruce_multicargo_senado_territorial.R (ver log/00_bloques_descriptivos.csv).
if (guardar_graficas) cat("Listo. Revisa las carpetas 04_analysis/output/01_cruce_multicargo_senado_territorial/graficas y /tablas.\n")
# Objetos calculados por este análisis para sus bloques descriptivos originales.
# La etapa 05 los carga sin volver a estimar PCA ni k-means.
dir.create("04_analysis/output/01_cruce_multicargo_senado_territorial", recursive = TRUE, showWarnings = FALSE)
save(
  guardar_graficas, apellidos_multicargo_senado_territorial,
  file = "04_analysis/output/01_cruce_multicargo_senado_territorial/objetos_descriptivos.RData"
)

if (guardar_graficas) sink()

# ============================================================
# NOTAS DE USO RÁPIDO
# ============================================================
# Objetos principales disponibles después de correr este script:
#   - env_senado / env_territorial: ambientes con los objetos guardados por cada modelo
#     (puedes explorar cualquier objeto de los scripts originales, ej.
#     env_senado$tabla_validacion_senado, env_territorial$mapas_regionales).
#   - senado_regional / territorial_regional: apellidos por clúster y región,
#     ya con nombres de región homologados.
#   - apellidos_multicargo_senado_territorial: el cruce central del Cap. 6.
#   - resumen_multicargo_region: conteo y listado de apellidos por región.
#   - evolucion_multicargo: fechas electorales por apellido y tipo de cargo.
#   - p_heatmap_multicargo: heatmap de presencia multi-cargo (Cap. 7, §7.4).
#
# Exportación (añadida): con guardar_graficas <- TRUE, este script guarda sus
# tablas en 04_analysis/output/01_cruce_multicargo_senado_territorial/tablas y su heatmap en
# 04_analysis/output/01_cruce_multicargo_senado_territorial/graficas. Los scripts de Senado y Territorial que
# se fuentean arriba exportan por su cuenta a 03_model/output/02_senado_final_depurado_validacion/ y 03_model/output/01_analisis_territorial_final_depurado/.
#
# Lo que este script NO hace (a propósito):
#   - No modifica los dos scripts fuente.
#   - No redacta la interpretación política del Cap. 6, §6.3 y §6.5: eso
#     sigue siendo trabajo de lectura y análisis sobre las tablas de arriba.
# ============================================================
