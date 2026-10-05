rm(list=ls())
source("00_packages.R")
dir.create("04_analysis/output/02_consolidar_tablero", recursive=TRUE, showWarnings=FALSE)

#============================#
# import data
#============================#
territorial <- new.env()
senado <- new.env()
presidencia <- new.env()
load("03_model/output/01_analisis_territorial_final_depurado/objetos_descriptivos.RData", envir=territorial)
load("03_model/output/02_senado_final_depurado_validacion/objetos_descriptivos.RData", envir=senado)
load("03_model/output/03_presidencia_final_depurado_validacion/objetos_descriptivos.RData", envir=presidencia)
salida <- "04_analysis/output/02_consolidar_tablero"
llaves_cluster <- c("primer_apellido", "tipo_cargo", "fecha_eleccion", "cod_mpio")

extraer_asignaciones <- function(resultados, familia) {
  modelos_regionales <- setdiff(names(resultados), "Nacional")
  purrr::map_dfr(modelos_regionales, function(modelo) {
    resultado <- resultados[[modelo]]
    datos <- if (familia == "territorial") resultado$datos_region else resultado$datos_modelo
    if (!"tipo_cargo" %in% names(datos)) datos <- datos |>
      dplyr::mutate(tipo_cargo=familia)
    datos |>
      dplyr::distinct(dplyr::across(dplyr::all_of(llaves_cluster))) |>
      dplyr::inner_join(resultado$km_df |> dplyr::select(primer_apellido, cluster), by="primer_apellido") |>
      dplyr::mutate(Cluster=paste(toupper(familia), toupper(modelo), cluster, sep="_")) |>
      dplyr::select(dplyr::all_of(llaves_cluster), Cluster)
  })
}

preparar_tablero <- function(datos, asignaciones) {
  base <- datos |>
    dplyr::mutate(ano=as.integer(format(fecha_eleccion, "%Y"))) |>
    dplyr::group_by(tipo_cargo, fecha_eleccion, ano, cod_dpto, nom_dpto, cod_mpio, nom_mpio, primer_apellido) |>
    dplyr::summarise(Votos=sum(votos, na.rm=TRUE), .groups="drop") |>
    dplyr::group_by(tipo_cargo, fecha_eleccion, cod_mpio) |>
    dplyr::mutate(votos_total_mpio=sum(Votos, na.rm=TRUE), porcentaje=ifelse(votos_total_mpio>0, 100*Votos/votos_total_mpio, 0)) |>
    dplyr::ungroup()
  if (anyDuplicated(asignaciones[llaves_cluster])) stop("Las asignaciones de clúster no son únicas por observación")
  tablero <- base |>
    dplyr::left_join(asignaciones, by=llaves_cluster) |>
    dplyr::transmute(
      tipo_eleccion=tipo_cargo, departamento=nom_dpto, municipio=nom_mpio,
      divipola_municipio=sprintf("%05d", cod_mpio), divipola_departamento=sprintf("%02d", cod_dpto),
      apellido=primer_apellido, porcentaje_votacion=porcentaje, votos=Votos, ano, cluster=Cluster
    )
  names(tablero) <- c("Tipo de elección", "Departamento", "Municipio", "Divipola Municipio", "Divipola departamento", "Apellido", "Porcentaje de votación", "Votos", "Año", "Cluster")
  tablero
}

# Clúster dominante por municipio para los mapas del tablero (añadido para Power BI).
# Reproduce la regla de los mapas pro de 05_descriptive: en cada municipio gana el clúster
# con mayor proporción promedio de votación (prop_votacion) entre sus apellidos.
# El caller decide qué datos entran (región del modelo); aquí solo se agrega y se elige el máximo.
cluster_dominante_mpio <- function(datos, km_df, familia, modelo) {
  if (anyDuplicated(km_df$primer_apellido)) stop("km_df del modelo ", familia, " ", modelo, " repite apellidos")
  apellidos_cluster <- km_df |>
    dplyr::group_by(cluster, n_apellidos_cluster) |>
    dplyr::summarise(apellidos_cluster=paste(sort(primer_apellido), collapse=", "), .groups="drop")
  datos |>
    dplyr::inner_join(km_df |> dplyr::select(primer_apellido, cluster), by="primer_apellido") |>
    dplyr::filter(!is.na(cod_mpio)) |>
    dplyr::group_by(cod_mpio, cluster) |>
    dplyr::summarise(peso_promedio=mean(prop_votacion, na.rm=TRUE), .groups="drop") |>
    dplyr::group_by(cod_mpio) |>
    dplyr::slice_max(order_by=peso_promedio, n=1, with_ties=FALSE) |>
    dplyr::ungroup() |>
    dplyr::left_join(apellidos_cluster, by="cluster") |>
    dplyr::transmute(
      flujo=familia, modelo, divipola_municipio=sprintf("%05d", cod_mpio), cluster,
      cluster_id=paste(toupper(familia), toupper(modelo), cluster, sep="_"),
      peso_promedio, n_apellidos_cluster, apellidos_cluster
    )
}

#============================#
# process data
#============================#
asignaciones_territorial <- extraer_asignaciones(territorial$resultados_regionales, "territorial")
asignaciones_senado <- extraer_asignaciones(senado$resultados_senado, "senado")
asignaciones_presidencia <- extraer_asignaciones(presidencia$resultados_presidencia, "presidencia")

tablero_territorial <- preparar_tablero(territorial$base_total, asignaciones_territorial)
tablero_senado <- preparar_tablero(senado$base_senado, asignaciones_senado)
tablero_presidencia <- preparar_tablero(presidencia$base_presidencia, asignaciones_presidencia)
tableros <- list(
  presidencia=tablero_presidencia,
  senado=tablero_senado,
  camara=tablero_territorial[tablero_territorial[["Tipo de elección"]] == "camara", ],
  territoriales=tablero_territorial[tablero_territorial[["Tipo de elección"]] != "camara", ]
)

# Clúster dominante por municipio (todos los modelos, incluidos los nacionales del Senado y la Presidencia).
# Territorial: ganadores_matriz_regional filtrado por la región del modelo (config$filtro).
clusters_mpio_territorial <- purrr::map_dfr(names(territorial$resultados_regionales), function(modelo) {
  res <- territorial$resultados_regionales[[modelo]]
  datos <- territorial$ganadores_matriz_regional |>
    dplyr::filter(region == res$config$filtro)
  cluster_dominante_mpio(datos, res$km_df, "territorial", modelo)
})
# Senado: votos_municipio_senado filtrado por filtro_region; el modelo Nacional (filtro NA) usa todo el país.
clusters_mpio_senado <- purrr::map_dfr(names(senado$resultados_senado), function(modelo) {
  res <- senado$resultados_senado[[modelo]]
  filtro_region <- senado$config_modelos_senado[[modelo]]$filtro_region
  datos <- senado$votos_municipio_senado
  if (!is.na(filtro_region)) datos <- datos |>
    dplyr::filter(region == filtro_region)
  cluster_dominante_mpio(datos, res$km_df, "senado", modelo)
})
# Presidencia: datos_modelo ya viene filtrado por la región de cada modelo en 03_model.
clusters_mpio_presidencia <- purrr::map_dfr(names(presidencia$resultados_presidencia), function(modelo) {
  res <- presidencia$resultados_presidencia[[modelo]]
  cluster_dominante_mpio(res$datos_modelo, res$km_df, "presidencia", modelo)
})
cluster_dominante_municipio <- dplyr::bind_rows(clusters_mpio_territorial, clusters_mpio_senado, clusters_mpio_presidencia)

#============================#
# export data
#============================#
trazabilidad_tablero <- data.table::rbindlist(lapply(names(tableros), function(nombre) {
  x <- tableros[[nombre]]
  if (ncol(x) != 10) stop("El tablero ", nombre, " no tiene las diez columnas requeridas")
  if (anyDuplicated(x[c("Tipo de elección", "Divipola Municipio", "Apellido", "Año")])) stop("El tablero ", nombre, " tiene claves duplicadas")
  if (any(x[["Porcentaje de votación"]] < 0 | x[["Porcentaje de votación"]] > 100+1e-8, na.rm=TRUE)) stop("El tablero ", nombre, " tiene porcentajes fuera de rango")
  data.table::fwrite(x, file.path(salida, paste0(nombre, ".csv")), bom=TRUE, na="")
  saveRDS(x, file.path(salida, paste0(nombre, ".rds")))
  data.table::data.table(tipo_cargo=nombre, ano=NA_integer_, filas_entrada=nrow(x), registros_origen_entrada=nrow(x), votos_entrada=sum(x$Votos, na.rm=TRUE), filas_salida=nrow(x), registros_origen_salida=nrow(x), votos_salida=sum(x$Votos, na.rm=TRUE), paso="resultado_final_tablero", motivo="Exportación con las diez columnas requeridas; Cluster queda NA fuera de la muestra modelada", naturaleza="exportacion", diferencia_filas=0L, script="02_consolidar_tablero", etapa="04_analysis")
}), fill=TRUE)
data.table::fwrite(trazabilidad_tablero, file.path(salida, "trazabilidad.csv"), bom=TRUE)
cobertura <- data.table::rbindlist(lapply(names(tableros), function(nombre) data.table::data.table(base=nombre, filas=nrow(tableros[[nombre]]), con_cluster=sum(!is.na(tableros[[nombre]]$Cluster)), sin_cluster=sum(is.na(tableros[[nombre]]$Cluster)), votos=sum(tableros[[nombre]]$Votos, na.rm=TRUE))))
data.table::fwrite(cobertura, file.path(salida, "cobertura_tablero.csv"), bom=TRUE)

# Clúster dominante por municipio: una fila por flujo, modelo y municipio.
if (anyDuplicated(cluster_dominante_municipio[c("flujo", "modelo", "divipola_municipio")])) stop("cluster_dominante_municipio tiene municipios repetidos dentro de un modelo")
data.table::fwrite(cluster_dominante_municipio, file.path(salida, "cluster_dominante_municipio.csv"), bom=TRUE, na="")
saveRDS(cluster_dominante_municipio, file.path(salida, "cluster_dominante_municipio.rds"))
resumen_cluster_mpio <- cluster_dominante_municipio |>
  dplyr::count(flujo, modelo, name="municipios")
print(resumen_cluster_mpio)
