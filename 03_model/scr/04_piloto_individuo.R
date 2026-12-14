rm(list=ls())
source("00_packages.R")
#============================#
# 03_model/scr/04_piloto_individuo.R
#============================#

#============================#
# setup
#============================#
salida <- "03_model/output/04_piloto_individuo"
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
cargar_caribe_sf()

#============================#
# process data
#============================#
res_caribe <- env_terr$resultados_regionales[["caribe"]]
referencia_caribe <- tibble::tibble(id = res_caribe$km_df$primer_apellido, cluster = as.integer(res_caribe$km_obj$cluster))
senado_caribe <- env_sen$resultados_senado$Caribe
base_caribe <- en_cache("base_caribe", env_terr$base_total |>
  dplyr::filter(region == "caribe") |>
  dplyr::select(dplyr::all_of(columnas_base)) |>
  consolidar_personas())
ganadores_caribe <- en_cache("ganadores_caribe", ganadores_persona(base_caribe))

#============================#
# run
#============================#
nombres_caribe <- base_caribe |>
  dplyr::mutate(nombre_completo = stringr::str_squish(paste(nombres, primer_apellido, segundo_apellido))) |>
  dplyr::count(persona, nombre_completo) |>
  dplyr::group_by(persona) |>
  dplyr::slice_max(order_by = n, n = 1, with_ties = FALSE) |>
  dplyr::ungroup() |>
  dplyr::transmute(id = persona, etiqueta = nombre_completo)
personas_v <- ganadores_caribe |>
  dplyr::group_by(persona) |>
  dplyr::summarise(
    primer_apellido = dplyr::first(primer_apellido), n_victorias = dplyr::n(), n_tipos_cargo = dplyr::n_distinct(tipo_cargo),
    cargos = paste(sort(unique(tipo_cargo)), collapse = " + "), primera_victoria = min(fecha_eleccion), ultima_victoria = max(fecha_eleccion),
    .groups = "drop"
  ) |>
  dplyr::inner_join(
    ganadores_caribe |>
      dplyr::count(persona, cod_dpto, name = "victorias_dpto") |>
      dplyr::group_by(persona) |>
      dplyr::summarise(hhi = sum((victorias_dpto / sum(victorias_dpto))^2), .groups = "drop"),
    by = "persona"
  ) |>
  dplyr::filter(n_tipos_cargo >= 2, hhi >= hhi_minimo)
datos_v <- base_caribe |>
  dplyr::filter(votos > 0, persona %in% personas_v$persona) |>
  filtrar_territorio_ganado(ganadores_caribe, "persona") |>
  dplyr::group_by(id = persona, fecha_eleccion, tipo_cargo, cod_dpto, cod_mpio) |>
  dplyr::summarise(votos = sum(votos, na.rm = TRUE), votos_total_mpio = dplyr::first(votos_total_mpio), .groups = "drop") |>
  dplyr::mutate(prop_votacion = votos / votos_total_mpio)
message("   personas en la matriz: ", dplyr::n_distinct(datos_v$id))
modelo_v <- modelar_matriz(construir_matriz(datos_v, "id"), 2:8, k_piloto_individuo, avisar = TRUE)
message("   k = ", modelo_v$k, " | ", tamanos(modelo_v$asignacion$cluster))
piloto_v <- resumir_piloto(modelo_v, datos_v, nombres_caribe, estabilidad_bootstrap(modelo_v))
miembros_v <- piloto_v$miembros |>
  dplyr::left_join(personas_v |> dplyr::rename(id = persona), by = "id")
anclaje_v <- anclaje_departamental(modelo_v$asignacion$id, modelo_v$asignacion$cluster, datos_v)
correspondencia_v <- miembros_v |>
  dplyr::inner_join(referencia_caribe |> dplyr::rename(primer_apellido = id, cluster_apellido_tesis = cluster), by = "primer_apellido") |>
  dplyr::filter(cluster_apellido_tesis != cluster_mayor(referencia_caribe$cluster)) |>
  dplyr::select(cluster_apellido_tesis, primer_apellido, etiqueta, cargos, n_victorias, cluster_persona = cluster, persona_en_nucleo = es_nucleo) |>
  dplyr::arrange(cluster_apellido_tesis, primer_apellido)
mapa_cluster_dominante(datos_v, modelo_v$asignacion, "Piloto por individuo, región Caribe", "mapa_piloto_individuo_caribe.png")
exportar(tibble::tibble(
  personas_universo = nrow(personas_v), personas_matriz = nrow(modelo_v$mat),
  apellidos_distintos = dplyr::n_distinct(sub("\\|.*$", "", rownames(modelo_v$mat))), n_comp_usados = modelo_v$n_comp,
  varianza_explicada = round(modelo_v$varianza_usados, 3), k = modelo_v$k, tamanos = tamanos(modelo_v$asignacion$cluster), silueta = round(modelo_v$silueta, 3),
  pureza_dpto_no_mayoritarios = anclaje_v$global$pureza_observada, p_permutacion_pureza = anclaje_v$global$p_permutacion
), "01_individuo_resumen")
exportar(modelo_v$tabla_k, "02_individuo_tabla_k")
exportar(piloto_v$clusters, "03_individuo_clusters")
exportar(miembros_v, "04_individuo_personas")
exportar(correspondencia_v, "05_individuo_vs_grupos_tesis")
exportar(correspondencia_v |>
  dplyr::filter(!persona_en_nucleo) |>
  dplyr::group_by(cluster_apellido_tesis, cluster_persona) |>
  dplyr::summarise(apellidos_juntos = dplyr::n_distinct(primer_apellido), apellidos = paste(sort(unique(primer_apellido)), collapse = ", "), .groups = "drop"), "06_individuo_apellidos_que_siguen_juntos")
rm(modelo_v, datos_v, piloto_v, miembros_v)
invisible(gc())

base_senado_personas <- obtener_base_senado()
hhi_senadores <- base_senado_personas |>
  dplyr::group_by(persona, cod_dpto) |>
  dplyr::summarise(peso_dpto = sum(prop_votacion, na.rm = TRUE), .groups = "drop") |>
  dplyr::group_by(persona) |>
  dplyr::summarise(hhi = sum((peso_dpto / sum(peso_dpto))^2), .groups = "drop")
datos_senadores <- base_senado_personas |>
  dplyr::filter(persona %in% hhi_senadores$persona[hhi_senadores$hhi >= hhi_minimo], region == "caribe", votos > 0) |>
  dplyr::group_by(id = persona, fecha_eleccion, cod_dpto, cod_mpio) |>
  dplyr::summarise(votos = sum(votos, na.rm = TRUE), votos_total_mpio = dplyr::first(votos_total_mpio), .groups = "drop") |>
  dplyr::mutate(prop_votacion = votos / votos_total_mpio)
modelo_senadores <- modelar_matriz(construir_matriz(datos_senadores, "id"), 2:10, k_piloto_senado)
nombres_senadores <- base_senado_personas |>
  dplyr::filter(persona %in% rownames(modelo_senadores$mat)) |>
  dplyr::mutate(nombre_completo = stringr::str_squish(paste(nombres, primer_apellido, segundo_apellido))) |>
  dplyr::count(persona, nombre_completo) |>
  dplyr::group_by(persona) |>
  dplyr::slice_max(order_by = n, n = 1, with_ties = FALSE) |>
  dplyr::ungroup() |>
  dplyr::transmute(id = persona, etiqueta = nombre_completo)
piloto_senadores <- resumir_piloto(modelo_senadores, datos_senadores, nombres_senadores, estabilidad_bootstrap(modelo_senadores))
anclaje_senadores <- anclaje_departamental(modelo_senadores$asignacion$id, modelo_senadores$asignacion$cluster, datos_senadores)
exportar(modelo_senadores$tabla_k, "07_senado_tabla_k")
exportar(piloto_senadores$clusters |> dplyr::mutate(pureza_global_no_mayoritarios = anclaje_senadores$global$pureza_observada, p_permutacion_pureza = anclaje_senadores$global$p_permutacion), "08_senado_clusters")
exportar(piloto_senadores$miembros |>
  dplyr::mutate(primer_apellido = sub("\\|.*$", "", id)) |>
  dplyr::left_join(tibble::tibble(primer_apellido = senado_caribe$km_df$primer_apellido, cluster_apellido_tesis = as.integer(senado_caribe$km_obj$cluster)), by = "primer_apellido"), "09_senado_senadores_vs_apellidos")
mapa_cluster_dominante(datos_senadores, modelo_senadores$asignacion, "Piloto por individuo: Senado, región Caribe", "mapa_piloto_individuo_senado_caribe.png")

unlink(carpeta_cache, recursive = TRUE)
message("Resultados en ", salida)
