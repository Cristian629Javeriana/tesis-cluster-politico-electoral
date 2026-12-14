rm(list=ls())
source("00_packages.R")
# Ubicación: 06_main/scr/02_pipeline_robustez.R
# Ejecutar desde la raíz. Corre toda la cadena original y, al final, los scripts
# de robustez 04-08 de 04_analysis.
#============================#
# setup
#============================#
salida <- "06_main/output/02_pipeline_robustez"
dir.create(salida,recursive=TRUE,showWarnings=FALSE)
dir.create("log",showWarnings=FALSE)
if(.Platform$OS.type=="windows") Sys.setenv(LC_ALL="Spanish_Colombia.utf8", LC_CTYPE="Spanish_Colombia.utf8")
fecha_corrida <- format(Sys.time(),"%Y-%m-%d %H:%M:%S %Z")
#============================#
# scripts
#============================#
scripts <- c(
  "01_import_data/scr/01_importar_data.R",
  "01_import_data/scr/02_importar_datos_vueltas_2018.R",
  "01_import_data/scr/03_importar_datos_vueltas_2022.R",
  "01_import_data/scr/04_dane_roceta_stone.R",
  "02_prepare_data/scr/01_alcaldia.R",
  "02_prepare_data/scr/02_gobierno.R",
  "02_prepare_data/scr/03_presidencia.R",
  "02_prepare_data/scr/04_senado.R",
  "02_prepare_data/scr/05_camara.R",
  "02_prepare_data/scr/06_limpieza_de_presidencia_2018_2022.R",
  "02_prepare_data/scr/07_construccion_2022_senado.R",
  "02_prepare_data/scr/08_construccion_2022_camara.R",
  "02_prepare_data/scr/09_analisis_territorial_2023_final_2.R",
  "02_prepare_data/scr/10_limpieza_consolidada.R",
  "03_model/scr/01_analisis_territorial_final_depurado.R",
  "03_model/scr/02_senado_final_depurado_validacion.R",
  "03_model/scr/03_presidencia_final_depurado_validacion.R",
  "03_model/scr/04_piloto_individuo.R",
  "03_model/scr/05_piloto_partido.R",
  "04_analysis/scr/01_cruce_multicargo_senado_territorial.R",
  "04_analysis/scr/02_consolidar_tablero.R",
  "04_analysis/scr/03_auditar_trazabilidad.R",
  "05_descriptive/scr/01_analisis_territorial_final_depurado.R",
  "05_descriptive/scr/02_senado_final_depurado_validacion.R",
  "05_descriptive/scr/03_presidencia_final_depurado_validacion.R",
  "05_descriptive/scr/04_cruce_multicargo_senado_territorial.R",
  "05_descriptive/scr/05_competencia_normalizada.R",
  "04_analysis/scr/04_estabilidad_bootstrap.R",
  "04_analysis/scr/05_clusters_por_k.R",
  "04_analysis/scr/06_linea_base.R",
  "04_analysis/scr/07_sensibilidad_hhi.R",
  "04_analysis/scr/08_correccion_comparaciones_multiples.R",
  "04_analysis/scr/09_diagnostico_matrices.R",
  "04_analysis/scr/10_construccion_y_homonimia.R",
  "04_analysis/scr/11_evaluacion_por_cluster.R",
  "04_analysis/scr/12_metodos_alternativos.R",
  "04_analysis/scr/13_validacion_externa.R",
  "04_analysis/scr/14_estabilidad_conjunta.R",
  "04_analysis/scr/15_filtro_hhi_regional.R",
  "06_main/scr/03_entorno_y_tiempos.R"
)
#============================#
# run
#============================#
estado <- data.table(orden=seq_along(scripts),script=scripts,corrida=fecha_corrida,estado="PENDIENTE",codigo=NA_integer_,segundos=NA_real_)
fwrite(estado,file.path(salida,"estado.csv"),bom=TRUE)
ejecutable <- file.path(R.home("bin"),if(.Platform$OS.type=="windows") "Rscript.exe" else "Rscript")
for(i in seq_along(scripts)) {
  inicio <- Sys.time()
  estado[i,estado:="EN CURSO"]
  fwrite(estado,file.path(salida,"estado.csv"),bom=TRUE)
  consola <- file.path(salida,paste0(gsub("/", "__", tools::file_path_sans_ext(scripts[i]), fixed=TRUE),".txt"))
  cat("Ejecutando",scripts[i],"\n")
  codigo_salida <- system2(ejecutable,args=c("--vanilla",shQuote(scripts[i])),stdout=consola,stderr=consola)
  estado[i,`:=`(estado=ifelse(codigo_salida==0,"COMPLETO","ERROR"),codigo=codigo_salida,segundos=as.numeric(difftime(Sys.time(),inicio,units="secs")))]
  fwrite(estado,file.path(salida,"estado.csv"),bom=TRUE)
  if(codigo_salida!=0) stop("Falló ",scripts[i],". Revisar ",consola,"; la corrida NO está completa.")
}
#============================#
# validate outputs
#============================#
bases_tablero <- file.path("04_analysis/output/02_consolidar_tablero", paste0(c("presidencia", "senado", "camara", "territoriales"), ".csv"))
if (!all(file.exists(bases_tablero))) stop("Faltan bases finales del tablero: ", paste(bases_tablero[!file.exists(bases_tablero)], collapse=", "))
if (!file.exists("log/00_trazabilidad_etapas.csv")) stop("No se generó la trazabilidad consolidada")
salidas_robustez <- c(
  "04_analysis/output/04_estabilidad_bootstrap/02_estabilidad_clusters_pequenos.csv",
  "04_analysis/output/05_clusters_por_k/03_persistencia_clusters_pequenos_ancha.csv",
  "04_analysis/output/06_linea_base/01_comparacion_linea_base_resumen.csv",
  "04_analysis/output/07_sensibilidad_hhi/01_resumen_sensibilidad_hhi.csv",
  "04_analysis/output/08_correccion_comparaciones_multiples/01_kruskal_wallis_p_ajustados.csv",
  "03_model/output/04_piloto_individuo/04_individuo_personas.csv",
  "03_model/output/05_piloto_partido/04_partido_clusters.csv",
  "05_descriptive/output/05_competencia_normalizada/02_competencia_por_periodo.csv",
  "04_analysis/output/09_diagnostico_matrices/03_tipos_de_cero.csv",
  "04_analysis/output/10_construccion_y_homonimia/02_homonimia_resumen.csv",
  "04_analysis/output/11_evaluacion_por_cluster/01_evaluacion_por_cluster.csv",
  "04_analysis/output/12_metodos_alternativos/01_metodos_alternativos_resumen.csv",
  "04_analysis/output/13_validacion_externa/03_correspondencia_documental.csv",
  "04_analysis/output/14_estabilidad_conjunta/02_estabilidad_conjunta_por_region.csv",
  "04_analysis/output/15_filtro_hhi_regional/01_filtro_hhi_regional_resumen.csv",
  "06_main/output/03_entorno_y_tiempos/05_tiempos_pipeline_por_etapa.csv"
)
faltan <- salidas_robustez[!file.exists(salidas_robustez)]
if (length(faltan) > 0) stop("No se generaron: ", paste(faltan, collapse=", "))
cat("Corrida completa terminada: cadena de la tesis, robustez y correcciones de los jurados.\n")
