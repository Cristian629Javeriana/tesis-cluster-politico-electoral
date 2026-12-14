rm(list=ls())
source("00_packages.R")
# Ejecutar desde la raíz. Se coordinan los archivos originales, sin reescribir su análisis.
# Los tres modelos se ejecutan una sola vez; 04_analysis y 05_descriptive cargan sus objetos.
#============================#
# setup
#============================#
salida <- "06_main/output/01_pipeline"
dir.create(salida,recursive=TRUE,showWarnings=FALSE)
dir.create("log",showWarnings=FALSE)
if(.Platform$OS.type=="windows") Sys.setenv(LC_ALL="Spanish_Colombia.utf8", LC_CTYPE="Spanish_Colombia.utf8")
fecha_corrida <- format(Sys.time(),"%Y-%m-%d %H:%M:%S %Z")
#============================#
# run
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
  "05_descriptive/scr/05_competencia_normalizada.R"
)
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
cat("Corrida de scripts originales terminada. Revisar sus tablas, graficas y mensajes de consola.\n")
