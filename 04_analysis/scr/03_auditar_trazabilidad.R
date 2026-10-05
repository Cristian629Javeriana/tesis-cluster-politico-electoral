rm(list=ls())
source("00_packages.R")
dir.create("04_analysis/output/03_auditar_trazabilidad", recursive=TRUE, showWarnings=FALSE)

#============================#
# import data
#============================#
salida <- "04_analysis/output/03_auditar_trazabilidad"
rutas <- list.files(c("01_import_data/output", "02_prepare_data/output", "03_model/output", "04_analysis/output"), pattern="^trazabilidad[.]csv$", recursive=TRUE, full.names=TRUE)
rutas <- rutas[!grepl("03_auditar_trazabilidad", rutas, fixed=TRUE)]
if (length(rutas) == 0) stop("No existen archivos de trazabilidad para consolidar")

trazabilidad <- data.table::rbindlist(lapply(rutas, function(ruta) {
  x <- data.table::fread(ruta)
  if (!"script" %in% names(x)) x[, script := basename(dirname(ruta))]
  if (!"etapa" %in% names(x)) x[, etapa := strsplit(gsub("\\\\", "/", ruta), "/", fixed=TRUE)[[1]][1]]
  x[, archivo_traza := gsub("\\\\", "/", ruta)]
  x
}), fill=TRUE)

#============================#
# process data
#============================#
senado_antes_2002 <- trazabilidad[tipo_cargo == "senado" & ano < 2002]
diagnostico_listas <- data.table::fread("02_prepare_data/output/10_limpieza_consolidada/senado_diagnostico_listas.csv")
diagnostico_antes_2002 <- diagnostico_listas[ano < 2002]
detalle <- senado_antes_2002[order(ano, etapa, paso)]
lectura <- vapply(seq_len(nrow(detalle)), function(i) paste0(
  detalle$ano[i], " / ", detalle$paso[i], ": entran ", detalle$filas_entrada[i], " filas y salen ", detalle$filas_salida[i],
  "; diferencia ", detalle$diferencia_filas[i], ". Motivo: ", detalle$motivo[i], "."
), character(1))
texto <- c(
  "AUDITORÍA DE SENADO ANTES DE 2002", "",
  "La tabla senado_antes_2002_etapas.csv muestra el recorrido del flujo activo por año y paso. Una agregación puede reducir filas sin perder votos; un filtro registra la razón de cada exclusión.", "",
  "La fuente contiene filas de lista o partido sin apellido individual y candidatos elegidos con votos individuales iguales a cero. El flujo no reparte esos votos de lista entre personas sin una regla documentada.", "",
  "No existe un corte programado desde 2002. Las pérdidas se revisan primero en homologación y limpieza, después en curules == 1, votos positivos, HHI y entrada a clusterización.", "",
  "RECORRIDO POR AÑO Y PASO", lectura, "",
  "ESTRUCTURA RECIBIDA POR AÑO", capture.output(print(diagnostico_antes_2002)), "",
  "Las cifras proceden de la corrida activa. Los registros excluidos durante la limpieza están guardados como excluidos_*.rds en 02_prepare_data/output/10_limpieza_consolidada/."
)

#============================#
# export data
#============================#
data.table::fwrite(trazabilidad, file.path(salida, "todos_los_pasos.csv"), bom=TRUE)
data.table::fwrite(trazabilidad, "log/00_trazabilidad_etapas.csv", bom=TRUE)
data.table::fwrite(senado_antes_2002, file.path(salida, "senado_antes_2002_etapas.csv"), bom=TRUE)
data.table::fwrite(diagnostico_antes_2002, file.path(salida, "senado_antes_2002_listas.csv"), bom=TRUE)
writeLines(enc2utf8(texto), file.path(salida, "senado_antes_2002.txt"), useBytes=TRUE)
