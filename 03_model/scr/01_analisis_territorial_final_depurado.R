rm(list=ls())
source("00_packages.R")
# Las gráficas descriptivas de este original están en 05_descriptive/scr/01_analisis_territorial_final_depurado.R.

# ============================================================
# ANÁLISIS DE CLÚSTERES POLÍTICO-ELECTORALES TERRITORIALES
# Colombia 1958-2023 | Alcaldía + Gobernación + Asamblea + Cámara
# Versión final depurada: carga -> preparación -> modelos -> validación
# ============================================================
# Autor del proyecto: Cristian Camilo Ortega Carmona
# Propósito del script:
#   1. Cargar y homologar bases electorales territoriales.
#   2. Identificar apellidos con victorias en más de un tipo de cargo.
#   3. Filtrar apellidos territorialmente concentrados mediante HHI.
#   4. Construir matrices apellido x municipio por región.
#   5. Aplicar PCA para reducir dimensionalidad.
#   6. Estimar clústeres regionales con k-means.
#   7. Validar los clústeres con indicadores estadísticos.
#   8. Guardar tablas y objetos para la etapa descriptiva.
#
# Nota metodológica:
#   Este análisis trabaja con el primer apellido como unidad de agregación.
#   Por tanto, no identifica individuos específicos sino patrones político-
#   territoriales asociados a apellidos ganadores. Esa decisión permite estudiar
#   continuidad, concentración y transferencia de poder entre cargos territoriales,
#   pero exige cautela en la interpretación: un apellido no siempre equivale a una
#   misma familia política.
# ============================================================

# ------------------------------------------------------------
# >>> CRISP-DM | INFRAESTRUCTURA TÉCNICA (no corresponde a una fase CRISP-DM específica)
# ------------------------------------------------------------
# ============================================================
# 0. CONFIGURACIÓN GENERAL Y PAQUETES
# ============================================================
# Esta sección debe ir siempre al inicio. Limpia la sesión, fija semilla para
# reproducibilidad y carga todas las librerías usadas en el flujo completo.
# Se evita repetir llamadas a library() en secciones posteriores.
# ============================================================

options(stringsAsFactors = FALSE, scipen = 999)
set.seed(123)

# Parámetros generales del análisis.
# hhi_minimo controla qué tan concentrado territorialmente debe estar un apellido
# para entrar al análisis final. Un HHI de 0.25 equivale a concentración moderada.
hhi_minimo <- 0.25
umbral_varianza_pca <- 0.80
semilla_modelos <- 123
n_boot_k <- 100
umbral_jaccard_k <- 0.60

# Las tablas y los objetos del modelo se guardan; las gráficas se generan en 05_descriptive.
guardar_resultados <- TRUE
carpeta_tablas     <- "03_model/output/01_analisis_territorial_final_depurado/tablas"
if (guardar_resultados) {
  if (!dir.exists(carpeta_tablas))     dir.create(carpeta_tablas,     recursive = TRUE)
  sink(file.path(carpeta_tablas, "00_log_consola_completo.txt"), split = TRUE)
  cat("=== LOG COMPLETO DE CONSOLA - Territorial ===\n")
  cat("Generado:", format(Sys.time()), "\n\n")
}

# Las funciones y el estilo gráfico de este original están en 05_descriptive.
guardar_tabla <- function(objeto_tabla, nombre_archivo) {
  if (!guardar_resultados) return(invisible(objeto_tabla))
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
# >>> CRISP-DM | INFRAESTRUCTURA — funciones de apoyo (limpieza y homologación)
#     Nota: se usan en la FASE 3 — DATA PREPARATION, ejecutada más adelante en este script
# ------------------------------------------------------------
# ============================================================
# 1. FUNCIONES DE APOYO PARA LIMPIEZA Y HOMOLOGACIÓN
# ============================================================
# Estas funciones se definen antes de cargar las bases porque ayudan a evitar
# errores repetidos: codificaciones raras, fechas en formatos distintos, columnas
# faltantes o tipos incompatibles al hacer bind_rows().
# ============================================================

limpiar_texto <- function(x) {
  x <- as.character(x)
  x <- stringi::stri_trans_general(x, "Latin-ASCII")
  x <- stringr::str_to_upper(x)
  x <- stringr::str_squish(x)
  x
}

parsear_fecha_segura <- function(x) {
  # Intenta convertir fechas que ya vienen como Date o como texto.
  # Si alguna base trae valores problemáticos, devuelve NA en vez de romper el flujo.
  suppressWarnings(as.Date(x))
}

parsear_fecha_asamblea <- function(fecha_eleccion, ano) {
  # La base histórica de asamblea trae fechas tipo "mar-14" y el año aparte.
  # Esta función reconstruye una fecha estándar YYYY-MM-DD.
  meses <- c(
    "ene" = "01", "feb" = "02", "mar" = "03", "abr" = "04",
    "may" = "05", "jun" = "06", "jul" = "07", "ago" = "08",
    "sep" = "09", "oct" = "10", "nov" = "11", "dic" = "12"
  )
  mes_txt <- sub("-.*", "", fecha_eleccion)
  dia_txt <- sub(".*-", "", fecha_eleccion)
  fecha_txt <- paste0(ano, "-", meses[mes_txt], "-", sprintf("%02d", as.integer(dia_txt)))
  suppressWarnings(as.Date(fecha_txt))
}

cols_comunes <- c(
  "id_electoral", "tipo_eleccion", "fecha_eleccion",
  "cod_dpto", "nom_dpto", "cod_mpio", "nom_mpio",
  "codigo_partido", "primer_apellido", "segundo_apellido", "nombres",
  "votos", "curules", "tipo_cargo"
)

verificar_columnas <- function(df, cols, nombre_base) {
  faltantes <- setdiff(cols, names(df))
  if (length(faltantes) > 0) {
    stop(
      paste0(
        "La base '", nombre_base, "' no tiene estas columnas requeridas: ",
        paste(faltantes, collapse = ", ")
      ),
      call. = FALSE
    )
  }
  invisible(TRUE)
}

normalizar_base <- function(df, nombre_base) {
  verificar_columnas(df, cols_comunes, nombre_base)

  df |>
    select(all_of(cols_comunes)) |>
    mutate(
      id_electoral     = as.character(id_electoral),
      tipo_eleccion    = as.character(tipo_eleccion),
      fecha_eleccion   = parsear_fecha_segura(fecha_eleccion),
      cod_dpto         = suppressWarnings(as.integer(cod_dpto)),
      nom_dpto         = limpiar_texto(nom_dpto),
      cod_mpio         = suppressWarnings(as.integer(cod_mpio)),
      nom_mpio         = limpiar_texto(nom_mpio),
      codigo_partido   = as.character(codigo_partido),
      primer_apellido  = limpiar_texto(primer_apellido),
      segundo_apellido = limpiar_texto(segundo_apellido),
      nombres          = limpiar_texto(nombres),
      votos            = suppressWarnings(as.numeric(votos)),
      curules          = suppressWarnings(as.numeric(curules)),
      tipo_cargo       = as.character(tipo_cargo)
    )
}

imprimir_titulo <- function(txt) {
  cat("\n\n")
  cat("============================================================\n")
  cat(txt, "\n")
  cat("============================================================\n")
}

# ------------------------------------------------------------
# >>> CRISP-DM | FASE 2 — DATA UNDERSTANDING  (Tesis Cap. 2, §2.1-2.2)
# ------------------------------------------------------------
# ============================================================
# 2. CARGA DE LA BASE TERRITORIAL LIMPIA
# ============================================================

imprimir_titulo("1. CARGA DE BASE TERRITORIAL LIMPIA")

base_total <- readRDS("02_prepare_data/output/10_limpieza_consolidada/territorial.rds") |>
  dplyr::group_by(cod_mpio, fecha_eleccion, tipo_cargo) |>
  dplyr::mutate(votos_total_mpio=sum(votos, na.rm=TRUE), prop_votacion=dplyr::if_else(votos_total_mpio>0, votos/votos_total_mpio, 0)) |>
  dplyr::ungroup()

cat("Filas en base_total:", nrow(base_total), "\n")
cat("Apellidos únicos:", n_distinct(base_total$primer_apellido), "\n")

# --- Tablas de cobertura desagregadas (Tesis Cap. 2, §2.2): los dos cat() de
#     arriba solo dan un total nacional, que no alcanza para justificar nada en
#     un capítulo de Data Understanding. Estas tablas desagregan por tipo de
#     cargo y por período histórico. No reemplazan los cat() originales, los
#     complementan. ---

# Períodos históricos usados en todo el documento (coinciden con la lectura
# "Frente Nacional -> post-1991 -> período reciente" del Cap. 6, §6.4).
clasificar_periodo <- function(fecha) {
  anio <- as.integer(format(fecha, "%Y"))
  case_when(
    is.na(anio)   ~ "Sin fecha",
    anio < 1958   ~ "Antes de 1958",
    anio <= 1974  ~ "Frente Nacional (1958-1974)",
    anio <= 1990  ~ "Transición (1975-1990)",
    anio <= 2002  ~ "Post-Constitución 1991 (1991-2002)",
    anio <= 2014  ~ "Consolidación (2003-2014)",
    TRUE          ~ "Período reciente (2015-2023)"
  )
}

niveles_periodo <- c(
  "Antes de 1958", "Frente Nacional (1958-1974)", "Transición (1975-1990)",
  "Post-Constitución 1991 (1991-2002)", "Consolidación (2003-2014)",
  "Período reciente (2015-2023)", "Sin fecha"
)

# Tabla 2.1 — Cobertura de base_total por tipo de cargo
tabla_cobertura_cargo <- base_total |>
  group_by(tipo_cargo) |>
  summarise(
    n_registros = n(),
    n_apellidos = n_distinct(primer_apellido),
    n_municipios = n_distinct(cod_mpio),
    n_departamentos = n_distinct(cod_dpto),
    n_elecciones = n_distinct(fecha_eleccion),
    fecha_min = min(fecha_eleccion, na.rm = TRUE),
    fecha_max = max(fecha_eleccion, na.rm = TRUE),
    .groups = "drop"
  ) |>
  bind_rows(
    base_total |>
      summarise(
        tipo_cargo = "TOTAL",
        n_registros = n(),
        n_apellidos = n_distinct(primer_apellido),
        n_municipios = n_distinct(cod_mpio),
        n_departamentos = n_distinct(cod_dpto),
        n_elecciones = n_distinct(fecha_eleccion),
        fecha_min = min(fecha_eleccion, na.rm = TRUE),
        fecha_max = max(fecha_eleccion, na.rm = TRUE)
      )
  )

cat("\n--- Tabla 2.1: Cobertura por tipo de cargo (base_total) ---\n")
print(tabla_cobertura_cargo, n = Inf)

# Tabla 2.2 — Cobertura de base_total por tipo de cargo x período histórico.
# Esta es la que realmente permite justificar decisiones de alcance: por
# ejemplo, si un cargo casi no tiene registros en un período, se explica por
# qué ese período queda subrepresentado en los modelos más adelante.
tabla_cobertura_periodo <- base_total |>
  mutate(periodo = clasificar_periodo(fecha_eleccion)) |>
  group_by(tipo_cargo, periodo) |>
  summarise(
    n_registros = n(),
    n_apellidos = n_distinct(primer_apellido),
    n_elecciones = n_distinct(fecha_eleccion),
    .groups = "drop"
  ) |>
  mutate(periodo = factor(periodo, levels = niveles_periodo)) |>
  arrange(tipo_cargo, periodo)

cat("\n--- Tabla 2.2: Cobertura por tipo de cargo x período histórico (base_total) ---\n")
print(tabla_cobertura_periodo, n = Inf)


# ------------------------------------------------------------
# >>> CRISP-DM | FASE 3 — DATA PREPARATION  (Tesis Cap. 3, §3.2)
# ------------------------------------------------------------
# ============================================================
# 4. IDENTIFICACIÓN DE GANADORES POR TIPO DE CARGO
# ============================================================
# Cada cargo tiene una unidad territorial de competencia distinta:
#   - Alcaldía: gana una persona por municipio y fecha.
#   - Gobernación: gana una persona por departamento y fecha.
#   - Cámara y Asamblea: se consideran ganadores los registros con curules == 1.
#
# Como la unidad analítica es el apellido, después se cruzan los apellidos ganadores
# con sus votos municipales. Esto no busca reconstruir el resultado individual, sino
# la huella territorial de apellidos que han logrado victorias políticas.
# ============================================================

imprimir_titulo("3. GANADORES POR CARGO")

ganadores_alcaldia <- base_total |>
  filter(tipo_cargo == "alcaldia") |>
  group_by(cod_mpio, fecha_eleccion) |>
  slice_max(order_by = votos, n = 1, with_ties = FALSE) |>
  ungroup()

ganadores_gobernacion <- base_total |>
  filter(tipo_cargo == "gobernacion") |>
  group_by(cod_dpto, fecha_eleccion, primer_apellido, segundo_apellido, nombres) |>
  summarise(votos = sum(votos, na.rm = TRUE), codigo_partido = first(codigo_partido), .groups = "drop") |>
  group_by(cod_dpto, fecha_eleccion) |>
  slice_max(order_by = votos, n = 1, with_ties = FALSE) |>
  ungroup() |>
  mutate(tipo_cargo = "gobernacion")

ganadores_camara <- base_total |>
  filter(tipo_cargo == "camara", curules == 1) |>
  distinct(primer_apellido, fecha_eleccion, cod_dpto, codigo_partido, tipo_cargo)

ganadores_asamblea <- base_total |>
  filter(tipo_cargo == "asamblea", curules == 1) |>
  distinct(primer_apellido, fecha_eleccion, cod_dpto, codigo_partido, tipo_cargo)

ganadores_final <- bind_rows(
  ganadores_alcaldia,
  ganadores_gobernacion,
  ganadores_camara,
  ganadores_asamblea
)

cat("Filas en ganadores_final:", nrow(ganadores_final), "\n")
cat("Apellidos ganadores únicos:", n_distinct(ganadores_final$primer_apellido), "\n")

# --- Tablas de cobertura desagregadas de ganadores (Tesis Cap. 2, §2.2 /
#     Cap. 3, §3.2), mismo criterio que la Tabla 2.1-2.2 pero sobre el
#     universo ya filtrado a ganadores. ---

# Tabla 2.3 — Cobertura de ganadores_final por tipo de cargo
tabla_ganadores_cargo <- ganadores_final |>
  group_by(tipo_cargo) |>
  summarise(
    n_ganadores = n(),
    n_apellidos_unicos = n_distinct(primer_apellido),
    n_departamentos = n_distinct(cod_dpto),
    n_elecciones = n_distinct(fecha_eleccion),
    fecha_min = min(fecha_eleccion, na.rm = TRUE),
    fecha_max = max(fecha_eleccion, na.rm = TRUE),
    .groups = "drop"
  ) |>
  bind_rows(
    ganadores_final |>
      summarise(
        tipo_cargo = "TOTAL",
        n_ganadores = n(),
        n_apellidos_unicos = n_distinct(primer_apellido),
        n_departamentos = n_distinct(cod_dpto),
        n_elecciones = n_distinct(fecha_eleccion),
        fecha_min = min(fecha_eleccion, na.rm = TRUE),
        fecha_max = max(fecha_eleccion, na.rm = TRUE)
      )
  )

cat("\n--- Tabla 2.3: Cobertura de ganadores por tipo de cargo ---\n")
print(tabla_ganadores_cargo, n = Inf)

# Tabla 2.4 — Ganadores por tipo de cargo x período histórico
tabla_ganadores_periodo <- ganadores_final |>
  mutate(periodo = clasificar_periodo(fecha_eleccion)) |>
  group_by(tipo_cargo, periodo) |>
  summarise(
    n_ganadores = n(),
    n_apellidos_unicos = n_distinct(primer_apellido),
    .groups = "drop"
  ) |>
  mutate(periodo = factor(periodo, levels = niveles_periodo)) |>
  arrange(tipo_cargo, periodo)

cat("\n--- Tabla 2.4: Ganadores por tipo de cargo x período histórico ---\n")
print(tabla_ganadores_periodo, n = Inf)

# Tabla 2.5 — Apellidos que repiten victoria en el mismo cargo (continuidad
# política básica, antes del filtro multicargo y del HHI). Da una primera
# idea de qué tan disperso o concentrado es el poder por tipo de cargo.
tabla_repeticion_ganadores <- ganadores_final |>
  group_by(primer_apellido, tipo_cargo) |>
  summarise(n_victorias = n_distinct(fecha_eleccion), .groups = "drop") |>
  group_by(tipo_cargo) |>
  summarise(
    n_apellidos = n_distinct(primer_apellido),
    n_apellidos_repiten = n_distinct(primer_apellido[n_victorias > 1]),
    pct_repiten = round(100 * n_apellidos_repiten / n_apellidos, 1),
    .groups = "drop"
  )

cat("\n--- Tabla 2.5: Apellidos que repiten victoria en el mismo cargo ---\n")
print(tabla_repeticion_ganadores, n = Inf)


# ------------------------------------------------------------
# >>> CRISP-DM | FASE 3 — DATA PREPARATION  (Tesis Cap. 3, §3.2)
# ------------------------------------------------------------
# ============================================================
# 5. VOTOS MUNICIPALES DE APELLIDOS GANADORES
# ============================================================
# Esta sección crea la base analítica que usará el PCA. Primero resume los votos
# por apellido, fecha, cargo, departamento y municipio. Luego conserva solamente
# aquellos apellidos que aparecen en la tabla de ganadores. La unión se hace por
# apellido-fecha-cargo porque se analiza la huella territorial del apellido, no
# exclusivamente la candidatura individual.
# ============================================================

imprimir_titulo("4. VOTOS MUNICIPALES DE APELLIDOS GANADORES")

votos_municipio <- base_total |>
  filter(votos > 0, !is.na(cod_mpio), !is.na(primer_apellido)) |>
  group_by(primer_apellido, fecha_eleccion, tipo_cargo, cod_dpto, cod_mpio) |>
  summarise(
    votos = sum(votos, na.rm = TRUE),
    votos_total_mpio = first(votos_total_mpio),
    prop_votacion = sum(votos, na.rm = TRUE) / first(votos_total_mpio),
    .groups = "drop"
  )

ganadores_con_mpio <- bind_rows(
  ganadores_final |>
    filter(tipo_cargo == "alcaldia") |>
    group_by(primer_apellido, fecha_eleccion, tipo_cargo, cod_mpio) |>
    summarise(codigo_partido = first(codigo_partido), .groups = "drop") |>
    inner_join(votos_municipio, by = c("primer_apellido", "fecha_eleccion", "tipo_cargo", "cod_mpio")),
  ganadores_final |>
    filter(tipo_cargo != "alcaldia") |>
    group_by(primer_apellido, fecha_eleccion, tipo_cargo, cod_dpto) |>
    summarise(codigo_partido = first(codigo_partido), .groups = "drop") |>
    inner_join(votos_municipio, by = c("primer_apellido", "fecha_eleccion", "tipo_cargo", "cod_dpto"))
)

cat("Filas en ganadores_con_mpio:", nrow(ganadores_con_mpio), "\n")
cat("Apellidos en ganadores_con_mpio:", n_distinct(ganadores_con_mpio$primer_apellido), "\n")

# ------------------------------------------------------------
# >>> CRISP-DM | FASE 3 — DATA PREPARATION  (Tesis Cap. 3)
#     Nota: también es la base metodológica del Cap. 6, §6.1 (cruce multi-cargo Senado × territoriales)
# ------------------------------------------------------------
# ============================================================
# 6. FILTRO MULTICARGO
# ============================================================
# El filtro multicargo conserva solo apellidos que han ganado en más de un tipo
# de cargo. La hipótesis política es que un apellido con presencia en varios
# niveles institucionales puede expresar transferencia territorial de poder:
# alcaldía -> asamblea -> cámara / gobernación.
# ============================================================

imprimir_titulo("5. FILTRO MULTICARGO")

apellidos_multicargo <- ganadores_final |>
  group_by(primer_apellido) |>
  summarise(
    n_tipos_cargo = n_distinct(tipo_cargo),
    cargos = paste(sort(unique(tipo_cargo)), collapse = " + "),
    n_victorias = n(),
    n_elecciones = n_distinct(fecha_eleccion),
    .groups = "drop"
  ) |>
  filter(n_tipos_cargo > 1) |>
  arrange(desc(n_tipos_cargo), desc(n_victorias))

resumen_cargos_antes <- ganadores_final |>
  group_by(primer_apellido) |>
  summarise(cargos = paste(sort(unique(tipo_cargo)), collapse = " + "), .groups = "drop") |>
  count(cargos, sort = TRUE) |>
  mutate(pct = round(n / sum(n) * 100, 1))

resumen_cargos_multicargo <- apellidos_multicargo |>
  count(cargos, sort = TRUE) |>
  mutate(pct = round(n / sum(n) * 100, 1))

cat("Distribución de cargos antes del filtro:\n")
print(resumen_cargos_antes, n = Inf)

cat("\nDistribución de cargos después del filtro multicargo:\n")
print(resumen_cargos_multicargo, n = Inf)

# ------------------------------------------------------------
# >>> CRISP-DM | FASE 3 — DATA PREPARATION  (Tesis Cap. 3, §3.4)
# ------------------------------------------------------------
# ============================================================
# 7. FILTRO DE CONCENTRACIÓN TERRITORIAL HHI
# ============================================================
# El HHI se calcula con la distribución de victorias por departamento. Sirve para
# filtrar apellidos que aparecen por frecuencia poblacional en muchos territorios
# y conservar aquellos con concentración territorial mínima.
#
# Interpretación intuitiva:
#   - HHI cercano a 1: victorias muy concentradas en un departamento.
#   - HHI bajo: victorias dispersas en muchos departamentos.
# ============================================================

imprimir_titulo("6. FILTRO DE CONCENTRACIÓN HHI")

# ------------------------------------------------------------------
# ¿POR QUÉ SE NECESITA EL FILTRO HHI? (Tesis Cap. 3, §3.4)
# ------------------------------------------------------------------
# El problema que resuelve el HHI:
#   Contar victorias o sumar votos por apellido NO distingue entre dos
#   situaciones muy distintas: (a) un apellido común en Colombia (ej.
#   "RODRIGUEZ", "GOMEZ", "GARCIA") que gana en muchos municipios de muchos
#   departamentos simplemente porque es un apellido frecuente en la
#   población, sin que eso implique ninguna familia política ni
#   transferencia de poder; y (b) un apellido que gana repetidamente en un
#   mismo departamento o un grupo pequeño de departamentos vecinos, lo cual sí
#   es compatible con la hipótesis de una élite política con base
#   territorial. Si el análisis solo contara victorias o votos totales, (a) y
#   (b) podrían verse idénticos con el mismo número de victorias, aunque
#   representen fenómenos completamente distintos. El HHI resuelve esto
#   porque no mide CUÁNTO gana un apellido, sino QUÉ TAN CONCENTRADAS están
#   esas victorias geográficamente.
#
# Cómo funciona (intuición):
#   HHI = suma de (proporción de victorias o votos en cada departamento)^2
#   - Un apellido con victorias repartidas por igual en, digamos, 20
#     departamentos (5% en cada uno) tiene un HHI muy bajo (~0.05): esta es
#     la firma de un apellido común, disperso por todo el país.
#   - Un apellido con el 90% de sus victorias concentradas en un solo
#     departamento tiene un HHI cercano a 0.81-1: esta es la firma de una
#     base territorial concentrada, compatible con una élite política local.
#   Elevar al cuadrado cada proporción (en vez de solo sumarlas) es lo que
#   hace que el índice premie la concentración: un departamento con 90% de
#   las victorias aporta 0.81 al índice, mientras que diez departamentos con
#   9% cada uno solo aportan 0.081 en total, aunque sumen el mismo 90%.
#
# Ejemplo numérico (ilustrativo, no son datos reales):
#   Apellido "COMÚN": victorias repartidas 4% en cada uno de 25 departamentos
#     -> HHI = 25 * (0.04)^2 = 0.04  (muy disperso -> queda FUERA del filtro)
#   Apellido "DINASTÍA": 70% de victorias en un departamento, el 30% restante
#     repartido en 3 departamentos vecinos (10% cada uno)
#     -> HHI = 0.70^2 + 3*(0.10)^2 = 0.49 + 0.03 = 0.52  (concentrado -> ENTRA)
#   Ambos podrían tener el mismo número total de victorias; lo que los
#   distingue es exclusivamente el HHI.
#
# Por qué el umbral es 0.25:
#   Es el mismo umbral que usan el Departamento de Justicia de EE.UU. (DOJ) y
#   la FTC para clasificar un mercado como "altamente concentrado" en el
#   análisis de fusiones empresariales (HHI >= 2500 en su escala de 0-10000,
#   equivalente a 0.25 en la escala de 0-1 usada aquí). Es una analogía
#   tomada prestada de la economía industrial, no un estándar diseñado para
#   ciencia política electoral -- por eso es importante decirlo
#   explícitamente en la tesis (Cap. 3, §3.4) como una decisión metodológica
#   justificada por convención, no como un valor derivado de la distribución
#   de los datos. Vale la pena mencionarlo también como limitación en el
#   Cap. 5, §5.5 (el umbral no se calibró contra los datos colombianos
#   específicamente).
# ------------------------------------------------------------------

concentracion_apellidos <- ganadores_final |>
  filter(!is.na(cod_dpto)) |>
  group_by(primer_apellido, cod_dpto) |>
  summarise(victorias_dpto = n(), .groups = "drop") |>
  group_by(primer_apellido) |>
  mutate(
    victorias_total = sum(victorias_dpto),
    prop_dpto = victorias_dpto / victorias_total
  ) |>
  summarise(
    hhi = sum(prop_dpto^2),
    n_dptos = n_distinct(cod_dpto),
    victorias_total = first(victorias_total),
    dpto_principal = cod_dpto[which.max(victorias_dpto)],
    pct_dpto_ppal = max(prop_dpto),
    .groups = "drop"
  )

apellidos_concentrados <- concentracion_apellidos |>
  filter(hhi >= hhi_minimo) |>
  pull(primer_apellido)

apellidos_analisis <- apellidos_multicargo |>
  filter(primer_apellido %in% apellidos_concentrados)

cat("Apellidos multicargo antes de HHI:", nrow(apellidos_multicargo), "\n")
cat("Apellidos multicargo con HHI >=", hhi_minimo, ":", nrow(apellidos_analisis), "\n")

# ------------------------------------------------------------
# >>> CRISP-DM | FASE 3 — DATA PREPARATION  (Tesis Cap. 3, §3.3)
# ------------------------------------------------------------
# ============================================================
# 8. MATRIZ REGIONAL DE ANÁLISIS
# ============================================================
# Se asigna cada departamento a una macroregión. Esta agrupación permite comparar
# patrones territoriales amplios sin mezclar dinámicas políticas muy diferentes.
# La matriz final contiene solo apellidos multicargo y concentrados.
# ============================================================

imprimir_titulo("7. MATRIZ REGIONAL DE ANÁLISIS")

catalogo_regiones <- tibble(
  cod_dpto = c(
    8, 13, 20, 23, 44, 47, 70, 88,
    5, 17, 63, 66,
    11, 25, 15, 68, 54, 73, 41,
    27, 76, 19, 52,
    50, 81, 85, 99,
    18, 86, 91, 94, 95, 97
  ),
  region = c(
    rep("caribe", 8),
    rep("antioquia_eje_cafetero", 4),
    rep("andina_centro", 7),
    rep("pacifico", 4),
    rep("llanos", 4),
    rep("amazonia", 6)
  )
)

catalogo_dptos <- tibble(
  cod_dpto = c(
    91, 5, 81, 88, 11, 13, 15, 17, 18, 19, 20, 27, 23, 25,
    94, 95, 41, 44, 47, 50, 52, 54, 86, 63, 66, 68, 70, 73,
    76, 97, 99, 85, 8
  ),
  nom_dpto_catalogo = c(
    "Amazonas", "Antioquia", "Arauca", "Archipiélago de San Andrés",
    "Bogotá D.C.", "Bolívar", "Boyacá", "Caldas", "Caquetá", "Cauca",
    "Cesar", "Chocó", "Córdoba", "Cundinamarca", "Guainía", "Guaviare",
    "Huila", "La Guajira", "Magdalena", "Meta", "Nariño",
    "Norte de Santander", "Putumayo", "Quindío", "Risaralda",
    "Santander", "Sucre", "Tolima", "Valle del Cauca", "Vaupés",
    "Vichada", "Casanare", "Atlántico"
  )
)

# --- ¿Quiénes quedaron por fuera del filtro HHI, y dónde/cuándo? (Tesis Cap.
#     3, §3.4): los dos cat() de la sección 7 solo dan el conteo (1086 ->
#     745), sin decir qué apellidos se excluyeron ni por qué. Estas tablas lo
#     hacen explícito -- fundamental para poder defender el filtro en la
#     sustentación. Se calculan aquí (no arriba, junto al filtro) porque
#     necesitan catalogo_dptos y catalogo_regiones, que se acaban de definir. ---

apellidos_excluidos_hhi <- concentracion_apellidos |>
  filter(
    primer_apellido %in% apellidos_multicargo$primer_apellido,
    hhi < hhi_minimo
  ) |>
  left_join(catalogo_dptos, by = c("dpto_principal" = "cod_dpto")) |>
  left_join(catalogo_regiones, by = c("dpto_principal" = "cod_dpto")) |>
  mutate(region = coalesce(region, "otros")) |>
  select(
    primer_apellido, hhi, n_dptos, dpto_principal, nom_dpto_catalogo, region,
    pct_dpto_ppal, victorias_total
  ) |>
  arrange(desc(hhi))

cat("\n--- Apellidos multicargo EXCLUIDOS por HHI < ", hhi_minimo,
    " (de más cerca del umbral a menos) ---\n")
print(apellidos_excluidos_hhi, n = Inf)

tabla_excluidos_por_region <- apellidos_excluidos_hhi |>
  count(region, sort = TRUE) |>
  mutate(pct = round(100 * n / sum(n), 1))

cat("\n--- Excluidos por HHI, agrupados por región del dpto. principal ---\n")
print(tabla_excluidos_por_region, n = Inf)

tabla_excluidos_por_periodo <- ganadores_final |>
  filter(primer_apellido %in% apellidos_excluidos_hhi$primer_apellido) |>
  mutate(periodo = clasificar_periodo(fecha_eleccion)) |>
  group_by(periodo) |>
  summarise(
    n_registros = n(),
    n_apellidos = n_distinct(primer_apellido),
    .groups = "drop"
  ) |>
  mutate(periodo = factor(periodo, levels = niveles_periodo)) |>
  arrange(periodo)

cat("\n--- Victorias de excluidos por HHI, por período histórico ---\n")
print(tabla_excluidos_por_periodo, n = Inf)

# Chequeo de sanidad: compara incluidos vs. excluidos en las mismas métricas,
# dentro del universo ya multicargo. Si el filtro funciona como se espera,
# los excluidos deben tener HHI bajo (dispersos en más departamentos) y NO
# necesariamente menos victorias totales -- si tuvieran menos victorias Y
# menos HHI, el filtro podría estar confundiendo concentración territorial
# con relevancia electoral, que son cosas distintas.
tabla_comparacion_incluidos_excluidos <- concentracion_apellidos |>
  filter(primer_apellido %in% apellidos_multicargo$primer_apellido) |>
  mutate(estado = if_else(hhi >= hhi_minimo, "Incluido (HHI alto)", "Excluido (HHI bajo)")) |>
  group_by(estado) |>
  summarise(
    n_apellidos = n(),
    hhi_promedio = round(mean(hhi), 3),
    hhi_mediana = round(median(hhi), 3),
    n_dptos_promedio = round(mean(n_dptos), 1),
    victorias_promedio = round(mean(victorias_total), 1),
    .groups = "drop"
  )

cat("\n--- Comparación incluidos vs. excluidos por el filtro HHI (Territorial) ---\n")
print(tabla_comparacion_incluidos_excluidos, n = Inf)

ganadores_matriz_regional <- ganadores_con_mpio |>
  filter(primer_apellido %in% apellidos_analisis$primer_apellido) |>
  left_join(catalogo_regiones, by = "cod_dpto") |>
  mutate(region = coalesce(region, "otros")) |>
  filter(region != "otros")

cat("Filas en matriz regional:", nrow(ganadores_matriz_regional), "\n")
cat("Apellidos únicos en matriz regional:", n_distinct(ganadores_matriz_regional$primer_apellido), "\n")
print(ganadores_matriz_regional |>
  count(region, sort = TRUE), n = Inf)

# --- Tabla adicional (Tesis Cap. 3, §3.3 y puente hacia Cap. 6, §6.1-6.2):
#     el conteo de arriba solo dice cuántos apellidos quedan por región. Estas
#     dos tablas cruzan región con la combinación de cargos y con el período
#     histórico, que es lo que se necesita para escribir la sección de
#     resultados regionales (Cap. 4, §4.4) con evidencia real, no solo un
#     conteo. Reutiliza clasificar_periodo()/niveles_periodo ya definidos
#     arriba en este mismo script (Tabla 2.1-2.2). ---

apellidos_region_unica <- ganadores_matriz_regional |>
  distinct(primer_apellido, region)


# Bloque trasladado a 05_descriptive/scr/01_analisis_territorial_final_depurado.R (ver log/00_bloques_descriptivos.csv).
tabla_multicargo_region_cargos <- apellidos_region_unica |>
  left_join(
    apellidos_multicargo |>
      select(primer_apellido, n_tipos_cargo, cargos),
    by = "primer_apellido"
  ) |>
  count(region, cargos, sort = TRUE) |>
  group_by(region) |>
  mutate(pct_region = round(100 * n / sum(n), 1)) |>
  ungroup() |>
  arrange(region, desc(n))

cat("\n--- Combinaciones de cargos por región (matriz final multicargo + HHI) ---\n")
print(tabla_multicargo_region_cargos, n = Inf)


tabla_multicargo_region_periodo <- ganadores_matriz_regional |>
  mutate(periodo = clasificar_periodo(fecha_eleccion)) |>
  group_by(region, periodo) |>
  summarise(
    n_registros = n(),
    n_apellidos = n_distinct(primer_apellido),
    .groups = "drop"
  ) |>
  mutate(periodo = factor(periodo, levels = niveles_periodo)) |>
  arrange(region, periodo)

cat("\n--- Matriz final (multicargo + HHI) por región x período histórico ---\n")
print(tabla_multicargo_region_periodo, n = Inf)


# Bloque trasladado a 05_descriptive/scr/01_analisis_territorial_final_depurado.R (ver log/00_bloques_descriptivos.csv).
# ------------------------------------------------------------
# >>> CRISP-DM | INFRAESTRUCTURA — funciones de apoyo (PCA, k-means, validación estadística)
#     Nota: se usan en la FASE 4 — MODELING y FASE 5 — EVALUATION, ejecutadas más adelante en este script
# ------------------------------------------------------------
# ============================================================
# 9. FUNCIONES PARA PCA, K-MEANS Y VALIDACIÓN
# ============================================================
# Esta sección concentra la lógica estadística. En el script anterior había
# funciones repetidas y corridas separadas. Aquí todo el modelamiento usa un
# solo flujo:
#   1. Construir matriz apellido x municipio.
#   2. Escalar matriz.
#   3. Aplicar PCA.
#   4. Definir componentes por análisis paralelo.
#   5. Comparar k candidatos.
#   6. Ajustar k final.
#   7. Validar el resultado.
# ============================================================

construir_matriz_apellido_mpio <- function(datos_region) {
  mat <- datos_region |>
    group_by(primer_apellido, cod_mpio) |>
    summarise(valor = mean(prop_votacion, na.rm = TRUE), .groups = "drop") |>
    tidyr::pivot_wider(
      id_cols = primer_apellido,
      names_from = cod_mpio,
      values_from = valor,
      values_fill = 0
    ) |>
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
  mat_scaled <- scale(mat)
  mat_scaled[!is.finite(mat_scaled)] <- 0
  as.matrix(mat_scaled)
}

correlacion_segura <- function(mat_scaled) {
  R <- suppressWarnings(cor(mat_scaled, use = "pairwise.complete.obs"))
  R[is.na(R)] <- 0
  diag(R) <- 1

  R_smooth <- tryCatch(
    psych::cor.smooth(R),
    error = function(e) R
  )

  R_smooth
}

calcular_pca <- function(mat_scaled, umbral_var = 0.80) {
  pca_res <- prcomp(mat_scaled, center = FALSE, scale. = FALSE)
  importancia <- summary(pca_res)$importance
  var_acumulada <- importancia[3, ]

  n_comp_80 <- min(which(var_acumulada >= umbral_var))
  n_comp_80 <- min(n_comp_80, ncol(pca_res$x), nrow(mat_scaled) - 1)
  n_comp_80 <- max(1, n_comp_80)

  list(
    pca = pca_res,
    var_acumulada = var_acumulada,
    n_comp_80 = n_comp_80,
    scores_80 = as.matrix(pca_res$x[, 1:n_comp_80, drop = FALSE])
  )
}

calcular_componentes_paralelo <- function(mat_scaled, titulo) {
  resultado <- list(n_comp = NA_integer_, tabla = tibble::tibble())

  tryCatch({
    set.seed(semilla_modelos)
    ap <- psych::fa.parallel(
      mat_scaled,
      fa = "pc",
      n.iter = 100,
      plot = FALSE,
      show.legend = FALSE,
      main = paste("Análisis paralelo —", titulo)
    )
    resultado$n_comp <- as.integer(ap$ncomp)
    n_max <- min(length(ap$pc.values), length(ap$pc.sim))
    resultado$tabla <- tibble::tibble(
      comp = rep(seq_len(n_max), 2),
      valor = c(ap$pc.values[seq_len(n_max)], ap$pc.sim[seq_len(n_max)]),
      serie = rep(c("Valores propios observados", "Modelo nulo (permutación)"), each = n_max)
    )
  }, error = function(e) {
    cat("Análisis paralelo con error en", titulo, ":", conditionMessage(e), "\n")
  })

  resultado
}
davies_bouldin_manual <- function(scores, cluster) {
  scores <- as.matrix(scores)
  ids <- sort(unique(cluster))
  if (length(ids) < 2) return(NA_real_)

  centroids <- do.call(
    rbind,
    lapply(ids, function(i) colMeans(scores[cluster == i, , drop = FALSE]))
  )

  s_i <- sapply(seq_along(ids), function(j) {
    pts <- scores[cluster == ids[j], , drop = FALSE]
    if (nrow(pts) <= 1) return(0)
    mean(sqrt(rowSums(sweep(pts, 2, centroids[j, ])^2)))
  })

  d_c <- as.matrix(dist(centroids))
  diag(d_c) <- Inf

  db <- mean(sapply(seq_along(ids), function(i) {
    max(sapply(setdiff(seq_along(ids), i), function(j) {
      (s_i[i] + s_i[j]) / d_c[i, j]
    }), na.rm = TRUE)
  }), na.rm = TRUE)

  round(db, 4)
}

evaluar_kmeans <- function(scores, k) {
  scores <- as.matrix(scores)

  if (nrow(scores) <= k || k < 2) {
    return(tibble(
      k = k,
      wss = NA_real_,
      calinski_harabasz = NA_real_,
      davies_bouldin = NA_real_,
      dunn = NA_real_,
      silueta_promedio = NA_real_,
      min_cluster = NA_integer_,
      max_cluster = NA_integer_,
      n_clusters_pequenos = NA_integer_
    ))
  }

  set.seed(semilla_modelos)
  km_obj <- kmeans(scores, centers = k, nstart = 50)
  d <- dist(scores)

  cs <- tryCatch(
    fpc::cluster.stats(d, km_obj$cluster),
    error = function(e) NULL
  )

  tamanos <- as.integer(table(km_obj$cluster))

  tibble(
    k = k,
    wss = km_obj$tot.withinss,
    calinski_harabasz = ifelse(is.null(cs), NA_real_, round(cs$ch, 4)),
    davies_bouldin = davies_bouldin_manual(scores, km_obj$cluster),
    dunn = ifelse(is.null(cs), NA_real_, round(cs$dunn, 4)),
    silueta_promedio = ifelse(is.null(cs), NA_real_, round(cs$avg.silwidth, 4)),
    min_cluster = min(tamanos),
    max_cluster = max(tamanos),
    n_clusters_pequenos = sum(tamanos < 3)
  )
}

seleccionar_k_recomendado <- function(tabla_k) {
  # El ranking combina cuatro criterios internos:
  #   - Silueta alta.
  #   - Davies-Bouldin bajo.
  #   - Dunn alto.
  #   - Calinski-Harabasz alto.
  # Además, penaliza soluciones con clústeres de 1 o 2 apellidos porque suelen ser
  # outliers más que grupos políticos. Si todos los k generan clústeres pequeños,
  # se elige el mejor por ranking pero se deja la alerta para interpretación.

  base <- tabla_k |>
    filter(
      !is.na(calinski_harabasz),
      !is.na(davies_bouldin),
      !is.na(dunn),
      !is.na(silueta_promedio)
    )

  if (nrow(base) == 0) return(NA_integer_)

  base_rank <- base |>
    mutate(
      rank_silueta = min_rank(desc(silueta_promedio)),
      rank_db = min_rank(davies_bouldin),
      rank_dunn = min_rank(desc(dunn)),
      rank_ch = min_rank(desc(calinski_harabasz)),
      penalizacion_pequenos = n_clusters_pequenos * 2,
      puntaje_total = rank_silueta + rank_db + rank_dunn + rank_ch + penalizacion_pequenos
    ) |>
    arrange(puntaje_total, n_clusters_pequenos, desc(silueta_promedio), davies_bouldin)

  base_rank$k[1]
}

seleccionar_k_recomendado <- function(tabla_k) {
  base <- tabla_k[!is.na(tabla_k$silueta_promedio) & !is.na(tabla_k$davies_bouldin), , drop = FALSE]
  if (nrow(base) == 0) return(NA_integer_)
  admisibles <- base[!is.na(base$min_cluster) & base$min_cluster >= 3, , drop = FALSE]
  if (nrow(admisibles) == 0) admisibles <- base
  empatados <- admisibles[admisibles$silueta_promedio >= max(admisibles$silueta_promedio) - 0.02, , drop = FALSE]
  as.integer(empatados$k[order(empatados$davies_bouldin, -empatados$silueta_promedio)][1])
}

kmeans_cbi_tesis <- function(data, k) {
  km <- tryCatch(
    kmeans(data, centers = k, nstart = 50),
    error = function(e) kmeans(data, centers = k, nstart = 50, iter.max = 100, algorithm = "Lloyd")
  )
  list(result = km, nc = k, clusterlist = lapply(seq_len(k), function(i) km$cluster == i), partition = km$cluster, clustermethod = "kmeans")
}

estabilidad_por_k <- function(scores, k_candidatos) {
  purrr::map_dfr(k_candidatos, function(k) {
    cb <- tryCatch(
      fpc::clusterboot(
        as.matrix(scores), B = n_boot_k, bootmethod = "boot",
        clustermethod = kmeans_cbi_tesis, k = k,
        seed = semilla_modelos, count = FALSE, showplots = FALSE
      ),
      error = function(e) NULL
    )
    if (is.null(cb)) {
      return(tibble::tibble(k = k, jaccard_min_fuera_nucleo = NA_real_, n_clusters_inestables = NA_integer_, admisible_estabilidad = FALSE))
    }
    tam <- tabulate(cb$partition, cb$nc)
    jac <- cb$bootmean[-which.max(tam)]
    tibble::tibble(
      k = k,
      jaccard_min_fuera_nucleo = round(min(jac, na.rm = TRUE), 3),
      n_clusters_inestables = sum(is.na(jac) | jac < umbral_jaccard_k),
      admisible_estabilidad = all(!is.na(jac) & jac >= umbral_jaccard_k)
    )
  })
}

seleccionar_k_estabilidad <- function(tabla_k) {
  admisibles <- tabla_k$k[!is.na(tabla_k$admisible_estabilidad) & tabla_k$admisible_estabilidad]
  if (length(admisibles) == 0) return(as.integer(min(tabla_k$k)))
  as.integer(max(admisibles))
}

clasificar_fortaleza_validacion <- function(kmo, k_gap_1se, kw_hhi_p, kw_prop_p, min_cluster) {
  case_when(
    !is.na(kmo) && kmo < 0.60 ~ "Cautela: KMO bajo",
    !is.na(min_cluster) && min_cluster < 3 ~ "Cautela: clúster pequeño / posible outlier",
    !is.na(k_gap_1se) && k_gap_1se == 1 ~ "Cautela: Gap sugiere k = 1",
    (!is.na(kw_hhi_p) && kw_hhi_p < 0.05) | (!is.na(kw_prop_p) && kw_prop_p < 0.05) ~ "Fuerte: diferencias sustantivas",
    TRUE ~ "Exploratorio"
  )
}

# ------------------------------------------------------------
# >>> CRISP-DM | FASE 4 — MODELING (configuración previa)  (Tesis Cap. 4, §4.1)
# ------------------------------------------------------------
# ============================================================
# 10. CONFIGURACIÓN REGIONAL DE MODELOS
# ============================================================
# k_final se fija con base en la validación revisada que ya corriste:
#   Caribe = 4, Antioquia = 2, Andina = 4, Pacífico = 4, Llanos = 2, Amazonía = 2.
# Si prefieres que el script escoja automáticamente el k por ranking, cambia k_final
# a NA en la región que quieras automatizar.
# ============================================================

config_regiones <- list(
  caribe = list(
    filtro = "caribe",
    titulo = "Región Caribe",
    k_candidatos = 2:8,
    k_final = 4
  ),
  antioquia = list(
    filtro = "antioquia_eje_cafetero",
    titulo = "Región Antioquia-Eje Cafetero",
    k_candidatos = 2:8,
    k_final = 2
  ),
  andina = list(
    filtro = "andina_centro",
    titulo = "Región Andina Centro",
    k_candidatos = 2:8,
    k_final = 4
  ),
  pacifico = list(
    filtro = "pacifico",
    titulo = "Región Pacífico",
    k_candidatos = 2:8,
    k_final = 4
  ),
  llanos = list(
    filtro = "llanos",
    titulo = "Región Llanos",
    k_candidatos = 2:8,
    k_final = 2
  ),
  amazonia = list(
    filtro = "amazonia",
    titulo = "Región Amazonía",
    k_candidatos = 2:8,
    k_final = 2
  )
)

config_regiones <- lapply(config_regiones, function(cfg) {
  cfg$k_final <- NA_integer_
  cfg
})

# ------------------------------------------------------------
# >>> CRISP-DM | FASE 4 — MODELING + FASE 5 — EVALUATION (fusionadas)  (Tesis Cap. 4 §4.2-4.4 / Cap. 5 §5.1-5.3)
#     Nota: el modelado y la validación estadística se ejecutan juntos por región
# ------------------------------------------------------------
# ============================================================
# 11. MODELOS Y VALIDACIÓN REGIONAL
# ============================================================
# Esta es la sección central. Corre PCA + k-means + validación para cada región.
# A diferencia del script anterior, aquí no se generan modelos antes de validar;
# el modelo final sale del mismo flujo de validación.
# ============================================================

imprimir_titulo("8. MODELOS Y VALIDACIÓN REGIONAL")

resultados_regionales <- list()
tabla_validacion <- tibble()
tabla_comparacion_k <- tibble()
apellidos_clusters_regionales <- tibble()
perfil_clusters_regionales <- tibble()

for (nom_region in names(config_regiones)) {

  cfg <- config_regiones[[nom_region]]
  titulo <- cfg$titulo

  imprimir_titulo(paste("VALIDACIÓN —", titulo))

  datos_region <- ganadores_matriz_regional |>
    filter(region == cfg$filtro)

  mat <- construir_matriz_apellido_mpio(datos_region)

  if (nrow(mat) < 10 || ncol(mat) < 2) {
    cat("Región omitida por pocos registros o pocas columnas útiles:", titulo, "\n")
    next
  }

  mat_scaled <- escalar_matriz(mat)
  R_segura <- correlacion_segura(mat_scaled)
  pca_obj <- calcular_pca(mat_scaled, umbral_varianza_pca)

  # -----------------------------
  # Validación PCA: KMO, Bartlett y análisis paralelo
  # -----------------------------

  kmo_val <- NA_real_
  kmo_cat <- NA_character_
  bartlett_p <- NA_real_
  n_comp_paralelo <- NA_integer_

  tryCatch({
    kmo_res <- psych::KMO(R_segura)
    kmo_val <- round(kmo_res$MSA, 3)
    kmo_cat <- case_when(
      kmo_val >= 0.90 ~ "Excelente",
      kmo_val >= 0.80 ~ "Bueno",
      kmo_val >= 0.70 ~ "Aceptable",
      kmo_val >= 0.60 ~ "Mediocre",
      TRUE ~ "Inaceptable"
    )
    cat("KMO:", kmo_val, "[", kmo_cat, "]\n")
  }, error = function(e) {
    cat("KMO con error:", conditionMessage(e), "\n")
  })

  tryCatch({
    bt <- psych::cortest.bartlett(R_segura, n = nrow(mat_scaled))
    bartlett_p <- bt$p.value
    cat("Bartlett p:", round(bartlett_p, 6), "\n")
  }, error = function(e) {
    cat("Bartlett con error:", conditionMessage(e), "\n")
  })

  resultado_paralelo <- calcular_componentes_paralelo(mat_scaled, titulo)
  n_comp_paralelo <- resultado_paralelo$n_comp

  if (is.na(n_comp_paralelo) || n_comp_paralelo < 1) {
    n_comp_paralelo <- pca_obj$n_comp_80
  }

  n_comp_usados <- min(
    n_comp_paralelo,
    ncol(pca_obj$pca$x),
    nrow(mat_scaled) - 1
  )
  n_comp_usados <- max(1, n_comp_usados)

  scores <- as.matrix(pca_obj$pca$x[, 1:n_comp_usados, drop = FALSE])

  cat("Componentes PCA 80% varianza:", pca_obj$n_comp_80, "\n")
  cat("Componentes análisis paralelo:", n_comp_paralelo, "\n")
  cat("Componentes usados en modelo final:", n_comp_usados, "\n")

  # -----------------------------
  # Selección de k: Gap, NbClust y métricas internas
  # -----------------------------

  k_candidatos <- cfg$k_candidatos[cfg$k_candidatos < nrow(scores)]
  k_candidatos <- sort(unique(k_candidatos))

  k_gap_1se <- NA_integer_
  k_gap_global <- NA_integer_
  k_nbclust <- NA_integer_
  tabla_gap <- tibble::tibble()

  # --- Codo / WSS: complementa a Gap Statistic y NbClust (Tesis Cap. 4, §4.3).
  #     Sin etiqueta de fase propia: queda dentro del mismo bloque de FASE 4/5. ---
  # Los valores WSS para el panel del codo se calculan en tabla_k.

  tryCatch({
    set.seed(semilla_modelos)
    gap_res <- cluster::clusGap(
      scores,
      FUN = kmeans,
      K.max = max(k_candidatos),
      B = 200,
      nstart = 50,
      verbose = FALSE
    )

    k_gap_1se <- cluster::maxSE(
      gap_res$Tab[, "gap"],
      gap_res$Tab[, "SE.sim"],
      method = "Tibs2001SEmax"
    )

    k_gap_global <- which.max(gap_res$Tab[, "gap"])
    tabla_gap <- tibble::tibble(k = seq_len(nrow(gap_res$Tab)), gap = gap_res$Tab[, "gap"], se = gap_res$Tab[, "SE.sim"])
    cat("Gap Statistic 1-SE:", k_gap_1se, "\n")
    cat("Gap Statistic máximo global:", k_gap_global, "\n")

  }, error = function(e) {
    cat("Gap Statistic con error:", conditionMessage(e), "\n")
  })

  tryCatch({
    if (nrow(scores) <= 400) {
      set.seed(semilla_modelos)
      nb <- suppressWarnings(
        NbClust::NbClust(
          data = scores,
          distance = "euclidean",
          min.nc = min(k_candidatos),
          max.nc = max(k_candidatos),
          method = "kmeans",
          index = "all"
        )
      )

      nb_vec <- as.integer(nb$Best.nc["Number_clusters", ])
      nb_vec <- nb_vec[!is.na(nb_vec)]
      nb_vec <- nb_vec[nb_vec >= min(k_candidatos) & nb_vec <= max(k_candidatos)]

      if (length(nb_vec) > 0) {
        k_nbclust <- as.integer(names(which.max(table(nb_vec))))
        cat("NbClust mayoría de índices:", k_nbclust, "\n")
        print(table(nb_vec))
      }
    } else {
      cat("NbClust omitido por tamaño n > 400\n")
    }
  }, error = function(e) {
    cat("NbClust con error:", conditionMessage(e), "\n")
  })

  tabla_k <- purrr::map_dfr(k_candidatos, ~ evaluar_kmeans(scores, .x)) |>
    mutate(region = nom_region, .before = 1)

  tabla_k <- tabla_k |>
    dplyr::left_join(estabilidad_por_k(scores, k_candidatos), by = "k")
  k_recomendado_auto <- seleccionar_k_estabilidad(tabla_k)
  print(tabla_k[, c("k", "silueta_promedio", "min_cluster", "jaccard_min_fuera_nucleo", "n_clusters_inestables", "admisible_estabilidad")])
  cfg$k_final <- NA_integer_
  k_final <- if (!is.null(cfg$k_final) && !is.na(cfg$k_final)) cfg$k_final else k_recomendado_auto

  cat("k recomendado automático:", k_recomendado_auto, "\n")
  cat("k final usado:", k_final, "\n")
  print(tabla_k)

  # -----------------------------
  # Ajuste final de k-means
  # -----------------------------

  set.seed(semilla_modelos)
  km_obj <- kmeans(scores, centers = k_final, nstart = 50)

  km_df <- tibble(
    primer_apellido = rownames(mat),
    cluster = as.integer(km_obj$cluster),
    region_modelo = nom_region
  )

  tamanos_cluster <- km_df |>
    count(cluster, name = "n_apellidos_cluster") |>
    mutate(
      tipo_cluster = if_else( n_apellidos_cluster < 3, "Atípico / posible outlier", "Núcleo interpretable" )
    )

  km_df <- km_df |>
    left_join(tamanos_cluster, by = "cluster")

  # -----------------------------
  # Calidad interna del k final
  # -----------------------------

  d <- dist(scores)
  ch_val <- NA_real_
  dunn_val <- NA_real_
  sil_val <- NA_real_
  db_val <- NA_real_

  tryCatch({
    cs <- fpc::cluster.stats(d, km_obj$cluster)
    ch_val <- round(cs$ch, 4)
    dunn_val <- round(cs$dunn, 4)
    sil_val <- round(cs$avg.silwidth, 4)
    db_val <- davies_bouldin_manual(scores, km_obj$cluster)

    cat("Calinski-Harabasz:", ch_val, "\n")
    cat("Dunn:", dunn_val, "\n")
    cat("Silueta promedio:", sil_val, "\n")
    cat("Davies-Bouldin:", db_val, "\n")

  }, error = function(e) {
    cat("Calidad interna con error:", conditionMessage(e), "\n")
  })

  # -----------------------------
  # Estabilidad Bootstrap
  # -----------------------------

  estabilidad_resumen <- NULL

  tryCatch({
    set.seed(semilla_modelos)
    estab <- clValid::clValid(
      scores,
      nClust = k_candidatos,
      clMethods = "kmeans",
      validation = "stability"
    )
    cat("Medidas de estabilidad APN, AD, ADM, FOM:\n")
    print(clValid::measures(estab))
    cat("k óptimo por estabilidad:\n")
    print(clValid::optimalScores(estab))
    estabilidad_resumen <- clValid::optimalScores(estab)
  }, error = function(e) {
    cat("Estabilidad Bootstrap con error:", conditionMessage(e), "\n")
  })

  # -----------------------------
  # Validación sustantiva: HHI y prop_votacion
  # -----------------------------

  df_hhi <- concentracion_apellidos |>
    inner_join(km_df, by = "primer_apellido") |>
    filter(!is.na(hhi), !is.na(cluster))

  kw_hhi_p <- NA_real_

  if (nrow(df_hhi) >= 6 && n_distinct(df_hhi$cluster) >= 2) {
    kw_hhi <- kruskal.test(hhi ~ factor(cluster), data = df_hhi)
    kw_hhi_p <- kw_hhi$p.value
    cat("Kruskal-Wallis HHI p:", round(kw_hhi_p, 6), "\n")

    if (n_distinct(df_hhi$cluster) > 2 && kw_hhi_p < 0.05) {
      suppressMessages(
        dunn.test::dunn.test(
          df_hhi$hhi,
          factor(df_hhi$cluster),
          method = "bonferroni",
          altp = TRUE
        )
      )
    }
  }

  df_prop <- datos_region |>
    group_by(primer_apellido) |>
    summarise(prop_media = mean(prop_votacion, na.rm = TRUE), .groups = "drop") |>
    inner_join(km_df, by = "primer_apellido") |>
    filter(!is.na(prop_media), !is.na(cluster))

  kw_prop_p <- NA_real_

  if (nrow(df_prop) >= 6 && n_distinct(df_prop$cluster) >= 2) {
    kw_prop <- kruskal.test(prop_media ~ factor(cluster), data = df_prop)
    kw_prop_p <- kw_prop$p.value
    cat("Kruskal-Wallis prop_votacion p:", round(kw_prop_p, 6), "\n")

    if (n_distinct(df_prop$cluster) > 2 && kw_prop_p < 0.05) {
      suppressMessages(
        dunn.test::dunn.test(
          df_prop$prop_media,
          factor(df_prop$cluster),
          method = "bonferroni",
          altp = TRUE
        )
      )
    }
  }

  # -----------------------------
  # Tablas consolidadas
  # -----------------------------

  tabla_validacion <- bind_rows(
    tabla_validacion,
    tibble(
      region = nom_region,
      titulo = titulo,
      n_apellidos = nrow(mat),
      n_municipios_variables = ncol(mat),
      n_comp_80_varianza = pca_obj$n_comp_80,
      n_comp_paralelo = n_comp_paralelo,
      n_comp_usados = n_comp_usados,
      k_recomendado_auto = k_recomendado_auto,
      k_final = k_final,
      k_gap_1se = k_gap_1se,
      k_gap_global = k_gap_global,
      k_nbclust = k_nbclust,
      kmo = kmo_val,
      kmo_categoria = kmo_cat,
      bartlett_p = round(bartlett_p, 6),
      calinski_harabasz = ch_val,
      davies_bouldin = db_val,
      dunn = dunn_val,
      silueta_promedio = sil_val,
      min_cluster = min(tamanos_cluster$n_apellidos_cluster),
      max_cluster = max(tamanos_cluster$n_apellidos_cluster),
      kw_hhi_p = round(kw_hhi_p, 6),
      kw_prop_p = round(kw_prop_p, 6),
      interpretacion = clasificar_fortaleza_validacion(
        kmo = kmo_val,
        k_gap_1se = k_gap_1se,
        kw_hhi_p = kw_hhi_p,
        kw_prop_p = kw_prop_p,
        min_cluster = min(tamanos_cluster$n_apellidos_cluster)
      )
    )
  )

  tabla_comparacion_k <- bind_rows(tabla_comparacion_k, tabla_k)

  apellidos_clusters_regionales <- bind_rows(
    apellidos_clusters_regionales,
    km_df |>
      transmute(
        region = nom_region,
        titulo = titulo,
        cluster,
        tipo_cluster,
        n_apellidos_cluster,
        primer_apellido
      )
  )

  perfil_cluster <- datos_region |>
    inner_join(km_df, by = "primer_apellido") |>
    group_by(cluster, tipo_cluster, n_apellidos_cluster) |>
    summarise(
      prop_votacion_promedio = mean(prop_votacion, na.rm = TRUE),
      prop_votacion_mediana = median(prop_votacion, na.rm = TRUE),
      n_apellidos = n_distinct(primer_apellido),
      n_municipios = n_distinct(cod_mpio),
      n_dptos = n_distinct(cod_dpto),
      .groups = "drop"
    ) |>
    mutate(region = nom_region, titulo = titulo, .before = 1)

  perfil_clusters_regionales <- bind_rows(perfil_clusters_regionales, perfil_cluster)

  resultados_regionales[[nom_region]] <- list(
    config = cfg,
    datos_region = datos_region,
    mat = mat,
    mat_scaled = mat_scaled,
    pca = pca_obj$pca,
    scores = scores,
    n_comp_usados = n_comp_usados,
    tabla_paralelo = resultado_paralelo$tabla,
    tabla_gap = tabla_gap,
    tabla_k = tabla_k,
    km_obj = km_obj,
    km_df = km_df,
    tamanos_cluster = tamanos_cluster,
    perfil_cluster = perfil_cluster
  )
}


# Bloque de paneles de validación trasladado a 05_descriptive; usa los objetos guardados por este modelo.

# ------------------------------------------------------------
# >>> CRISP-DM | FASE 5 — EVALUATION  (Tesis Cap. 5, §5.3)
# ------------------------------------------------------------
# ============================================================
# 12. TABLAS FINALES DEL MODELO
# ============================================================
# Estas tablas son los principales objetos para revisar antes de interpretar los
# mapas o las gráficas. Si algo se ve raro aquí, no conviene pasar directamente a
# la interpretación política.
# ============================================================

imprimir_titulo("9. TABLAS FINALES DE VALIDACIÓN")

print(tabla_validacion, n = Inf)
print(tabla_comparacion_k, n = Inf)
print(perfil_clusters_regionales, n = Inf)

# Tabla compacta de apellidos por región y clúster.
tabla_apellidos_clusters <- apellidos_clusters_regionales |>
  arrange(region, cluster, primer_apellido) |>
  group_by(region, titulo, cluster, tipo_cluster, n_apellidos_cluster) |>
  summarise(
    apellidos = paste(primer_apellido, collapse = ", "),
    .groups = "drop"
  )

print(tabla_apellidos_clusters, n = Inf)


# ------------------------------------------------------------
# >>> CRISP-DM | FASE 5 — EVALUATION  (Tesis Cap. 5, §5.4)
#     Nota: insumo directo para el Cap. 6 (cruce multi-cargo)
# ------------------------------------------------------------
# ============================================================
# 12.1. IMPRESIÓN DETALLADA DE APELLIDOS POR REGIÓN Y CLÚSTER
# ============================================================
# Esta sección imprime en consola todos los apellidos asignados a cada clúster.
# Debe ejecutarse después de haber creado `apellidos_clusters_regionales`,
# es decir, después del loop de modelos y validación regional.
#
# La salida se organiza así:
#   REGIÓN
#     └── Clúster
#           └── número de apellidos
#           └── tipo de clúster
#           └── listado completo de apellidos
# ============================================================

imprimir_titulo("9.1. APELLIDOS POR REGIÓN Y CLÚSTER")

# Tabla compacta, una fila por región × clúster
tabla_apellidos_clusters_detallada <- apellidos_clusters_regionales |>
  arrange(region, cluster, primer_apellido) |>
  group_by(region, titulo, cluster, tipo_cluster, n_apellidos_cluster) |>
  summarise(
    apellidos = paste(primer_apellido, collapse = ", "),
    .groups = "drop"
  ) |>
  arrange(region, cluster)

# Imprime la tabla compacta completa
print(tabla_apellidos_clusters_detallada, n = Inf)

# Impresión narrativa y legible por bloques
regiones_ordenadas <- tabla_apellidos_clusters_detallada |>
  distinct(region, titulo) |>
  arrange(region)

for (i in seq_len(nrow(regiones_ordenadas))) {

  region_i <- regiones_ordenadas$region[i]
  titulo_i <- regiones_ordenadas$titulo[i]

  cat("\n\n")
  cat("╔═══════════════════════════════════════════════════════╗\n")
  cat("║  REGIÓN:", toupper(titulo_i), "\n")
  cat("╚═══════════════════════════════════════════════════════╝\n")

  tabla_region_i <- tabla_apellidos_clusters_detallada |>
    filter(region == region_i) |>
    arrange(cluster)

  for (j in seq_len(nrow(tabla_region_i))) {

    cat("\n")
    cat("── Clúster", tabla_region_i$cluster[j],
        "[n =", tabla_region_i$n_apellidos_cluster[j], "]",
        "—", tabla_region_i$tipo_cluster[j], "──\n")

    # strwrap evita que la consola imprima una línea infinita.
    # No elimina apellidos; solo parte el texto en varias líneas.
    apellidos_j <- strwrap(tabla_region_i$apellidos[j], width = 120)
    writeLines(apellidos_j)
  }
}

# Lista de consulta rápida desde el ambiente de R.
# Ejemplo de uso:
#   lista_apellidos_clusters |> filter(region == "caribe", cluster == 1)
lista_apellidos_clusters <- apellidos_clusters_regionales |>
  arrange(region, cluster, primer_apellido) |>
  group_by(region, titulo, cluster, tipo_cluster) |>
  summarise(
    n_apellidos = n(),
    apellidos = list(primer_apellido),
    .groups = "drop"
  ) |>
  arrange(region, cluster)

print(lista_apellidos_clusters, n = Inf)


# Bloque trasladado a 05_descriptive/scr/01_analisis_territorial_final_depurado.R (ver log/00_bloques_descriptivos.csv).
# ------------------------------------------------------------
# >>> CRISP-DM | DOCUMENTACIÓN TÉCNICA (no corresponde a una fase CRISP-DM específica)
# ------------------------------------------------------------
# ============================================================
# 16. LECTURA FINAL AUTOMÁTICA
# ============================================================
# Esta salida ayuda a no sobreinterpretar resultados. Las regiones con clústeres
# muy pequeños o Gap k = 1 deben tratarse como exploratorias o como detección de
# apellidos atípicos, no como bloques políticos plenamente consolidados.
# ============================================================

imprimir_titulo("12. LECTURA FINAL PARA INTERPRETACIÓN")

tabla_lectura <- tabla_validacion |>
  transmute(
    region,
    titulo,
    k_final,
    n_apellidos,
    n_comp_usados,
    kmo,
    k_gap_1se,
    k_nbclust,
    silueta_promedio,
    davies_bouldin,
    min_cluster,
    kw_hhi_p,
    kw_prop_p,
    interpretacion
  ) |>
  arrange(region)

print(tabla_lectura, n = Inf)

cat("\nGuía de interpretación:\n")
cat("1. KMO >= 0.60 respalda el uso del PCA.\n")
cat("2. Bartlett p < 0.05 indica que hay correlación global suficiente para PCA.\n")
cat("3. Si Gap sugiere k = 1, la estructura de clústeres debe tratarse con cautela.\n")
cat("4. Silueta > 0.70 indica separación interna fuerte, pero no garantiza sentido político.\n")
cat("5. Clústeres con menos de 3 apellidos se deben leer como atípicos/outliers.\n")
cat("6. Kruskal-Wallis p < 0.05 en HHI o prop_votacion aporta evidencia sustantiva.\n")
cat("7. La interpretación política más fuerte debe combinar validación estadística + tamaño de clúster + nombres de apellidos + mapa.\n")
# ------------------------------------------------------------
# >>> EXPORTACIÓN FINAL DE TABLAS (inserción añadida, no cambia resultados)
#     Guarda en 03_model/output/01_analisis_territorial_final_depurado/tablas/ todas las tablas y listados de apellidos
#     que este script ya calculó a lo largo de la ejecución.
# ------------------------------------------------------------
if (guardar_resultados) cat("\nGuardando tablas de Territorial en:", normalizePath(carpeta_tablas, mustWork = FALSE), "\n")

# Bloque trasladado a 05_descriptive/scr/01_analisis_territorial_final_depurado.R (ver log/00_bloques_descriptivos.csv).
if (exists("ganadores_final")) guardar_tabla(ganadores_final, "00_ganadores_final_territorial")
if (exists("concentracion_apellidos")) guardar_tabla(concentracion_apellidos, "01_concentracion_hhi_territorial")
if (exists("tabla_cobertura_cargo")) guardar_tabla(tabla_cobertura_cargo, "02_cobertura_por_cargo")
if (exists("tabla_cobertura_periodo")) guardar_tabla(tabla_cobertura_periodo, "03_cobertura_por_periodo")
if (exists("tabla_ganadores_cargo")) guardar_tabla(tabla_ganadores_cargo, "04_ganadores_por_cargo")
if (exists("tabla_ganadores_periodo")) guardar_tabla(tabla_ganadores_periodo, "05_ganadores_por_periodo")
if (exists("tabla_repeticion_ganadores")) guardar_tabla(tabla_repeticion_ganadores, "06_repeticion_ganadores")
if (exists("resumen_cargos_antes")) guardar_tabla(resumen_cargos_antes, "07_resumen_cargos_antes_filtro")
if (exists("resumen_cargos_multicargo")) guardar_tabla(resumen_cargos_multicargo, "08_resumen_cargos_multicargo")
if (exists("apellidos_excluidos_hhi")) guardar_tabla(apellidos_excluidos_hhi, "09_apellidos_excluidos_hhi_territorial")
if (exists("tabla_excluidos_por_region")) guardar_tabla(tabla_excluidos_por_region, "10_excluidos_por_region_territorial")
if (exists("tabla_excluidos_por_periodo")) guardar_tabla(tabla_excluidos_por_periodo, "11_excluidos_por_periodo_territorial")
if (exists("tabla_comparacion_incluidos_excluidos")) guardar_tabla(tabla_comparacion_incluidos_excluidos, "12_comparacion_incluidos_excluidos_territorial")
if (exists("ganadores_matriz_regional")) guardar_tabla(ganadores_matriz_regional, "13_ganadores_matriz_regional")
if (exists("tabla_multicargo_region_cargos")) guardar_tabla(tabla_multicargo_region_cargos, "14_multicargo_region_cargos")
if (exists("tabla_multicargo_region_periodo")) guardar_tabla(tabla_multicargo_region_periodo, "15_multicargo_region_periodo")
if (exists("tabla_validacion")) guardar_tabla(tabla_validacion, "16_tabla_validacion_territorial")
if (exists("tabla_comparacion_k")) guardar_tabla(tabla_comparacion_k, "17_comparacion_k_final_territorial")
if (exists("perfil_clusters_regionales")) guardar_tabla(perfil_clusters_regionales, "18_perfil_clusters_regionales")
if (exists("tabla_apellidos_clusters")) guardar_tabla(tabla_apellidos_clusters, "19_apellidos_por_cluster_territorial")
if (exists("tabla_apellidos_clusters_detallada")) guardar_tabla(tabla_apellidos_clusters_detallada, "20_apellidos_por_cluster_detallada")
if (exists("lista_apellidos_clusters")) guardar_tabla(lista_apellidos_clusters, "21_listado_apellidos_clusters_territorial")
# Bloque trasladado a 05_descriptive/scr/01_analisis_territorial_final_depurado.R (ver log/00_bloques_descriptivos.csv).
if (exists("tabla_lectura")) guardar_tabla(tabla_lectura, "23_lectura_final_territorial")
if (guardar_resultados) cat("Listo. Revisa las tablas y objetos del modelo en 03_model/output/01_analisis_territorial_final_depurado/. Las gráficas se generan en 05_descriptive.\n")

# Bloque trasladado a 05_descriptive/scr/01_analisis_territorial_final_depurado.R (ver log/00_bloques_descriptivos.csv).
# Objetos calculados por este análisis para sus bloques descriptivos originales.
# La etapa 05 los carga sin volver a estimar PCA ni k-means.
dir.create("03_model/output/01_analisis_territorial_final_depurado", recursive = TRUE, showWarnings = FALSE)
ganadores_multicargo_traza <- ganadores_final |>
  dplyr::filter(primer_apellido %in% apellidos_multicargo$primer_apellido)
ganadores_hhi_traza <- ganadores_multicargo_traza |>
  dplyr::filter(primer_apellido %in% apellidos_analisis$primer_apellido)
trazabilidad_territorial <- data.table::data.table(
  tipo_cargo="territorial", ano=NA_integer_,
  filas_entrada=c(nrow(base_total), nrow(ganadores_final), nrow(ganadores_multicargo_traza), dplyr::n_distinct(ganadores_matriz_regional$primer_apellido)),
  registros_origen_entrada=c(sum(base_total$n_origen, na.rm=TRUE), nrow(ganadores_final), nrow(ganadores_multicargo_traza), dplyr::n_distinct(ganadores_matriz_regional$primer_apellido)),
  votos_entrada=c(sum(base_total$votos, na.rm=TRUE), sum(ganadores_final$votos, na.rm=TRUE), sum(ganadores_multicargo_traza$votos, na.rm=TRUE), NA_real_),
  filas_salida=c(nrow(ganadores_final), nrow(ganadores_multicargo_traza), nrow(ganadores_hhi_traza), dplyr::n_distinct(apellidos_clusters_regionales$primer_apellido)),
  registros_origen_salida=c(nrow(ganadores_final), nrow(ganadores_multicargo_traza), nrow(ganadores_hhi_traza), dplyr::n_distinct(apellidos_clusters_regionales$primer_apellido)),
  votos_salida=c(sum(ganadores_final$votos, na.rm=TRUE), sum(ganadores_multicargo_traza$votos, na.rm=TRUE), sum(ganadores_hhi_traza$votos, na.rm=TRUE), NA_real_),
  paso=c("territorial_ganadores", "territorial_multicargo", "territorial_hhi", "territorial_cluster"),
  motivo=c("Selección de ganadores según la regla original de cada cargo", "Apellidos ganadores en más de un tipo de cargo", "Concentración territorial HHI mínima usada por el modelo", "Asignación de clúster a todos los apellidos que entran a la matriz"),
  naturaleza=c("filtro", "filtro", "filtro", "asignacion")
)
trazabilidad_territorial[, `:=`(diferencia_filas=filas_entrada-filas_salida, script="01_analisis_territorial_final_depurado", etapa="03_model")]
data.table::fwrite(trazabilidad_territorial, "03_model/output/01_analisis_territorial_final_depurado/trazabilidad.csv", bom=TRUE)
save(
  guardar_resultados, hhi_minimo, semilla_modelos, resultados_regionales, config_regiones,
  perfil_clusters_regionales, ganadores_matriz_regional, ganadores_final, ganadores_con_mpio, concentracion_apellidos,
  apellidos_multicargo, apellidos_analisis, resumen_cargos_multicargo, tabla_repeticion_ganadores,
  niveles_periodo, catalogo_dptos, base_total, apellidos_clusters_regionales,
  file = "03_model/output/01_analisis_territorial_final_depurado/objetos_descriptivos.RData"
)

if (guardar_resultados) sink()


# ============================================================
# FIN DEL SCRIPT
# ============================================================
