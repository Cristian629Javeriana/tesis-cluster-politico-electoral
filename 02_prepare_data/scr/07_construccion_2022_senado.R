rm(list=ls())
source("00_packages.R")
dir.create("02_prepare_data/output/07_construccion_2022_senado", recursive = TRUE, showWarnings = FALSE)

# =========================================================
# 0. FUNCIONES AUXILIARES
# =========================================================

# Decodificación ligera para bases grandes
to_utf8_light <- function(x) {
  enc2utf8(as.character(x))
}

# Decodificación más robusta para subconjuntos pequeños
fix_to_utf8 <- function(x) {
  x <- as.character(x)
  na_idx <- is.na(x)

  cand0 <- x
  cand1 <- suppressWarnings(iconv(x, from = "",       to = "UTF-8", sub = ""))
  cand2 <- suppressWarnings(iconv(x, from = "latin1", to = "UTF-8", sub = ""))
  cand3 <- suppressWarnings(iconv(x, from = "CP1252", to = "UTF-8", sub = ""))

  score_text <- function(z) {
    if (is.na(z) || z == "") return(-Inf)

    bad <- gregexpr("Ã|Â|�|ð|Ð", z, perl = TRUE)[[1]]
    n_bad <- if (identical(bad, -1L)) 0L else length(bad)

    n_ok <- nchar(gsub("[^A-Za-zÁÉÍÓÚáéíóúÑñÜü0-9[:space:]'\".,;:()/-]", "", z))
    n_ok - 100 * n_bad
  }

  out <- character(length(x))

  for (i in seq_along(x)) {
    candidatos <- c(cand0[i], cand1[i], cand2[i], cand3[i])
    candidatos <- unique(candidatos[!is.na(candidatos)])

    if (length(candidatos) == 0) {
      out[i] <- NA_character_
    } else {
      scores <- vapply(candidatos, score_text, numeric(1))
      out[i] <- candidatos[which.max(scores)][1]
    }
  }

  out <- enc2utf8(out)
  out <- gsub("\\s+", " ", out)
  out <- trimws(out)
  out[na_idx] <- NA_character_

  out
}

# Texto final para salida:
# deja texto válido y translitera Ñ -> N, Á -> A, etc.
text_final <- function(x) {
  x <- fix_to_utf8(x)
  y <- suppressWarnings(iconv(x, from = "UTF-8", to = "ASCII//TRANSLIT", sub = ""))
  usar_y <- !is.na(y) & y != ""
  x[usar_y] <- y[usar_y]
  x <- gsub("\\s+", " ", x)
  x <- trimws(x)
  x
}

normalizar_txt <- function(x) {
  x <- text_final(x)
  x <- toupper(x)
  x <- gsub('"', " ", x, fixed = TRUE)
  x <- gsub("\\(.*?\\)", " ", x)
  x <- gsub("[^A-Z0-9 ]", " ", x)
  x <- gsub("\\s+", " ", x)
  x <- trimws(x)
  x
}

normalizar_partido <- function(x) {
  x <- normalizar_txt(x)

  x <- gsub("\\bPARTIDO DE LA UNION POR LA GENTE PARTIDO DE LA U\\b", "PARTIDO DE LA U", x)
  x <- gsub("\\bPARTIDO DE LA UNION POR LA GENTE\\b", "PARTIDO DE LA U", x)
  x <- gsub("\\bCOALICION ALIANZA VERDE Y CENTRO ESPERANZA\\b", "COALICION ALIANZA VERDE Y CENTRO ESPERANZA", x)
  x <- gsub("\\bCOALICION MIRA COLOMBIA JUSTA LIBRES\\b", "COALICION MIRA COLOMBIA JUSTA LIBRES", x)
  x <- gsub("\\bFUERZA CIUDADANA LA FUERZA DEL CAMBIO\\b", "FUERZA CIUDADANA", x)
  x <- gsub("\\s+", " ", x)
  x <- trimws(x)

  x
}

tokens_txt <- function(x) {
  x <- strsplit(x, " ", fixed = TRUE)[[1]]
  x <- x[x != ""]
  unique(x)
}

sim_jaccard <- function(a, b) {
  ta <- tokens_txt(a)
  tb <- tokens_txt(b)

  if (length(ta) == 0 && length(tb) == 0) return(1)
  if (length(ta) == 0 || length(tb) == 0) return(0)

  inter <- length(intersect(ta, tb))
  uni   <- length(union(ta, tb))

  inter / uni
}

guess_col <- function(nms, patrones) {
  for (pat in patrones) {
    hit <- grep(pat, nms, ignore.case = TRUE, value = TRUE)
    if (length(hit) > 0) return(hit[1])
  }
  NA_character_
}

particulas <- c(
  "DE", "DEL", "LA", "LAS", "LOS", "SAN", "SANTA",
  "VAN", "VON", "DA", "DO", "DOS", "DI", "MC", "MAC"
)

extraer_compuesto_desde_derecha <- function(tokens) {
  n <- length(tokens)

  if (n == 0) {
    return(list(comp = NA_character_, start = NA_integer_))
  }

  start <- n
  while (start > 1 && tokens[start - 1] %in% particulas) {
    start <- start - 1
  }

  list(
    comp  = paste(tokens[start:n], collapse = " "),
    start = start
  )
}

separar_nombre <- function(x) {
  x <- text_final(x)

  if (is.na(x) || x == "") {
    return(list(
      primer_apellido_compuesto  = NA_character_,
      primer_apellido            = NA_character_,
      segundo_apellido_compuesto = NA_character_,
      segundo_apellido           = NA_character_,
      nombres                    = NA_character_
    ))
  }

  tokens <- unlist(strsplit(x, " ", fixed = TRUE), use.names = FALSE)
  tokens <- tokens[tokens != ""]

  if (length(tokens) == 1) {
    return(list(
      primer_apellido_compuesto  = NA_character_,
      primer_apellido            = NA_character_,
      segundo_apellido_compuesto = NA_character_,
      segundo_apellido           = NA_character_,
      nombres                    = tokens[1]
    ))
  }

  if (length(tokens) == 2) {
    return(list(
      primer_apellido_compuesto  = tokens[2],
      primer_apellido            = tokens[2],
      segundo_apellido_compuesto = NA_character_,
      segundo_apellido           = NA_character_,
      nombres                    = tokens[1]
    ))
  }

  seg <- extraer_compuesto_desde_derecha(tokens)
  tokens_rest <- tokens[1:(seg$start - 1)]

  if (length(tokens_rest) == 0) {
    return(list(
      primer_apellido_compuesto  = NA_character_,
      primer_apellido            = NA_character_,
      segundo_apellido_compuesto = seg$comp,
      segundo_apellido           = tail(unlist(strsplit(seg$comp, " ", fixed = TRUE)), 1),
      nombres                    = NA_character_
    ))
  }

  pri <- extraer_compuesto_desde_derecha(tokens_rest)
  tokens_nom <- if (pri$start > 1) tokens_rest[1:(pri$start - 1)] else character(0)

  list(
    primer_apellido_compuesto  = pri$comp,
    primer_apellido            = tail(unlist(strsplit(pri$comp, " ", fixed = TRUE)), 1),
    segundo_apellido_compuesto = seg$comp,
    segundo_apellido           = tail(unlist(strsplit(seg$comp, " ", fixed = TRUE)), 1),
    nombres                    = if (length(tokens_nom) == 0) NA_character_ else paste(tokens_nom, collapse = " ")
  )
}

asignar_dhondt <- function(tabla_votos, n_curules = 100L) {
  dt <- copy(tabla_votos)
  dt <- dt[!is.na(votos_lista) & votos_lista > 0]

  if (nrow(dt) == 0) {
    return(
      data.table(
        PAR = integer(),
        PARNOMBRE = character(),
        curules_lista = integer()
      )
    )
  }

  cocientes <- dt[
    ,
    {
      divisores <- seq_len(n_curules)
      data.table(
        divisor   = divisores,
        cociente  = votos_lista / divisores,
        votos_ref = votos_lista
      )
    },
    by = .(PAR, PARNOMBRE)
  ]

  setorder(cocientes, -cociente, -votos_ref, PAR)

  top_cocientes <- cocientes[1:min(n_curules, nrow(cocientes))]

  curules_lista <- top_cocientes[
    ,
    .(curules_lista = .N),
    by = .(PAR, PARNOMBRE)
  ]

  curules_lista
}

# =========================================================
# 1. CARGAR BASES
# =========================================================

MMV_NACIONAL <- fread(
  "01_import_data/input/mmv_2022/MMV_NACIONAL.csv",
  encoding = "Latin-1"
)

llave_mpio <- fread(
  "01_import_data/input/catalogos/LLave municipal registraduria Dane.csv",
  encoding = "Latin-1"
)

camara_ref <- as.data.table(
  rio::import("02_prepare_data/output/05_camara/05_camara.rds")
)

senado_ref <- as.data.table(
  rio::import("02_prepare_data/output/04_senado/04_senado.rds")
)

# =========================================================
# 2. NORMALIZACION LIGERA AL INICIO
#    No usar fix_to_utf8 sobre toda MMV_NACIONAL
# =========================================================

cols_texto_mmv_usar <- intersect(
  c("DEPNOMBRE", "MUNNOMBRE", "CORNOMBRE", "CIRNOMBRE", "PARNOMBRE", "CANNOMBRE"),
  names(MMV_NACIONAL)
)

for (j in cols_texto_mmv_usar) {
  MMV_NACIONAL[, (j) := to_utf8_light(get(j))]
}

for (j in names(llave_mpio)[sapply(llave_mpio, is.character)]) {
  llave_mpio[, (j) := to_utf8_light(get(j))]
}

for (j in names(camara_ref)[sapply(camara_ref, is.character)]) {
  camara_ref[, (j) := to_utf8_light(get(j))]
}

for (j in names(senado_ref)[sapply(senado_ref, is.character)]) {
  senado_ref[, (j) := to_utf8_light(get(j))]
}

# =========================================================
# 3. OMITIR CONSULADOS
# =========================================================

MMV_NACIONAL <- MMV_NACIONAL[DEP != 88]

# =========================================================
# 4. CREAR LLAVE REGISTRADURIA
# =========================================================

MMV_NACIONAL[
  ,
  llave_reg := sprintf("%02d%03d", as.integer(DEP), as.integer(MUN))
]

# =========================================================
# 5. AGREGAR MMV A NIVEL MUNICIPIO
# =========================================================

mmv_municipio <- MMV_NACIONAL[
  ,
  .(VOTOS = sum(VOTOS, na.rm = TRUE)),
  by = .(
    llave_reg,
    DEP, DEPNOMBRE,
    MUN, MUNNOMBRE,
    CORCODIGO, CORNOMBRE,
    CIR, CIRNOMBRE,
    PAR, PARNOMBRE,
    CAN, CANNOMBRE
  )
]

# =========================================================
# 6. PREPARAR TABLA DE LLAVES
# =========================================================

llave_mpio_limpia <- copy(llave_mpio)
# Corrección contrastada con la cartografía entregada: Tolú 70820; Toluviejo 70823.
llave_mpio_limpia[as.integer(divipole.1) == 28300L, Cod_municipio := 70820L]

llave_mpio_limpia <- llave_mpio_limpia[
  !is.na(divipole.1) & !is.na(Cod_municipio)
]

llave_mpio_limpia[
  ,
  llave_reg := sprintf("%05d", as.integer(divipole.1))
]

llave_mpio_limpia <- unique(
  llave_mpio_limpia[
    ,
    .(
      llave_reg,
      cod_mpio_dane = as.integer(Cod_municipio),
      departamento,
      municipio
    )
  ],
  by = "llave_reg"
)

# =========================================================
# 7. CRUCE PRINCIPAL CON LA LLAVE
# =========================================================

mmv_municipio <- merge(
  mmv_municipio,
  llave_mpio_limpia,
  by = "llave_reg",
  all.x = TRUE,
  sort = FALSE
)

mmv_municipio[
  ,
  `:=`(
    cod_mpio = as.integer(cod_mpio_dane),
    cod_dpto = as.integer(floor(cod_mpio_dane / 1000))
  )
]

# =========================================================
# 8. IMPUTACION MANUAL DE FALTANTES
# =========================================================

equiv_manual <- data.table(
  llave_reg = c(
    "01058","01112","01168","01223","01235","01256","01300",
    "05009","05065",
    "12625",
    "13020","13034",
    "15198","15304",
    "17016","17017","17060",
    "19025","19047",
    "21012",
    "23034",
    "27071",
    "28030","28190","28260","28320",
    "29016","29076",
    "50070","50083","50087",
    "52015","52060",
    "60019",
    "64018",
    "68010","68013"
  ),
  cod_mpio_imputado = c(
    5101, 5237, 5585, 5647, 5664, 5697, 5893,
    13062, 13600,
    20443,
    23350, 23586,
    25530, 25843,
    27245, 27135, 27810,
    41797, 41378,
    47058,
    52224,
    68235,
    70204, 70702, 70742, 70823,
    73055, 73443,
    94343, 94888, 94887,
    50223, 50689,
    91460,
    86757,
    97777, 97511
  ),
  departamento_oficial = c(
    "ANTIOQUIA","ANTIOQUIA","ANTIOQUIA","ANTIOQUIA","ANTIOQUIA","ANTIOQUIA","ANTIOQUIA",
    "BOLIVAR","BOLIVAR",
    "CESAR",
    "CORDOBA","CORDOBA",
    "CUNDINAMARCA","CUNDINAMARCA",
    "CHOCO","CHOCO","CHOCO",
    "HUILA","HUILA",
    "MAGDALENA",
    "NARINO",
    "SANTANDER",
    "SUCRE","SUCRE","SUCRE","SUCRE",
    "TOLIMA","TOLIMA",
    "GUAINIA","GUAINIA","GUAINIA",
    "META","META",
    "AMAZONAS",
    "PUTUMAYO",
    "VAUPES","VAUPES"
  ),
  municipio_oficial = c(
    "CIUDAD BOLIVAR",
    "DONMATIAS",
    "PUERTO NARE",
    "SAN ANDRES DE CUERQUIA",
    "SAN PEDRO DE LOS MILAGROS",
    "EL SANTUARIO",
    "YONDO",
    "ARROYOHONDO",
    "RIO VIEJO",
    "MANAURE BALCON DEL CESAR",
    "LA APARTADA",
    "PURISIMA DE LA CONCEPCION",
    "PARATEBUENO",
    "VILLA DE SAN DIEGO DE UBATE",
    "EL CARMEN DE ATRATO",
    "EL CANTON DEL SAN PABLO",
    "UNION PANAMERICANA",
    "TESALIA",
    "LA ARGENTINA",
    "ARIGUANI",
    "CUASPUD CARLOSAMA",
    "EL CARMEN DE CHUCURI",
    "COLOSO",
    "SAN JUAN DE BETULIA",
    "SAN LUIS DE SINCE",
    "SAN JOSE DE TOLUVIEJO",
    "ARMERO",
    "SAN SEBASTIAN DE MARIQUITA",
    "BARRANCOMINAS",
    "MORICHAL",
    "PANA PANA",
    "CUBARRAL",
    "SAN MARTIN",
    "MIRITI PARANA",
    "SAN MIGUEL",
    "PAPUNAHUA",
    "PACOA"
  )
)

mmv_municipio <- merge(
  mmv_municipio,
  equiv_manual,
  by = "llave_reg",
  all.x = TRUE,
  sort = FALSE
)

mmv_municipio[
  is.na(cod_mpio) & !is.na(cod_mpio_imputado),
  `:=`(
    cod_mpio = as.integer(cod_mpio_imputado),
    cod_dpto = as.integer(floor(cod_mpio_imputado / 1000)),
    cod_mpio_dane = as.integer(cod_mpio_imputado),
    departamento = departamento_oficial,
    municipio = municipio_oficial
  )
]

mmv_municipio[
  ,
  imputado_manual := !is.na(cod_mpio_imputado)
]

# =========================================================
# 9. VALIDACION MUNICIPIO
# =========================================================

validacion_final <- mmv_municipio[
  ,
  .(
    total_filas = .N,
    sin_cod_dane = sum(is.na(cod_mpio)),
    con_cod_dane = sum(!is.na(cod_mpio)),
    filas_imputadas_manual = sum(imputado_manual, na.rm = TRUE)
  )
]

print(validacion_final)

no_match_final <- unique(
  mmv_municipio[
    is.na(cod_mpio),
    .(llave_reg, DEP, DEPNOMBRE, MUN, MUNNOMBRE)
  ]
)

print(no_match_final)

# =========================================================
# 10. CREAR BASES DE TRABAJO
# =========================================================

mmv_senado <- mmv_municipio[
  CORCODIGO == 1 & CIRNOMBRE == "NACIONAL"
]

mmv_camara <- mmv_municipio[
  CORCODIGO == 2 & CIRNOMBRE == "TERRITORIAL"
]

# =========================================================
# 11. CURULES PARA SENADO NACIONAL
# =========================================================

senado_base <- copy(mmv_senado)
senado_base[, id_fila := .I]

if ("curules" %in% names(senado_base)) {
  senado_base[, curules := NULL]
}

senado_listas <- senado_base[
  ,
  .(votos_lista = sum(VOTOS, na.rm = TRUE)),
  by = .(PAR, PARNOMBRE)
]

senado_listas[
  ,
  es_blanco := PAR == 996L | grepl("BLANCO", PARNOMBRE, ignore.case = TRUE)
]

senado_listas[
  ,
  es_nulo := PAR == 997L | grepl("NUL", PARNOMBRE, ignore.case = TRUE)
]

senado_listas[
  ,
  es_no_marcado := PAR == 998L | grepl("NO MARCAD", PARNOMBRE, ignore.case = TRUE)
]

votos_validos_umbral <- senado_listas[
  es_nulo == FALSE & es_no_marcado == FALSE,
  sum(votos_lista, na.rm = TRUE)
]

umbral_senado <- votos_validos_umbral * 0.03

senado_listas_habilitadas <- senado_listas[
  votos_lista >= umbral_senado &
    es_blanco == FALSE &
    es_nulo == FALSE &
    es_no_marcado == FALSE
]

senado_curules_lista <- asignar_dhondt(
  tabla_votos = senado_listas_habilitadas[, .(PAR, PARNOMBRE, votos_lista)],
  n_curules   = 100L
)

senado_curules_lista <- merge(
  senado_listas[, .(PAR, PARNOMBRE)],
  senado_curules_lista,
  by = c("PAR", "PARNOMBRE"),
  all.x = TRUE,
  sort = FALSE
)

senado_curules_lista[is.na(curules_lista), curules_lista := 0L]

senado_tipo_lista <- senado_base[
  ,
  .(lista_cerrada = uniqueN(CAN[CAN > 0]) == 0L),
  by = .(PAR, PARNOMBRE)
]

senado_candidatos <- senado_base[
  CAN > 0,
  .(votos_candidato = sum(VOTOS, na.rm = TRUE)),
  by = .(PAR, PARNOMBRE, CAN, CANNOMBRE)
]

senado_candidatos <- merge(
  senado_candidatos,
  senado_curules_lista,
  by = c("PAR", "PARNOMBRE"),
  all.x = TRUE,
  sort = FALSE
)

senado_candidatos[is.na(curules_lista), curules_lista := 0L]

setorder(senado_candidatos, PAR, -votos_candidato, CAN)

senado_candidatos[
  ,
  ranking_candidato := seq_len(.N),
  by = .(PAR, PARNOMBRE)
]

senado_candidatos[
  ,
  curules := as.integer(ranking_candidato <= curules_lista)
]

senado_fila_lista <- unique(
  senado_base[
    CAN == 0,
    .(PAR, PARNOMBRE, CAN, CANNOMBRE)
  ]
)

senado_fila_lista <- merge(
  senado_fila_lista,
  senado_curules_lista,
  by = c("PAR", "PARNOMBRE"),
  all.x = TRUE,
  sort = FALSE
)

senado_fila_lista <- merge(
  senado_fila_lista,
  senado_tipo_lista,
  by = c("PAR", "PARNOMBRE"),
  all.x = TRUE,
  sort = FALSE
)

senado_fila_lista[is.na(curules_lista), curules_lista := 0L]
senado_fila_lista[is.na(lista_cerrada), lista_cerrada := FALSE]

senado_fila_lista[
  ,
  curules := as.integer(lista_cerrada & curules_lista > 0L)
]

senado_curules_key <- rbindlist(
  list(
    senado_candidatos[, .(PAR, CAN, curules)],
    senado_fila_lista[, .(PAR, CAN, curules)]
  ),
  use.names = TRUE,
  fill = TRUE
)

senado_curules_key <- senado_curules_key[
  ,
  .(curules = max(curules, na.rm = TRUE)),
  by = .(PAR, CAN)
]

mmv_senado <- merge(
  senado_base,
  senado_curules_key,
  by = c("PAR", "CAN"),
  all.x = TRUE,
  sort = FALSE
)

mmv_senado[is.na(curules), curules := 0L]

setorder(mmv_senado, id_fila)
mmv_senado[, id_fila := NULL]

# =========================================================
# 12. CARGAR CATALOGO DE PARTIDOS
# =========================================================

sheets_partidos <- readxl::excel_sheets("01_import_data/input/catalogos/Partidos_Electorales.xlsx")

sheet_partidos <- if ("Partidos_Electorales" %in% sheets_partidos) {
  "Partidos_Electorales"
} else {
  sheets_partidos[1]
}

partidos_raw <- as.data.table(
  readxl::read_excel("01_import_data/input/catalogos/Partidos_Electorales.xlsx", sheet = sheet_partidos)
)

for (j in names(partidos_raw)[sapply(partidos_raw, function(z) is.character(z) || is.factor(z))]) {
  partidos_raw[, (j) := to_utf8_light(get(j))]
}

col_codigo <- guess_col(
  names(partidos_raw),
  c("^codigo_partido$", "^codigo$", "^cod_partido$", "codigo", "cod")
)

col_nombre <- guess_col(
  setdiff(names(partidos_raw), col_codigo),
  c("^nombre_partido$", "^nombre$", "^partido$", "nombre_partido", "nombre", "partido")
)

col_sigla <- guess_col(
  setdiff(names(partidos_raw), c(col_codigo, col_nombre)),
  c("^sigla$", "sigla", "abrevi", "inicial")
)

if (is.na(col_codigo) || is.na(col_nombre)) {
  stop("No pude identificar las columnas de codigo y nombre en Partidos_Electorales.xlsx")
}

partidos_catalogo <- copy(partidos_raw)

partidos_catalogo[
  ,
  codigo_partido_catalogo := suppressWarnings(as.integer(get(col_codigo)))
]

partidos_catalogo[
  ,
  nombre_partido_catalogo := to_utf8_light(as.character(get(col_nombre)))
]

if (!is.na(col_sigla)) {
  partidos_catalogo[
    ,
    partido_catalogo := to_utf8_light(as.character(get(col_sigla)))
  ]
} else {
  partidos_catalogo[
    ,
    partido_catalogo := to_utf8_light(as.character(get(col_nombre)))
  ]
}

partidos_catalogo[
  ,
  nombre_norm := normalizar_partido(nombre_partido_catalogo)
]

partidos_catalogo <- partidos_catalogo[
  !is.na(codigo_partido_catalogo) & !is.na(nombre_norm) & nombre_norm != ""
]

partidos_catalogo <- unique(
  partidos_catalogo[
    ,
    .(
      codigo_partido_catalogo,
      nombre_partido_catalogo,
      partido_catalogo,
      nombre_norm
    )
  ]
)

# =========================================================
# 13. MATCH DE PARTIDOS SOLO PARA LOS QUE TIENEN CURUL
# =========================================================

senado_base <- copy(mmv_senado)
senado_base[, id_fila := .I]

# Limpieza robusta solo aquí, sobre base pequeña
for (j in intersect(c("PARNOMBRE", "CANNOMBRE", "departamento", "municipio"), names(senado_base))) {
  senado_base[, (j) := text_final(get(j))]
}

partidos_con_curul <- unique(
  senado_base[
    curules == 1,
    .(PAR, PARNOMBRE)
  ]
)

partidos_con_curul[
  ,
  nombre_norm := normalizar_partido(PARNOMBRE)
]

match_partidos_curul <- partidos_con_curul[
  ,
  {
    candidatos <- partidos_catalogo

    hit_exacto <- candidatos[nombre_norm == .BY$nombre_norm]

    if (nrow(hit_exacto) >= 1) {
      .(
        codigo_partido_catalogo = hit_exacto$codigo_partido_catalogo[1],
        nombre_partido_catalogo = text_final(hit_exacto$nombre_partido_catalogo[1]),
        partido_catalogo        = text_final(hit_exacto$partido_catalogo[1]),
        metodo_match_partido    = "exacto",
        score_match_partido     = 1
      )
    } else {
      sims <- vapply(
        candidatos$nombre_norm,
        function(z) sim_jaccard(.BY$nombre_norm, z),
        numeric(1)
      )

      dists <- adist(.BY$nombre_norm, candidatos$nombre_norm)
      drel  <- as.numeric(dists) / pmax(nchar(.BY$nombre_norm), nchar(candidatos$nombre_norm), 1)

      score <- sims - drel
      idx   <- which.max(score)

      .(
        codigo_partido_catalogo = candidatos$codigo_partido_catalogo[idx],
        nombre_partido_catalogo = text_final(candidatos$nombre_partido_catalogo[idx]),
        partido_catalogo        = text_final(candidatos$partido_catalogo[idx]),
        metodo_match_partido    = "similitud",
        score_match_partido     = score[idx]
      )
    }
  },
  by = .(PAR, PARNOMBRE, nombre_norm)
]

if (match_partidos_curul[is.na(codigo_partido_catalogo), .N] > 0) {
  print(match_partidos_curul[is.na(codigo_partido_catalogo)][order(PAR)])
  stop("Hay partidos con curul sin codigo_partido.")
}

# =========================================================
# 14. PEGAR CODIGOS A TODA LA BASE POR PAR
# =========================================================

senado_base <- merge(
  senado_base,
  match_partidos_curul[
    ,
    .(
      PAR,
      codigo_partido_catalogo,
      nombre_partido_catalogo,
      partido_catalogo
    )
  ],
  by = "PAR",
  all.x = TRUE,
  sort = FALSE
)

# =========================================================
# 15. MARCAR LISTA CERRADA
# =========================================================

tipo_lista_senado <- senado_base[
  ,
  .(lista_cerrada = uniqueN(CAN[CAN > 0]) == 0L),
  by = .(PAR, PARNOMBRE)
]

senado_base <- merge(
  senado_base,
  tipo_lista_senado,
  by = c("PAR", "PARNOMBRE"),
  all.x = TRUE,
  sort = FALSE
)

senado_base[is.na(lista_cerrada), lista_cerrada := FALSE]

# =========================================================
# 16. SEPARAR NOMBRES DE CANDIDATOS
# =========================================================

nombres_sep <- rbindlist(
  lapply(senado_base$CANNOMBRE, function(z) as.data.table(separar_nombre(z))),
  fill = TRUE
)

senado_base <- cbind(senado_base, nombres_sep)

senado_base[
  CAN <= 0,
  `:=`(
    primer_apellido_compuesto  = NA_character_,
    primer_apellido            = NA_character_,
    segundo_apellido_compuesto = NA_character_,
    segundo_apellido           = NA_character_,
    nombres                    = NA_character_
  )
]

# =========================================================
# 17. CONSTRUIR SENADO_FINAL
# =========================================================

id_electoral_2022 <- {
  x <- if ("id_electoral" %in% names(senado_ref)) unique(senado_ref$id_electoral) else integer(0)
  x <- x[!is.na(x)]
  if (length(x) == 0) 219580001L else as.integer(x[1])
}

for (j in intersect(
  c("departamento", "municipio", "partido_catalogo", "nombre_partido_catalogo",
    "primer_apellido_compuesto", "primer_apellido",
    "segundo_apellido_compuesto", "segundo_apellido", "nombres", "PARNOMBRE"),
  names(senado_base)
)) {
  senado_base[, (j) := text_final(get(j))]
}

senado_final <- senado_base[
  ,
  .(
    codigo_partido             = as.integer(codigo_partido_catalogo),
    id_electoral               = as.integer(id_electoral_2022),
    tipo_eleccion              = "Senado",
    fecha_eleccion             = as.Date("2022-03-13"),
    cod_dpto                   = as.integer(cod_dpto),
    cod_mpio                   = as.integer(cod_mpio),
    nom_dpto                   = departamento,
    nom_mpio                   = municipio,
    circunscripcion            = "Nacional",
    codigo_lista               = as.integer(PAR),
    primer_apellido_compuesto  = primer_apellido_compuesto,
    primer_apellido            = primer_apellido,
    segundo_apellido_compuesto = segundo_apellido_compuesto,
    segundo_apellido           = segundo_apellido,
    nombres                    = nombres,
    votos                      = as.integer(VOTOS),
    curules                    = as.integer(curules),
    partido                    = fifelse( !is.na(partido_catalogo) & partido_catalogo != "", partido_catalogo, PARNOMBRE ),
    lista_cerrada              = as.logical(lista_cerrada),
    nombre_partido             = fifelse( !is.na(nombre_partido_catalogo) & nombre_partido_catalogo != "", nombre_partido_catalogo, PARNOMBRE ),
    tipo_cargo                 = "senado",
    id_fila                    = id_fila
  )
]

setorder(senado_final, id_fila)
senado_final[, id_fila := NULL]

setcolorder(senado_final, names(camara_ref))

# =========================================================
# 18. VERIFICACION
# =========================================================

# ¿La estructura quedó igual?
print(identical(names(senado_final), names(camara_ref)))

# Resumen general
str(senado_final)

# Curules obtenidas por partido/lista
curules_por_partido <- senado_curules_lista[
  curules_lista > 0
][order(-curules_lista, PARNOMBRE)]

print(curules_por_partido)

# Total de curules asignadas: debe dar 100
print(curules_por_partido[, sum(curules_lista)])

# Partidos con curul y su código
print(
  unique(
    senado_final[
      curules == 1,
      .(codigo_partido, nombre_partido)
    ]
  )[order(nombre_partido)]
)

# Ningún partido con curul debe quedar sin código
print(senado_final[curules == 1 & is.na(codigo_partido), .N])

# Revisión de textos problemáticos
print(
  unique(
    senado_final[
      grepl("MUNOZ|CASTANEDA|CARRENO|NARINO|PENA|NINO",
            paste(primer_apellido, segundo_apellido, nombres)),
      .(primer_apellido, segundo_apellido, nombres)
    ]
  )[1:30]
)

# Mojibake residual: idealmente 0 en todas
print(
  sapply(
    senado_final[, .(
      nom_dpto, nom_mpio,
      primer_apellido_compuesto, primer_apellido,
      segundo_apellido_compuesto, segundo_apellido,
      nombres, partido, nombre_partido
    )],
    function(z) sum(grepl("Ã|Â|\\uFFFD", z), na.rm = TRUE)
  )
)
# =========================================================
# 19. EXPORTACION
# =========================================================

saveRDS(senado_final, "02_prepare_data/output/07_construccion_2022_senado/senado2022.rds")

fwrite(
  senado_final,
  "02_prepare_data/output/07_construccion_2022_senado/senado2022.csv",
  bom = TRUE
)
