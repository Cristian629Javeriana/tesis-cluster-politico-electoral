rm(list=ls())
source("00_packages.R")
dir.create("02_prepare_data/output/08_construccion_2022_camara", recursive = TRUE, showWarnings = FALSE)

# =========================================================
# 0. FUNCIONES AUXILIARES
# =========================================================

to_utf8_light <- function(x) {
  enc2utf8(as.character(x))
}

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
  x <- gsub("\\bPARTIDO DE LA U\\b", "PARTIDO DE LA U", x)
  x <- gsub("\\bCOALICION MIRA COLOMBIA JUSTA LIBRES\\b", "COALICION MIRA COLOMBIA JUSTA LIBRES", x)
  x <- gsub("\\bFUERZA CIUDADANA LA FUERZA DEL CAMBIO\\b", "FUERZA CIUDADANA", x)
  x <- gsub("\\s+", " ", x)
  x <- trimws(x)

  x
}

normalizar_depto_key <- function(x) {
  x <- normalizar_txt(x)

  x <- gsub("^BOGOTA DC$", "BOGOTA D C", x)
  x <- gsub("^BOGOTA D C$", "BOGOTA D C", x)
  x <- gsub("^VALLE DEL CAUCA$", "VALLE", x)
  x <- gsub("^NORTE SANTANDER$", "NORTE DE SANTANDER", x)
  x <- gsub("^SAN ANDRES.*$", "SAN ANDRES", x)
  x <- gsub("^NARI.*$", "NARINO", x)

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

buscar_catalogo_preferido <- function(catalogo, patrones_preferidos) {
  for (pat in patrones_preferidos) {
    hit <- copy(catalogo[grepl(pat, nombre_norm, fixed = TRUE)])

    if (nrow(hit) > 0) {
      hit[, largo_nombre := nchar(nombre_norm)]
      setorder(hit, largo_nombre, codigo_partido_catalogo)
      return(hit[1])
    }
  }

  NULL
}

stopwords_partido <- c(
  "PARTIDO", "PARTIDOS", "COALICION", "MOVIMIENTO", "MOVIMIENTO.", "GSC", "G", "S", "C",
  "POR", "PARA", "Y", "DE", "DEL", "LA", "EL", "LOS", "LAS", "EN",
  "COLOMBIA", "COLOMBIANO", "COLOMBIANA", "COLOMBIANOS", "COLOMBIANAS",
  "GRUPO", "SIGNIFICATIVO", "CIUDADANO", "CIUDADANOS"
)

tokens_fuertes_partido <- function(x) {
  tk <- tokens_txt(normalizar_partido(x))
  tk <- tk[!(tk %in% stopwords_partido)]
  tk[nchar(tk) >= 4]
}

filtrar_catalogo_tokens <- function(nombre_norm_in, catalogo) {
  tk <- tokens_fuertes_partido(nombre_norm_in)

  if (length(tk) == 0) return(catalogo)

  keep <- Reduce(
    `|`,
    lapply(tk, function(tok) grepl(paste0("\\b", tok, "\\b"), catalogo$nombre_norm))
  )

  cand <- catalogo[keep]

  if (nrow(cand) == 0) return(catalogo)
  cand
}

resolver_partido_laxo <- function(nombre_norm_in, catalogo) {

  # 1) exacto
  hit_exacto <- catalogo[nombre_norm == nombre_norm_in]

  if (nrow(hit_exacto) >= 1) {
    return(list(
      codigo_partido_catalogo = hit_exacto$codigo_partido_catalogo[1],
      nombre_partido_catalogo = text_final(hit_exacto$nombre_partido_catalogo[1]),
      partido_catalogo        = text_final(hit_exacto$partido_catalogo[1]),
      metodo_match_partido    = "exacto",
      score_match_partido     = 1,
      regla_match_partido     = NA_character_
    ))
  }

  # 2) reglas laxas específicas
  reglas <- list(
    list("nuevo_liberalismo", c("NUEVO LIBERALISMO"), c("NUEVO LIBERALISMO")),
    list("centro_esperanza", c("CENTRO ESPERANZA"), c("CENTRO ESPERANZA")),
    list("pacto_historico", c("PACTO HISTORICO", "PACTO"), c("PACTO HISTORICO", "PACTO")),
    list("alianza_verde", c("ALIANZA VERDE", "VERDE"), c("ALIANZA VERDE")),
    list("centro_democratico", c("CENTRO DEMOCRATICO"), c("CENTRO DEMOCRATICO")),
    list("cambio_radical", c("CAMBIO RADICAL"), c("CAMBIO RADICAL")),
    list("partido_de_la_u", c("PARTIDO DE LA U", "DE LA U"), c("PARTIDO DE LA U")),
    list("partido_conservador", c("CONSERVADOR"), c("CONSERVADOR")),
    list("partido_liberal", c("LIBERAL"), c("LIBERAL")),
    list("fuerza_ciudadana", c("FUERZA CIUDADANA"), c("FUERZA CIUDADANA")),
    list("mira_cjl", c("MIRA", "COLOMBIA JUSTA", "LIBRES"), c("MIRA COLOMBIA JUSTA LIBRES", "COLOMBIA JUSTA LIBRES", "MIRA")),
    list("colombia_justa_libres", c("COLOMBIA JUSTA", "LIBRES"), c("COLOMBIA JUSTA LIBRES")),
    list("mira", c("MIRA"), c("MIRA")),
    list("gente_en_movimiento", c("GENTE EN MOVIMIENTO"), c("GENTE EN MOVIMIENTO", "MOVIMIENTO")),
    list("alternativos", c("ALTERNATIV"), c("ALTERNATIV")),
    list("liga", c("LIGA"), c("LIGA DE GOBERNANTES ANTICORRUPCION")),
    list("mais", c("MAIS"), c("MAIS")),
    list("aico", c("AICO"), c("AICO"))
  )

  for (r in reglas) {
    detecta <- r[[2]]
    if (all(vapply(detecta, function(p) grepl(p, nombre_norm_in, fixed = TRUE), logical(1)))) {
      hit <- buscar_catalogo_preferido(catalogo, r[[3]])
      if (!is.null(hit)) {
        return(list(
          codigo_partido_catalogo = hit$codigo_partido_catalogo[1],
          nombre_partido_catalogo = text_final(hit$nombre_partido_catalogo[1]),
          partido_catalogo        = text_final(hit$partido_catalogo[1]),
          metodo_match_partido    = "regla_laxa",
          score_match_partido     = 0.95,
          regla_match_partido     = r[[1]]
        ))
      }
    }
  }

  # 3) similitud filtrando catálogo por tokens fuertes
  catalogo_filtrado <- filtrar_catalogo_tokens(nombre_norm_in, catalogo)

  sims <- vapply(
    catalogo_filtrado$nombre_norm,
    function(z) sim_jaccard(nombre_norm_in, z),
    numeric(1)
  )

  dists <- adist(nombre_norm_in, catalogo_filtrado$nombre_norm)
  drel  <- as.numeric(dists) / pmax(nchar(nombre_norm_in), nchar(catalogo_filtrado$nombre_norm), 1)

  score <- sims - drel
  idx   <- which.max(score)

  list(
    codigo_partido_catalogo = catalogo_filtrado$codigo_partido_catalogo[idx],
    nombre_partido_catalogo = text_final(catalogo_filtrado$nombre_partido_catalogo[idx]),
    partido_catalogo        = text_final(catalogo_filtrado$partido_catalogo[idx]),
    metodo_match_partido    = "similitud",
    score_match_partido     = score[idx],
    regla_match_partido     = NA_character_
  )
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

# =========================================================
# 2. NORMALIZACION LIGERA AL INICIO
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

# =========================================================
# 3. CREAR LLAVE REGISTRADURIA
# =========================================================

MMV_NACIONAL[
  ,
  llave_reg := sprintf("%02d%03d", as.integer(DEP), as.integer(MUN))
]

# =========================================================
# 4. AGREGAR MMV A NIVEL MUNICIPIO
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
# 5. PREPARAR TABLA DE LLAVES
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
# 6. CRUCE PRINCIPAL CON LA LLAVE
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
# 7. IMPUTACION MANUAL DE FALTANTES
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
# 8. VALIDACION MUNICIPIO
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
# 9. BASE DE TRABAJO CAMARA TERRITORIAL
# =========================================================

mmv_camara <- copy(
  mmv_municipio[
    CORCODIGO == 2 & CIRNOMBRE == "TERRITORIAL"
  ]
)

for (j in intersect(c("DEPNOMBRE", "departamento"), names(mmv_camara))) {
  mmv_camara[, (j) := text_final(get(j))]
}

mmv_camara[
  ,
  dep_nombre_filtro := normalizar_depto_key(fifelse( !is.na(departamento) & departamento != "", departamento, DEPNOMBRE ))
]

mmv_camara <- mmv_camara[
  !grepl("CONSUL", dep_nombre_filtro) &
    !grepl("EXTERIOR", dep_nombre_filtro) &
    !grepl("EXTRANJER", dep_nombre_filtro) &
    !grepl("INTERNACIONAL", dep_nombre_filtro)
]

mmv_camara[, dep_nombre_filtro := NULL]

# =========================================================
# 10. TABLA OFICIAL DE DEPARTAMENTOS / CURULES CAMARA 2022
# =========================================================

curules_camara_2022 <- data.table(
  dpto_key = c(
    "ANTIOQUIA",
    "ATLANTICO",
    "BOGOTA D C",
    "BOLIVAR",
    "BOYACA",
    "CALDAS",
    "CAQUETA",
    "CAUCA",
    "CESAR",
    "CORDOBA",
    "CUNDINAMARCA",
    "CHOCO",
    "HUILA",
    "LA GUAJIRA",
    "MAGDALENA",
    "META",
    "NARINO",
    "NORTE DE SANTANDER",
    "QUINDIO",
    "RISARALDA",
    "SANTANDER",
    "SUCRE",
    "TOLIMA",
    "VALLE",
    "ARAUCA",
    "CASANARE",
    "PUTUMAYO",
    "SAN ANDRES",
    "AMAZONAS",
    "GUAINIA",
    "GUAVIARE",
    "VAUPES",
    "VICHADA"
  ),
  cod_dpto_oficial = c(
    5, 8, 11, 13, 15, 17, 18, 19, 20, 23, 25, 27,
    41, 44, 47, 50, 52, 54, 63, 66, 68, 70, 73, 76,
    81, 85, 86, 88, 91, 94, 95, 97, 99
  ),
  nom_dpto_canon = c(
    "ANTIOQUIA",
    "ATLANTICO",
    "BOGOTA D.C.",
    "BOLIVAR",
    "BOYACA",
    "CALDAS",
    "CAQUETA",
    "CAUCA",
    "CESAR",
    "CORDOBA",
    "CUNDINAMARCA",
    "CHOCO",
    "HUILA",
    "LA GUAJIRA",
    "MAGDALENA",
    "META",
    "NARINO",
    "NORTE DE SANTANDER",
    "QUINDIO",
    "RISARALDA",
    "SANTANDER",
    "SUCRE",
    "TOLIMA",
    "VALLE",
    "ARAUCA",
    "CASANARE",
    "PUTUMAYO",
    "SAN ANDRES",
    "AMAZONAS",
    "GUAINIA",
    "GUAVIARE",
    "VAUPES",
    "VICHADA"
  ),
  curules_dpto = c(
    17, 7, 18, 6, 6, 5, 2, 4, 5, 5, 7, 2,
    4, 2, 5, 3, 5, 5, 3, 4, 7, 3, 6, 13,
    2, 2, 2, 2, 2, 2, 2, 2, 2
  )
)

# =========================================================
# 11. PREPARAR CAMARA_BASE
# =========================================================

camara_base <- copy(mmv_camara)
camara_base[, id_fila := .I]

if ("curules" %in% names(camara_base)) {
  camara_base[, curules := NULL]
}

for (j in intersect(
  c("DEPNOMBRE", "MUNNOMBRE", "PARNOMBRE", "CANNOMBRE", "departamento", "municipio"),
  names(camara_base)
)) {
  camara_base[, (j) := text_final(get(j))]
}

camara_base[
  ,
  `:=`(
    cod_dpto_electoral = as.integer(DEP),
    nom_dpto_fuente = text_final(fifelse( !is.na(departamento) & departamento != "", departamento, DEPNOMBRE )),
    nom_mpio_final = text_final(fifelse( !is.na(municipio) & municipio != "", municipio, MUNNOMBRE ))
  )
]

camara_base[, dpto_key := normalizar_depto_key(nom_dpto_fuente)]

camara_base <- camara_base[
  !grepl("CONSUL", dpto_key) &
    !grepl("EXTERIOR", dpto_key) &
    !grepl("EXTRANJER", dpto_key) &
    !grepl("INTERNACIONAL", dpto_key)
]

camara_base <- merge(
  camara_base,
  curules_camara_2022,
  by = "dpto_key",
  all.x = TRUE,
  sort = FALSE
)

faltan_curules <- unique(
  camara_base[
    is.na(curules_dpto),
    .(dpto_key, cod_dpto_electoral, nom_dpto_fuente, DEPNOMBRE)
  ]
)

if (nrow(faltan_curules) > 0) {
  print(faltan_curules[order(cod_dpto_electoral, dpto_key)])
  stop("Hay departamentos de Cámara sin número de curules asignado.")
}

camara_base[, nom_dpto_camara := nom_dpto_canon]

# =========================================================
# 12. VOTOS POR LISTA Y UMBRAL
# =========================================================

camara_listas <- camara_base[
  ,
  .(votos_lista = sum(VOTOS, na.rm = TRUE)),
  by = .(
    dpto_key,
    cod_dpto_electoral,
    cod_dpto_oficial,
    nom_dpto_camara,
    curules_dpto,
    PAR,
    PARNOMBRE
  )
]

camara_listas[
  ,
  es_blanco := PAR == 996L | grepl("BLANCO", PARNOMBRE, ignore.case = TRUE)
]

camara_listas[
  ,
  es_nulo := PAR == 997L | grepl("NUL", PARNOMBRE, ignore.case = TRUE)
]

camara_listas[
  ,
  es_no_marcado := PAR == 998L | grepl("NO MARCAD", PARNOMBRE, ignore.case = TRUE)
]

camara_validos <- camara_listas[
  es_nulo == FALSE & es_no_marcado == FALSE,
  .(votos_validos = sum(votos_lista, na.rm = TRUE)),
  by = .(
    dpto_key,
    cod_dpto_electoral,
    cod_dpto_oficial,
    nom_dpto_camara,
    curules_dpto
  )
]

camara_validos[
  ,
  `:=`(
    cociente_electoral = votos_validos / curules_dpto,
    umbral_camara = (votos_validos / curules_dpto) * 0.50
  )
]

camara_listas <- merge(
  camara_listas,
  camara_validos,
  by = c("dpto_key", "cod_dpto_electoral", "cod_dpto_oficial", "nom_dpto_camara", "curules_dpto"),
  all.x = TRUE,
  sort = FALSE
)

# =========================================================
# 13. ASIGNACION INICIAL CON UMBRAL
# =========================================================

camara_listas_habilitadas <- camara_listas[
  votos_lista >= umbral_camara &
    es_blanco == FALSE &
    es_nulo == FALSE &
    es_no_marcado == FALSE
]

camara_curules_lista <- camara_listas_habilitadas[
  ,
  asignar_dhondt(
    tabla_votos = .SD[, .(PAR, PARNOMBRE, votos_lista)],
    n_curules   = unique(curules_dpto)[1]
  ),
  by = .(
    dpto_key,
    cod_dpto_electoral,
    cod_dpto_oficial,
    nom_dpto_camara,
    curules_dpto
  )
]

all_list_keys <- unique(
  camara_listas[
    ,
    .(
      dpto_key,
      cod_dpto_electoral,
      cod_dpto_oficial,
      nom_dpto_camara,
      curules_dpto,
      PAR,
      PARNOMBRE
    )
  ]
)

camara_curules_lista <- merge(
  all_list_keys,
  camara_curules_lista,
  by = c(
    "dpto_key",
    "cod_dpto_electoral",
    "cod_dpto_oficial",
    "nom_dpto_camara",
    "curules_dpto",
    "PAR",
    "PARNOMBRE"
  ),
  all.x = TRUE,
  sort = FALSE
)

camara_curules_lista[is.na(curules_lista), curules_lista := 0L]

# =========================================================
# 14. RESGUARDO TECNICO SI ALGUN DPTO QUEDA INCOMPLETO
# =========================================================

resumen_curules_inicial <- merge(
  unique(
    camara_base[
      ,
      .(
        dpto_key,
        cod_dpto_electoral,
        cod_dpto_oficial,
        nom_dpto_camara,
        curules_dpto
      )
    ]
  ),
  camara_curules_lista[
    ,
    .(curules_asignadas = sum(curules_lista)),
    by = .(
      dpto_key,
      cod_dpto_electoral,
      cod_dpto_oficial,
      nom_dpto_camara,
      curules_dpto
    )
  ],
  by = c("dpto_key", "cod_dpto_electoral", "cod_dpto_oficial", "nom_dpto_camara", "curules_dpto"),
  all.x = TRUE,
  sort = FALSE
)

resumen_curules_inicial[is.na(curules_asignadas), curules_asignadas := 0L]

deptos_incompletos <- resumen_curules_inicial[
  curules_asignadas != curules_dpto
]

if (nrow(deptos_incompletos) > 0) {

  print("Se activa resguardo tecnico en estos departamentos:")
  print(deptos_incompletos[order(cod_dpto_electoral, dpto_key)])

  validas_sin_umbral <- camara_listas[
    es_blanco == FALSE &
      es_nulo == FALSE &
      es_no_marcado == FALSE
  ]

  fallback_assign <- validas_sin_umbral[
    deptos_incompletos,
    on = .(
      dpto_key,
      cod_dpto_electoral,
      cod_dpto_oficial,
      nom_dpto_camara,
      curules_dpto
    ),
    nomatch = 0
  ][
    ,
    asignar_dhondt(
      tabla_votos = .SD[, .(PAR, PARNOMBRE, votos_lista)],
      n_curules   = unique(curules_dpto)[1]
    ),
    by = .(
      dpto_key,
      cod_dpto_electoral,
      cod_dpto_oficial,
      nom_dpto_camara,
      curules_dpto
    )
  ]

  fallback_full <- merge(
    all_list_keys[
      deptos_incompletos,
      on = .(
        dpto_key,
        cod_dpto_electoral,
        cod_dpto_oficial,
        nom_dpto_camara,
        curules_dpto
      ),
      nomatch = 0
    ],
    fallback_assign,
    by = c(
      "dpto_key",
      "cod_dpto_electoral",
      "cod_dpto_oficial",
      "nom_dpto_camara",
      "curules_dpto",
      "PAR",
      "PARNOMBRE"
    ),
    all.x = TRUE,
    sort = FALSE
  )

  fallback_full[is.na(curules_lista), curules_lista := 0L]

  camara_curules_lista <- rbindlist(
    list(
      camara_curules_lista[
        !deptos_incompletos,
        on = .(
          dpto_key,
          cod_dpto_electoral,
          cod_dpto_oficial,
          nom_dpto_camara,
          curules_dpto
        )
      ],
      fallback_full
    ),
    use.names = TRUE,
    fill = TRUE
  )
}

# =========================================================
# 15. TIPO DE LISTA Y CURULES POR CANDIDATO / FILA LISTA
# =========================================================

camara_tipo_lista <- camara_base[
  ,
  .(lista_cerrada = uniqueN(CAN[CAN > 0]) == 0L),
  by = .(dpto_key, PAR, PARNOMBRE)
]

camara_candidatos <- camara_base[
  CAN > 0,
  .(votos_candidato = sum(VOTOS, na.rm = TRUE)),
  by = .(dpto_key, PAR, PARNOMBRE, CAN, CANNOMBRE)
]

camara_candidatos <- merge(
  camara_candidatos,
  camara_curules_lista[
    ,
    .(dpto_key, PAR, PARNOMBRE, curules_lista)
  ],
  by = c("dpto_key", "PAR", "PARNOMBRE"),
  all.x = TRUE,
  sort = FALSE
)

camara_candidatos[is.na(curules_lista), curules_lista := 0L]

setorder(camara_candidatos, dpto_key, PAR, -votos_candidato, CAN)

camara_candidatos[
  ,
  ranking_candidato := seq_len(.N),
  by = .(dpto_key, PAR, PARNOMBRE)
]

camara_candidatos[
  ,
  curules := as.integer(ranking_candidato <= curules_lista)
]

camara_fila_lista <- unique(
  camara_base[
    CAN == 0,
    .(dpto_key, PAR, PARNOMBRE, CAN, CANNOMBRE)
  ]
)

camara_fila_lista <- merge(
  camara_fila_lista,
  camara_curules_lista[
    ,
    .(dpto_key, PAR, PARNOMBRE, curules_lista)
  ],
  by = c("dpto_key", "PAR", "PARNOMBRE"),
  all.x = TRUE,
  sort = FALSE
)

camara_fila_lista <- merge(
  camara_fila_lista,
  camara_tipo_lista,
  by = c("dpto_key", "PAR", "PARNOMBRE"),
  all.x = TRUE,
  sort = FALSE
)

camara_fila_lista[is.na(curules_lista), curules_lista := 0L]
camara_fila_lista[is.na(lista_cerrada), lista_cerrada := FALSE]

camara_fila_lista[
  ,
  curules := as.integer(lista_cerrada & curules_lista > 0L)
]

camara_curules_key <- rbindlist(
  list(
    camara_candidatos[, .(dpto_key, PAR, CAN, curules)],
    camara_fila_lista[, .(dpto_key, PAR, CAN, curules)]
  ),
  use.names = TRUE,
  fill = TRUE
)

camara_curules_key <- camara_curules_key[
  ,
  .(curules = max(curules, na.rm = TRUE)),
  by = .(dpto_key, PAR, CAN)
]

camara_base <- merge(
  camara_base,
  camara_curules_key,
  by = c("dpto_key", "PAR", "CAN"),
  all.x = TRUE,
  sort = FALSE
)

camara_base[is.na(curules), curules := 0L]

# =========================================================
# 16. CARGAR CATALOGO DE PARTIDOS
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
# 17. MATCH DE PARTIDOS PARA TODA LA BASE
#     CORREGIDO: NO PEGAR SOLO POR PAR
# =========================================================

partidos_en_base <- unique(
  camara_base[
    ,
    .(dpto_key, PAR, PARNOMBRE)
  ]
)

partidos_en_base[
  ,
  nombre_norm := normalizar_partido(PARNOMBRE)
]

match_partidos_base <- partidos_en_base[
  ,
  as.data.table(resolver_partido_laxo(nombre_norm[1], partidos_catalogo)),
  by = .(dpto_key, PAR, PARNOMBRE, nombre_norm)
]

camara_base <- merge(
  camara_base,
  match_partidos_base[
    ,
    .(
      dpto_key,
      PAR,
      PARNOMBRE,
      codigo_partido_catalogo,
      nombre_partido_catalogo,
      partido_catalogo,
      metodo_match_partido,
      score_match_partido,
      regla_match_partido
    )
  ],
  by = c("dpto_key", "PAR", "PARNOMBRE"),
  all.x = TRUE,
  sort = FALSE
)

# =========================================================
# 18. MARCAR LISTA CERRADA
# =========================================================

camara_base <- merge(
  camara_base,
  camara_tipo_lista,
  by = c("dpto_key", "PAR", "PARNOMBRE"),
  all.x = TRUE,
  sort = FALSE
)

camara_base[is.na(lista_cerrada), lista_cerrada := FALSE]

# =========================================================
# 19. SEPARAR NOMBRES DE CANDIDATOS
# =========================================================

nombres_sep <- rbindlist(
  lapply(camara_base$CANNOMBRE, function(z) as.data.table(separar_nombre(z))),
  fill = TRUE
)

camara_base <- cbind(camara_base, nombres_sep)

camara_base[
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
# 20. CONSTRUIR CAMARA_FINAL
# =========================================================

id_electoral_2022 <- {
  x <- if ("id_electoral" %in% names(camara_ref)) unique(camara_ref$id_electoral) else integer(0)
  x <- x[!is.na(x)]
  if (length(x) == 0) 219580002L else as.integer(x[1])
}

for (j in intersect(
  c("nom_dpto_camara", "nom_mpio_final", "partido_catalogo", "nombre_partido_catalogo",
    "primer_apellido_compuesto", "primer_apellido",
    "segundo_apellido_compuesto", "segundo_apellido", "nombres", "PARNOMBRE"),
  names(camara_base)
)) {
  camara_base[, (j) := text_final(get(j))]
}

camara_final <- camara_base[
  ,
  .(
    codigo_partido             = as.integer(codigo_partido_catalogo),
    id_electoral               = as.integer(id_electoral_2022),
    tipo_eleccion              = "Camara",
    fecha_eleccion             = as.Date("2022-03-13"),
    cod_dpto                   = as.integer(fifelse(!is.na(cod_dpto), cod_dpto, cod_dpto_oficial)),
    cod_mpio                   = as.integer(cod_mpio),
    nom_dpto                   = nom_dpto_camara,
    nom_mpio                   = nom_mpio_final,
    circunscripcion            = nom_dpto_camara,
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
    tipo_cargo                 = "camara",
    id_fila                    = id_fila
  )
]

setorder(camara_final, id_fila)
camara_final[, id_fila := NULL]

faltan_en_final <- setdiff(names(camara_ref), names(camara_final))
sobran_en_final <- setdiff(names(camara_final), names(camara_ref))

if (length(faltan_en_final) > 0) {
  for (j in faltan_en_final) {
    camara_final[, (j) := NA]
  }
}

if (length(sobran_en_final) > 0) {
  camara_final[, (sobran_en_final) := NULL]
}

setcolorder(camara_final, names(camara_ref))

# =========================================================
# 21. VERIFICACION
# =========================================================

print(identical(names(camara_final), names(camara_ref)))

curules_por_dpto <- camara_curules_lista[
  curules_lista > 0,
  .(curules_asignadas = sum(curules_lista)),
  by = .(dpto_key, cod_dpto_oficial, nom_dpto_camara)
][order(cod_dpto_oficial, dpto_key)]

print(curules_por_dpto)

verif_curules <- merge(
  curules_camara_2022[
    ,
    .(dpto_key, cod_dpto_oficial, nom_dpto_canon, curules_dpto)
  ],
  curules_por_dpto[
    ,
    .(dpto_key, curules_asignadas)
  ][
    ,
    .(curules_asignadas = max(curules_asignadas, na.rm = TRUE)),
    by = dpto_key
  ],
  by = "dpto_key",
  all.x = TRUE,
  sort = TRUE
)

verif_curules[
  ,
  ok := curules_dpto == curules_asignadas
]

print(verif_curules)

print(
  unique(
    match_partidos_base[
      ,
      .(
        dpto_key,
        PAR,
        PARNOMBRE,
        nombre_partido_catalogo,
        partido_catalogo,
        metodo_match_partido,
        regla_match_partido,
        score_match_partido
      )
    ]
  )[order(dpto_key, metodo_match_partido, PARNOMBRE)]
)

print(
  unique(
    camara_final[
      curules == 1,
      .(cod_dpto, nom_dpto, codigo_partido, nombre_partido)
    ]
  )[order(cod_dpto, nombre_partido)]
)

print(camara_final[curules == 1 & is.na(codigo_partido), .N])

print(
  sapply(
    camara_final[, .(
      nom_dpto, nom_mpio,
      primer_apellido_compuesto, primer_apellido,
      segundo_apellido_compuesto, segundo_apellido,
      nombres, partido, nombre_partido
    )],
    function(z) sum(grepl("Ã|Â|\\uFFFD", z), na.rm = TRUE)
  )
)



# =========================================================
# CURULES POR PARTIDO
# =========================================================

curules_partido <- merge(
  camara_curules_lista[
    curules_lista > 0,
    .(dpto_key, PAR, PARNOMBRE, curules_lista)
  ],
  unique(
    match_partidos_base[
      ,
      .(
        dpto_key,
        PAR,
        PARNOMBRE,
        codigo_partido = as.integer(codigo_partido_catalogo),
        nombre_partido = fifelse( !is.na(nombre_partido_catalogo) & nombre_partido_catalogo != "", nombre_partido_catalogo, PARNOMBRE )
      )
    ]
  ),
  by = c("dpto_key", "PAR", "PARNOMBRE"),
  all.x = TRUE,
  sort = FALSE
)

curules_partido <- curules_partido[
  ,
  .(curules = sum(curules_lista, na.rm = TRUE)),
  by = .(codigo_partido, nombre_partido)
][order(-curules, nombre_partido)]

print(curules_partido, nrows = Inf)
print(curules_partido[, sum(curules)])


# =========================================================
# CURULES POR PARTIDO Y DEPARTAMENTO
# =========================================================

curules_partido_dpto <- merge(
  camara_curules_lista[
    curules_lista > 0,
    .(dpto_key, nom_dpto_camara, PAR, PARNOMBRE, curules_lista)
  ],
  unique(
    match_partidos_base[
      ,
      .(
        dpto_key,
        PAR,
        PARNOMBRE,
        codigo_partido = as.integer(codigo_partido_catalogo),
        nombre_partido = fifelse( !is.na(nombre_partido_catalogo) & nombre_partido_catalogo != "", nombre_partido_catalogo, PARNOMBRE )
      )
    ]
  ),
  by = c("dpto_key", "PAR", "PARNOMBRE"),
  all.x = TRUE,
  sort = FALSE
)

curules_partido_dpto <- curules_partido_dpto[
  ,
  .(curules = sum(curules_lista, na.rm = TRUE)),
  by = .(nom_dpto_camara, codigo_partido, nombre_partido)
][order(nom_dpto_camara, -curules, nombre_partido)]

print(curules_partido_dpto, nrows = Inf)

# =========================================================
# 22. EXPORTACION
# =========================================================

saveRDS(camara_final, "02_prepare_data/output/08_construccion_2022_camara/camara2022_territorial.rds")

fwrite(
  camara_final,
  "02_prepare_data/output/08_construccion_2022_camara/camara2022_territorial.csv",
  bom = TRUE
)
