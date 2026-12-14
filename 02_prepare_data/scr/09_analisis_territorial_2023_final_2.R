rm(list=ls())
source("00_packages.R")
dir.create("02_prepare_data/output/09_analisis_territorial_2023_final_2", recursive = TRUE, showWarnings = FALSE)

# =========================================================
# 0. FUNCIONES AUXILIARES
# =========================================================

buscar_archivo <- function(candidatos) {
  hit <- candidatos[file.exists(candidatos)]
  if (length(hit) == 0) {
    stop(
      paste0(
        "No encontré ninguno de estos archivos:\n",
        paste(candidatos, collapse = "\n")
      )
    )
  }
  hit[1]
}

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
  # CORRECCION 1b: transliteracion con stringi (igual que 10_limpieza_consolidada.R)
  y <- stringi::stri_trans_general(x, "Latin-ASCII")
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

primer_no_na <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) return(NA)
  x[1]
}

alinear_a_ref <- function(dt, ref) {
  out <- copy(dt)
  
  faltan <- setdiff(names(ref), names(out))
  sobran <- setdiff(names(out), names(ref))
  
  if (length(faltan) > 0) {
    for (j in faltan) out[, (j) := NA]
  }
  
  if (length(sobran) > 0) {
    out[, (sobran) := NULL]
  }
  
  setcolorder(out, names(ref))
  out
}

asignar_dhondt <- function(tabla_votos, n_curules) {
  dt <- copy(tabla_votos)
  dt <- dt[!is.na(votos_lista) & votos_lista > 0]
  
  if (nrow(dt) == 0) {
    return(data.table(PAR = integer(), PARNOMBRE = character(), curules_lista = integer()))
  }
  
  cocientes <- dt[
    ,
    {
      divisores <- seq_len(n_curules)
      data.table(
        divisor = divisores,
        cociente = votos_lista / divisores,
        votos_ref = votos_lista
      )
    },
    by = .(PAR, PARNOMBRE)
  ]
  
  setorder(cocientes, -cociente, -votos_ref, PAR)
  
  cocientes[
    1:min(n_curules, .N),
    .(curules_lista = .N),
    by = .(PAR, PARNOMBRE)
  ]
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
    comp = paste(tokens[start:n], collapse = " "),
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

agregar_nombres_candidatos <- function(base) {
  nombres_sep <- rbindlist(
    lapply(base$CANNOMBRE, function(z) as.data.table(separar_nombre(z))),
    fill = TRUE
  )
  
  out <- cbind(copy(base), nombres_sep)
  
  out[
    is.na(CAN) | CAN <= 0,
    `:=`(
      primer_apellido_compuesto  = NA_character_,
      primer_apellido            = NA_character_,
      segundo_apellido_compuesto = NA_character_,
      segundo_apellido           = NA_character_,
      nombres                    = NA_character_
    )
  ]
  
  # CORRECCION 2: nombres de 3 palabras con un solo apellido.
  # El 2.º token es nombre de pila, no primer apellido
  # (p. ej. "RAFAEL ALEJANDRO MARTINEZ" quedaba con primer_apellido = ALEJANDRO).
  nombres_de_pila <- c("ALEJANDRO", "ALBERTO", "ANDRES", "CESAR", "ENRIQUE", "JESUS")
  n_palabras <- lengths(strsplit(trimws(out$CANNOMBRE), "\\s+"))
  corregir <- !is.na(out$primer_apellido) & out$primer_apellido %in% nombres_de_pila &
    !is.na(out$segundo_apellido) & n_palabras == 3
  out[corregir, `:=`(
    nombres                    = paste(nombres, primer_apellido),
    primer_apellido_compuesto  = segundo_apellido_compuesto,
    primer_apellido            = segundo_apellido,
    segundo_apellido_compuesto = NA_character_,
    segundo_apellido           = NA_character_
  )]
  message("Nombres de 3 palabras corregidos (un solo apellido): ", sum(corregir))
  
  out
}

crear_catalogo_partidos <- function(refs) {
  piezas <- lapply(refs, function(ref) {
    if (!"codigo_partido" %in% names(ref)) return(NULL)
    
    nombre_partido <- if ("nombre_partido" %in% names(ref)) {
      as.character(ref$nombre_partido)
    } else if ("partido" %in% names(ref)) {
      as.character(ref$partido)
    } else {
      rep(NA_character_, nrow(ref))
    }
    
    partido <- if ("partido" %in% names(ref)) {
      as.character(ref$partido)
    } else {
      nombre_partido
    }
    
    data.table(
      codigo_partido_catalogo = suppressWarnings(as.integer(ref$codigo_partido)),
      nombre_partido_catalogo = text_final(nombre_partido),
      partido_catalogo = text_final(partido)
    )
  })
  
  out <- rbindlist(piezas, fill = TRUE)
  
  if (nrow(out) == 0) {
    return(data.table(
      codigo_partido_catalogo = integer(),
      nombre_partido_catalogo = character(),
      partido_catalogo = character(),
      nombre_norm = character()
    ))
  }
  
  out <- out[!is.na(codigo_partido_catalogo)]
  out[, nombre_norm := normalizar_txt(nombre_partido_catalogo)]
  out <- out[!is.na(nombre_norm) & nombre_norm != ""]
  unique(out, by = "nombre_norm")
}

hacer_match_partidos_exacto <- function(base, catalogo) {
  llaves <- unique(base[, .(grupo_key, PAR, PARNOMBRE)])
  
  if (nrow(catalogo) == 0) {
    llaves[
      ,
      `:=`(
        codigo_partido_catalogo = NA_integer_,
        nombre_partido_catalogo = NA_character_,
        partido_catalogo = NA_character_
      )
    ]
    return(llaves)
  }
  
  llaves[, nombre_norm := normalizar_txt(PARNOMBRE)]
  
  llaves <- merge(
    llaves,
    catalogo[, .(nombre_norm, codigo_partido_catalogo, nombre_partido_catalogo, partido_catalogo)],
    by = "nombre_norm",
    all.x = TRUE,
    sort = FALSE
  )
  
  llaves[, nombre_norm := NULL]
  llaves
}

# =========================================================
# 1. CARGAR BASES
# =========================================================

mmv_path <- "01_import_data/input/mmv_2023/MMV_2023_NACIONAL.csv"

llave_path <- "01_import_data/input/catalogos/LLave municipal registraduria Dane.csv"

asamblea_ref_path <- buscar_archivo(c(
  "01_import_data/output/01_importar_data/asamblea.rds"
))

gobernacion_ref_path <- buscar_archivo(c(
  "02_prepare_data/output/02_gobierno/02_gobierno.rds"
))

alcaldia_ref_path <- buscar_archivo(c(
  "02_prepare_data/output/01_alcaldia/01_alcaldia.rds"
))

# CORRECCION 1a: el archivo MMV 2023 viene en UTF-8 (leerlo como Latin-1 convertia la Ñ en "A'")
MMV_NACIONAL <- fread(mmv_path, encoding = "UTF-8")
llave_mpio <- fread(llave_path, encoding = "Latin-1")

asamblea_ref <- as.data.table(rio::import(asamblea_ref_path))
gobernacion_ref <- as.data.table(rio::import(gobernacion_ref_path))
alcaldia_ref <- as.data.table(rio::import(alcaldia_ref_path))

# =========================================================
# 2. TOMAR LAS 18 COLUMNAS REALES DE MMV_NACIONAL
# =========================================================

if (ncol(MMV_NACIONAL) < 18) {
  stop("MMV_NACIONAL no tiene las 18 columnas esperadas.")
}

col_dep        <- names(MMV_NACIONAL)[1]
col_depnom     <- names(MMV_NACIONAL)[2]
col_mun        <- names(MMV_NACIONAL)[3]
col_munnom     <- names(MMV_NACIONAL)[4]
col_zon        <- names(MMV_NACIONAL)[5]
col_pue        <- names(MMV_NACIONAL)[6]
col_puenom     <- names(MMV_NACIONAL)[7]
col_mesa       <- names(MMV_NACIONAL)[8]
col_com        <- names(MMV_NACIONAL)[9]
col_comnom     <- names(MMV_NACIONAL)[10]
col_cor        <- names(MMV_NACIONAL)[11]
col_cornom     <- names(MMV_NACIONAL)[12]
col_cir        <- names(MMV_NACIONAL)[13]
col_par        <- names(MMV_NACIONAL)[14]
col_parnom     <- names(MMV_NACIONAL)[15]
col_can        <- names(MMV_NACIONAL)[16]
col_cannom     <- names(MMV_NACIONAL)[17]
col_votos      <- names(MMV_NACIONAL)[18]

mmv <- MMV_NACIONAL[
  ,
  .(
    DEP = suppressWarnings(as.integer(get(col_dep))),
    DEPNOMBRE = to_utf8_light(get(col_depnom)),
    MUN = suppressWarnings(as.integer(get(col_mun))),
    MUNNOMBRE = to_utf8_light(get(col_munnom)),
    ZON = suppressWarnings(as.integer(get(col_zon))),
    PUE = suppressWarnings(as.integer(get(col_pue))),
    PUESTONOMBRE = to_utf8_light(get(col_puenom)),
    MESA = suppressWarnings(as.integer(get(col_mesa))),
    COM = suppressWarnings(as.integer(get(col_com))),
    COMNOMBRE = to_utf8_light(get(col_comnom)),
    CORCODIGO = suppressWarnings(as.integer(get(col_cor))),
    CORNOMBRE = to_utf8_light(get(col_cornom)),
    CIR = suppressWarnings(as.integer(get(col_cir))),
    PAR = suppressWarnings(as.integer(get(col_par))),
    PARNOMBRE = to_utf8_light(get(col_parnom)),
    CAN = suppressWarnings(as.integer(get(col_can))),
    CANNOMBRE = to_utf8_light(get(col_cannom)),
    VOTOS = suppressWarnings(as.integer(get(col_votos)))
  )
]

# =========================================================
# 3. AGREGAR A NIVEL MUNICIPIO-CANDIDATO/LISTA
# =========================================================

mmv[
  ,
  llave_reg := sprintf("%02d%03d", as.integer(DEP), as.integer(MUN))
]

mmv_municipio <- mmv[
  ,
  .(VOTOS = sum(VOTOS, na.rm = TRUE)),
  by = .(
    llave_reg,
    DEP, DEPNOMBRE,
    MUN, MUNNOMBRE,
    CORCODIGO, CORNOMBRE,
    CIR,
    PAR, PARNOMBRE,
    CAN, CANNOMBRE
  )
]

# =========================================================
# 4. CRUCE CON LLAVE DANE
# =========================================================

for (j in names(llave_mpio)[sapply(llave_mpio, is.character)]) {
  llave_mpio[, (j) := to_utf8_light(get(j))]
}

llave_mpio_limpia <- copy(llave_mpio)
# Corrección contrastada con la cartografía entregada: Tolú 70820; Toluviejo 70823.
llave_mpio_limpia[as.integer(divipole.1) == 28300L, Cod_municipio := 70820L]
llave_mpio_limpia <- llave_mpio_limpia[!is.na(divipole.1) & !is.na(Cod_municipio)]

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
# 5. IMPUTACION MANUAL DE FALTANTES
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
  `:=`(
    nom_dpto_base = text_final(fifelse( !is.na(departamento) & departamento != "", departamento, DEPNOMBRE )),
    nom_mpio_base = text_final(fifelse( !is.na(municipio) & municipio != "", municipio, MUNNOMBRE ))
  )
]

mmv_municipio[
  ,
  dpto_key := normalizar_depto_key(nom_dpto_base)
]

# =========================================================
# 6. CATALOGO SIMPLE DE PARTIDOS
# =========================================================

catalogo_partidos <- crear_catalogo_partidos(
  list(asamblea_ref, gobernacion_ref, alcaldia_ref)
)

# =========================================================
# 7. CURULES OFICIALES ASAMBLEA
# =========================================================

curules_asamblea_oficial <- data.table(
  dpto_key = c(
    "AMAZONAS","ANTIOQUIA","ARAUCA","ATLANTICO","BOLIVAR","BOYACA","CALDAS","CAQUETA",
    "CASANARE","CAUCA","CESAR","CHOCO","CORDOBA","CUNDINAMARCA","GUAINIA","GUAVIARE",
    "HUILA","LA GUAJIRA","MAGDALENA","META","NARINO","NORTE DE SANTANDER","PUTUMAYO",
    "QUINDIO","RISARALDA","SAN ANDRES","SANTANDER","SUCRE","TOLIMA","VALLE","VAUPES","VICHADA"
  ),
  cod_dpto_oficial = c(
    91,5,81,8,13,15,17,18,85,19,20,27,23,25,94,95,41,44,47,50,52,54,86,63,66,88,68,70,73,76,97,99
  ),
  nom_dpto_canon = c(
    "AMAZONAS","ANTIOQUIA","ARAUCA","ATLANTICO","BOLIVAR","BOYACA","CALDAS","CAQUETA",
    "CASANARE","CAUCA","CESAR","CHOCO","CORDOBA","CUNDINAMARCA","GUAINIA","GUAVIARE",
    "HUILA","LA GUAJIRA","MAGDALENA","META","NARINO","NORTE DE SANTANDER","PUTUMAYO",
    "QUINDIO","RISARALDA","SAN ANDRES","SANTANDER","SUCRE","TOLIMA","VALLE","VAUPES","VICHADA"
  ),
  curules_dpto = c(
    11,26,11,14,14,16,14,11,11,13,11,11,13,16,11,11,12,11,13,11,14,13,11,11,12,11,16,11,15,21,11,11
  )
)

# =========================================================
# 8. ASAMBLEA
# =========================================================

asamblea_base <- copy(
  mmv_municipio[grepl("ASAMBLE", normalizar_txt(CORNOMBRE))]
)

# Agregar a nivel departamento-partido-candidato
asamblea_base <- asamblea_base[
  ,
  .(
    cod_dpto = as.integer(primer_no_na(cod_dpto)),
    nom_dpto = text_final(primer_no_na(nom_dpto_base)),
    dpto_key = primer_no_na(dpto_key),
    PARNOMBRE = text_final(primer_no_na(PARNOMBRE)),
    CANNOMBRE = text_final(primer_no_na(CANNOMBRE)),
    votos = sum(VOTOS, na.rm = TRUE)
  ),
  by = .(DEP, PAR, CAN)
]

# Marcar registros especiales
asamblea_base[
  ,
  `:=`(
    es_total = PAR == 0L | grepl("CANDIDATOS TOTALES", PARNOMBRE, ignore.case = TRUE),
    es_blanco = CAN == 996L | grepl("^VOTOS? EN BLANCO$", CANNOMBRE, ignore.case = TRUE),
    es_nulo = CAN == 997L | grepl("^VOTOS? NULOS?$", CANNOMBRE, ignore.case = TRUE),
    es_no_marcado = CAN == 998L | grepl("^(VOTOS?|TARJETAS?) NO MARCAD", CANNOMBRE, ignore.case = TRUE)
  )
]

# Eliminar especiales antes del reparto
asamblea_base <- asamblea_base[
  !(es_total | es_blanco | es_nulo | es_no_marcado)
]

# llave para homologación simple de partidos
asamblea_base[
  ,
  grupo_key := dpto_key
]

# unir tabla oficial de curules
asamblea_base <- merge(
  asamblea_base,
  curules_asamblea_oficial,
  by = "dpto_key",
  all.x = TRUE,
  sort = FALSE
)

faltan_curules_asamblea <- unique(
  asamblea_base[
    is.na(curules_dpto),
    .(dpto_key, cod_dpto, nom_dpto)
  ]
)

if (nrow(faltan_curules_asamblea) > 0) {
  print(faltan_curules_asamblea)
  stop("Hay departamentos de Asamblea sin curules asignadas.")
}

# ---------------------------------------
# votos por lista
# ---------------------------------------
listas_asamblea <- asamblea_base[
  ,
  .(
    votos_lista = sum(votos, na.rm = TRUE),
    curules_dpto = primer_no_na(curules_dpto)
  ),
  by = .(dpto_key, PAR, PARNOMBRE)
]

# votos válidos y umbral
validos_asamblea <- listas_asamblea[
  ,
  .(votos_validos = sum(votos_lista, na.rm = TRUE)),
  by = .(dpto_key, curules_dpto)
]

validos_asamblea[
  ,
  umbral := (votos_validos / curules_dpto) * 0.50
]

listas_asamblea <- merge(
  listas_asamblea,
  validos_asamblea,
  by = c("dpto_key", "curules_dpto"),
  all.x = TRUE,
  sort = FALSE
)

listas_habilitadas_asamblea <- listas_asamblea[
  votos_lista >= umbral
]

# reparto D'Hondt
curules_lista_asamblea <- listas_habilitadas_asamblea[
  ,
  asignar_dhondt(
    .SD[, .(PAR, PARNOMBRE, votos_lista)],
    unique(curules_dpto)[1]
  ),
  by = .(dpto_key, curules_dpto)
]

listas_asamblea <- merge(
  listas_asamblea,
  curules_lista_asamblea,
  by = c("dpto_key", "PAR", "PARNOMBRE"),
  all.x = TRUE,
  sort = FALSE
)

listas_asamblea[is.na(curules_lista), curules_lista := 0L]

# ---------------------------------------
# identificar listas cerradas / abiertas
# REGLA CORREGIDA:
# cerrada = NO tiene ningún candidato real (CAN > 0)
# abierta = sí tiene candidatos reales
# ---------------------------------------
tipo_lista_asamblea <- asamblea_base[
  ,
  .(
    lista_cerrada = !any(!is.na(CAN) & CAN > 0)
  ),
  by = .(dpto_key, PAR, PARNOMBRE)
]

asamblea_base <- merge(
  asamblea_base,
  listas_asamblea[, .(dpto_key, PAR, PARNOMBRE, curules_lista)],
  by = c("dpto_key", "PAR", "PARNOMBRE"),
  all.x = TRUE,
  sort = FALSE
)

asamblea_base <- merge(
  asamblea_base,
  tipo_lista_asamblea,
  by = c("dpto_key", "PAR", "PARNOMBRE"),
  all.x = TRUE,
  sort = FALSE
)

asamblea_base[is.na(curules_lista), curules_lista := 0L]
asamblea_base[is.na(lista_cerrada), lista_cerrada := FALSE]

# ---------------------------------------
# LISTAS ABIERTAS:
# ganan los más votados dentro de la lista
# ---------------------------------------
asamblea_abiertas <- copy(
  asamblea_base[lista_cerrada == FALSE & !is.na(CAN) & CAN > 0]
)

setorder(asamblea_abiertas, dpto_key, PAR, -votos, CAN)

asamblea_abiertas[
  ,
  ranking := seq_len(.N),
  by = .(dpto_key, PAR)
]

asamblea_abiertas[
  ,
  curules := as.integer(ranking <= curules_lista)
]

asamblea_abiertas[, ranking := NULL]

# ---------------------------------------
# LISTAS CERRADAS:
# si no tienen candidatos reales, usar fila fallback
# ---------------------------------------
asamblea_cerradas <- copy(
  asamblea_base[lista_cerrada == TRUE]
)

if (nrow(asamblea_cerradas) > 0) {
  setorder(asamblea_cerradas, dpto_key, PAR, CAN, CANNOMBRE)
  
  asamblea_cerradas[
    ,
    fila_resumen := seq_len(.N),
    by = .(dpto_key, PAR)
  ]
  
  asamblea_cerradas[
    ,
    curules := fifelse(fila_resumen == 1L, as.integer(curules_lista), 0L)
  ]
  
  asamblea_cerradas[, fila_resumen := NULL]
}

# unir abiertas + cerradas
asamblea_base <- rbindlist(
  list(
    asamblea_abiertas,
    asamblea_cerradas
  ),
  use.names = TRUE,
  fill = TRUE
)

# ---------------------------------------
# match simple de partidos
# ---------------------------------------
match_asamblea <- hacer_match_partidos_exacto(asamblea_base, catalogo_partidos)

asamblea_base <- merge(
  asamblea_base,
  match_asamblea,
  by = c("grupo_key", "PAR", "PARNOMBRE"),
  all.x = TRUE,
  sort = FALSE
)

# ---------------------------------------
# separar nombres
# ---------------------------------------
asamblea_base <- agregar_nombres_candidatos(asamblea_base)

# ---------------------------------------
# base final homologada
# ---------------------------------------
# La elección/reparto anterior sigue siendo departamental. Esta unión conserva votos municipales.
asamblea_municipal <- mmv_municipio[grepl("ASAMBLE", normalizar_txt(CORNOMBRE)), .(votos_municipales = sum(VOTOS, na.rm = TRUE)), by = .(DEP, PAR, CAN, cod_mpio, nom_mpio_base)]
stopifnot(!anyDuplicated(asamblea_base, by = c("DEP", "PAR", "CAN")))
asamblea_municipal <- merge(asamblea_municipal, asamblea_base, by = c("DEP", "PAR", "CAN"), all = FALSE, sort = FALSE)
stopifnot(!anyNA(asamblea_municipal$cod_mpio), sum(asamblea_municipal$votos_municipales) == sum(asamblea_base$votos))
asamblea_final <- asamblea_municipal[
  ,
  .(
    codigo_partido             = as.integer(codigo_partido_catalogo),
    id_electoral               = 230000001L,
    ano                        = 2023L,
    tipo_eleccion              = "Asamblea",
    fecha_eleccion             = as.Date("2023-10-29"),
    coddpto                    = as.integer(fifelse(!is.na(cod_dpto), cod_dpto, cod_dpto_oficial)),
    departamento               = text_final(nom_dpto),
    codmpio                    = as.integer(cod_mpio),
    municipio                  = text_final(nom_mpio_base),
    circunscripcion            = text_final(nom_dpto),
    codigo_partido_lista       = as.integer(PAR),
    codigo_lista               = as.integer(PAR),
    primer_apellido            = primer_apellido,
    segundo_apellido           = segundo_apellido,
    nombres                    = nombres,
    votos                      = as.integer(votos_municipales),
    curules                    = as.integer(curules)
  )
]

asamblea_final <- alinear_a_ref(asamblea_final, asamblea_ref)

# ---------------------------------------
# validaciones rápidas
# ---------------------------------------
print("Curules por departamento - Asamblea")
print(
  asamblea_base[
    ,
    .(
      curules_asignadas = sum(curules, na.rm = TRUE)
    ),
    by = .(
      cod_dpto = fifelse(!is.na(cod_dpto), cod_dpto, cod_dpto_oficial),
      nom_dpto
    )
  ][order(cod_dpto)]
)

print("Ganadores Asamblea Antioquia")
print(
  asamblea_base[
    cod_dpto == 5 & curules == 1,
    .(
      PAR,
      PARNOMBRE,
      CAN,
      CANNOMBRE,
      primer_apellido,
      nombres,
      votos,
      lista_cerrada,
      curules_lista
    )
  ][order(PAR, -votos)]
)

# =========================================================
# 9. GOBERNACION
# =========================================================

gobernacion_base <- copy(
  mmv_municipio[grepl("GOBERN", normalizar_txt(CORNOMBRE))]
)

gobernacion_base <- gobernacion_base[
  ,
  .(
    cod_dpto = as.integer(primer_no_na(cod_dpto)),
    nom_dpto = text_final(primer_no_na(nom_dpto_base)),
    dpto_key = primer_no_na(dpto_key),
    PARNOMBRE = text_final(primer_no_na(PARNOMBRE)),
    CANNOMBRE = text_final(primer_no_na(CANNOMBRE)),
    votos = sum(VOTOS, na.rm = TRUE)
  ),
  by = .(DEP, PAR, CAN)
]

gobernacion_base[
  ,
  grupo_key := dpto_key
]

gobernacion_base[
  ,
  `:=`(
    es_blanco = PAR == 996L | grepl("BLANCO", PARNOMBRE, ignore.case = TRUE),
    es_nulo = PAR == 997L | grepl("NUL", PARNOMBRE, ignore.case = TRUE),
    es_no_marcado = PAR == 998L | grepl("NO MARCAD", PARNOMBRE, ignore.case = TRUE)
  )
]

gobernacion_validos <- copy(
  gobernacion_base[es_blanco == FALSE & es_nulo == FALSE & es_no_marcado == FALSE & !is.na(CAN) & CAN > 0]
)

setorder(gobernacion_validos, dpto_key, -votos, PAR, CAN)

gobernacion_validos[
  ,
  ranking := seq_len(.N),
  by = dpto_key
]

gobernacion_validos[
  ,
  curules := as.integer(ranking == 1L)
]

gobernacion_base <- merge(
  gobernacion_base,
  gobernacion_validos[, .(dpto_key, PAR, CAN, curules)],
  by = c("dpto_key", "PAR", "CAN"),
  all.x = TRUE,
  sort = FALSE
)

gobernacion_base[is.na(curules), curules := 0L]
gobernacion_base[, lista_cerrada := FALSE]

match_gobernacion <- hacer_match_partidos_exacto(gobernacion_base, catalogo_partidos)

gobernacion_base <- merge(
  gobernacion_base,
  match_gobernacion,
  by = c("grupo_key", "PAR", "PARNOMBRE"),
  all.x = TRUE,
  sort = FALSE
)

gobernacion_base <- agregar_nombres_candidatos(gobernacion_base)

# La elección/reparto anterior sigue siendo departamental. Esta unión conserva votos municipales.
gobernacion_municipal <- mmv_municipio[grepl("GOBERN", normalizar_txt(CORNOMBRE)), .(votos_municipales = sum(VOTOS, na.rm = TRUE)), by = .(DEP, PAR, CAN, cod_mpio, nom_mpio_base)]
stopifnot(!anyDuplicated(gobernacion_base, by = c("DEP", "PAR", "CAN")))
gobernacion_municipal <- merge(gobernacion_municipal, gobernacion_base, by = c("DEP", "PAR", "CAN"), all = FALSE, sort = FALSE)
stopifnot(!anyNA(gobernacion_municipal$cod_mpio), sum(gobernacion_municipal$votos_municipales) == sum(gobernacion_base$votos))
gobernacion_final <- gobernacion_municipal[
  ,
  .(
    codigo_partido             = as.integer(codigo_partido_catalogo),
    id_electoral               = 230000002L,
    tipo_eleccion              = "Gobernacion",
    fecha_eleccion             = as.Date("2023-10-29"),
    cod_dpto                   = as.integer(cod_dpto),
    cod_mpio                   = as.integer(cod_mpio),
    nom_dpto                   = text_final(nom_dpto),
    nom_mpio                   = text_final(nom_mpio_base),
    circunscripcion            = text_final(nom_dpto),
    codigo_lista               = as.integer(PAR),
    primer_apellido_compuesto  = primer_apellido_compuesto,
    primer_apellido            = primer_apellido,
    segundo_apellido_compuesto = segundo_apellido_compuesto,
    segundo_apellido           = segundo_apellido,
    nombres                    = nombres,
    votos                      = as.integer(votos_municipales),
    curules                    = as.integer(curules),
    partido                    = fifelse( !is.na(partido_catalogo) & partido_catalogo != "", text_final(partido_catalogo), text_final(PARNOMBRE) ),
    lista_cerrada              = as.logical(lista_cerrada),
    nombre_partido             = fifelse( !is.na(nombre_partido_catalogo) & nombre_partido_catalogo != "", text_final(nombre_partido_catalogo), text_final(PARNOMBRE) ),
    tipo_cargo                 = "gobernacion"
  )
]

gobernacion_final <- alinear_a_ref(gobernacion_final, gobernacion_ref)

# =========================================================
# 10. ALCALDIA
# =========================================================

alcaldia_base <- copy(
  mmv_municipio[grepl("ALCALD", normalizar_txt(CORNOMBRE))]
)

alcaldia_base <- alcaldia_base[
  ,
  .(
    cod_dpto = as.integer(primer_no_na(cod_dpto)),
    cod_mpio = as.integer(primer_no_na(cod_mpio)),
    nom_dpto = text_final(primer_no_na(nom_dpto_base)),
    nom_mpio = text_final(primer_no_na(nom_mpio_base)),
    PARNOMBRE = text_final(primer_no_na(PARNOMBRE)),
    CANNOMBRE = text_final(primer_no_na(CANNOMBRE)),
    votos = sum(VOTOS, na.rm = TRUE)
  ),
  by = .(llave_reg, PAR, CAN)
]

alcaldia_base[
  ,
  grupo_key := fifelse(!is.na(cod_mpio), sprintf("%05d", cod_mpio), llave_reg)
]

alcaldia_base[
  ,
  `:=`(
    es_blanco = PAR == 996L | grepl("BLANCO", PARNOMBRE, ignore.case = TRUE),
    es_nulo = PAR == 997L | grepl("NUL", PARNOMBRE, ignore.case = TRUE),
    es_no_marcado = PAR == 998L | grepl("NO MARCAD", PARNOMBRE, ignore.case = TRUE)
  )
]

alcaldia_validos <- copy(
  alcaldia_base[es_blanco == FALSE & es_nulo == FALSE & es_no_marcado == FALSE & !is.na(CAN) & CAN > 0]
)

setorder(alcaldia_validos, grupo_key, -votos, PAR, CAN)

alcaldia_validos[
  ,
  ranking := seq_len(.N),
  by = grupo_key
]

alcaldia_validos[
  ,
  curules := as.integer(ranking == 1L)
]

alcaldia_base <- merge(
  alcaldia_base,
  alcaldia_validos[, .(grupo_key, PAR, CAN, curules)],
  by = c("grupo_key", "PAR", "CAN"),
  all.x = TRUE,
  sort = FALSE
)

alcaldia_base[is.na(curules), curules := 0L]
alcaldia_base[, lista_cerrada := FALSE]

match_alcaldia <- hacer_match_partidos_exacto(alcaldia_base, catalogo_partidos)

alcaldia_base <- merge(
  alcaldia_base,
  match_alcaldia,
  by = c("grupo_key", "PAR", "PARNOMBRE"),
  all.x = TRUE,
  sort = FALSE
)

alcaldia_base <- agregar_nombres_candidatos(alcaldia_base)

alcaldia_final <- alcaldia_base[
  ,
  .(
    codigo_partido             = as.integer(codigo_partido_catalogo),
    id_electoral               = 230000003L,
    tipo_eleccion              = "Alcaldia",
    fecha_eleccion             = as.Date("2023-10-29"),
    cod_dpto                   = as.integer(cod_dpto),
    cod_mpio                   = as.integer(cod_mpio),
    nom_dpto                   = text_final(nom_dpto),
    nom_mpio                   = text_final(nom_mpio),
    circunscripcion            = text_final(nom_mpio),
    codigo_lista               = as.integer(PAR),
    primer_apellido_compuesto  = primer_apellido_compuesto,
    primer_apellido            = primer_apellido,
    segundo_apellido_compuesto = segundo_apellido_compuesto,
    segundo_apellido           = segundo_apellido,
    nombres                    = nombres,
    votos                      = as.integer(votos),
    curules                    = as.integer(curules),
    partido                    = fifelse( !is.na(partido_catalogo) & partido_catalogo != "", text_final(partido_catalogo), text_final(PARNOMBRE) ),
    lista_cerrada              = as.logical(lista_cerrada),
    nombre_partido             = fifelse( !is.na(nombre_partido_catalogo) & nombre_partido_catalogo != "", text_final(nombre_partido_catalogo), text_final(PARNOMBRE) ),
    tipo_cargo                 = "alcaldia"
  )
]

alcaldia_final <- alinear_a_ref(alcaldia_final, alcaldia_ref)

# =========================================================
# 11. VALIDACIONES RAPIDAS
#    HACERLAS SOBRE *_base, NO SOBRE *_final
# =========================================================

print("Columnas finales")
print(names(asamblea_final))
print(names(gobernacion_final))
print(names(alcaldia_final))

print("Curules por departamento - Asamblea")
print(
  asamblea_base[
    ,
    .(
      curules_asignadas = sum(curules, na.rm = TRUE)
    ),
    by = .(
      cod_dpto = fifelse(!is.na(cod_dpto), cod_dpto, cod_dpto_oficial),
      nom_dpto
    )
  ][order(cod_dpto)]
)

print("Ganadores Gobernacion")
print(
  gobernacion_base[
    curules == 1,
    .(
      cod_dpto,
      nom_dpto,
      primer_apellido,
      nombres,
      nombre_partido = fifelse( !is.na(nombre_partido_catalogo) & nombre_partido_catalogo != "", nombre_partido_catalogo, PARNOMBRE )
    )
  ][order(cod_dpto)]
)

print("Ganadores Alcaldia")
print(
  alcaldia_base[
    curules == 1,
    .(
      cod_dpto,
      nom_dpto,
      cod_mpio,
      nom_mpio,
      primer_apellido,
      nombres,
      nombre_partido = fifelse( !is.na(nombre_partido_catalogo) & nombre_partido_catalogo != "", nombre_partido_catalogo, PARNOMBRE )
    )
  ][order(cod_dpto, cod_mpio)]
)





ganadores_asamblea_antioquia <- asamblea_base[
  cod_dpto == 5 & curules == 1,
  .(
    PAR,
    PARNOMBRE,
    CAN,
    CANNOMBRE,
    primer_apellido,
    nombres,
    votos,
    lista_cerrada,
    curules_lista
  )
][order(PAR, -votos)]

ganadores_asamblea_antioquia



asamblea_base[
  ,
  .(curules_asignadas = sum(curules, na.rm = TRUE)),
  by = .(
    cod_dpto = fifelse(!is.na(cod_dpto), cod_dpto, cod_dpto_oficial),
    nom_dpto
  )
][order(cod_dpto)]

#============================#
# export data
#============================#
saveRDS(asamblea_final, "02_prepare_data/output/09_analisis_territorial_2023_final_2/asamblea 2023.rds")
saveRDS(gobernacion_final, "02_prepare_data/output/09_analisis_territorial_2023_final_2/gobernacion 2023.rds")
saveRDS(alcaldia_final, "02_prepare_data/output/09_analisis_territorial_2023_final_2/alcaldia 2023.rds")
