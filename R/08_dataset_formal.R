formalizar_dataset <- function() {
  req_pkgs(c("DBI", "RSQLite", "readr", "dplyr", "tibble", "stringr"))
  db_path <- file.path(P$clean, "bolivia_dataset.sqlite")
  con <- DBI::dbConnect(RSQLite::SQLite(), db_path)
  on.exit(DBI::dbDisconnect(con))
  DBI::dbExecute(con, "PRAGMA foreign_keys = ON")
  DBI::dbExecute(con, "PRAGMA journal_mode = WAL")

  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS source_files (source_id INTEGER PRIMARY KEY, file_name TEXT NOT NULL UNIQUE, file_path TEXT, file_type TEXT, bytes INTEGER, modified_at TEXT, ingested_at TEXT DEFAULT CURRENT_TIMESTAMP)")
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS documents (doc_id TEXT PRIMARY KEY, source_file TEXT, title TEXT, author TEXT, document_year INTEGER, historical_period TEXT, government TEXT, party_or_faction TEXT, source_type TEXT, md5 TEXT UNIQUE, hash_normalizado TEXT, char_count INTEGER, ocr_required INTEGER, raw_text TEXT, clean_text TEXT)")
  cols_docs <- DBI::dbGetQuery(con, "PRAGMA table_info(documents)")$name
  if (!"hash_normalizado" %in% cols_docs) DBI::dbExecute(con, "ALTER TABLE documents ADD COLUMN hash_normalizado TEXT")
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS sentences (doc_id TEXT NOT NULL, sentence_id INTEGER NOT NULL, sentence_text TEXT, event_year INTEGER, normalized_text TEXT, tokens TEXT, stems TEXT, PRIMARY KEY(doc_id, sentence_id), FOREIGN KEY(doc_id) REFERENCES documents(doc_id))")
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS annual_panel (year INTEGER PRIMARY KEY, authorities TEXT, n_authorities INTEGER, changes_est INTEGER, transition_year INTEGER, military_or_de_facto_year INTEGER, war_conflict INTEGER, coup_transition INTEGER, political_crisis INTEGER, reform_marker INTEGER, event_notes TEXT, source_file TEXT)")
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS annual_event_notes (event_id INTEGER PRIMARY KEY AUTOINCREMENT, year INTEGER, note TEXT, source_file TEXT, FOREIGN KEY(year) REFERENCES annual_panel(year))")
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS structured_records (dataset_name TEXT NOT NULL, record_no INTEGER NOT NULL, source_file TEXT NOT NULL, record_json TEXT, PRIMARY KEY(dataset_name, record_no))")
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS electoral_events (anio INTEGER, fecha_evento TEXT, tipo_evento TEXT, cargo TEXT, candidato_ganador_o_autoridad TEXT, candidato_alternativo TEXT, partido_frente TEXT, votos REAL, votos_validos REAL, porcentaje_votos REAL, participacion REAL, abstencion REAL, escanos INTEGER, electores_habilitados INTEGER, segunda_vuelta INTEGER, votacion_congresal TEXT, mecanismo_acceso TEXT, mecanismo_salida TEXT, resultado_disputado INTEGER, alianzas TEXT, fragmentacion_n_candidaturas INTEGER, nivel_geografico TEXT, unidad_geografica TEXT, hecho_verificado TEXT, interpretacion TEXT, fuente_id TEXT, nivel_confianza TEXT, observaciones TEXT)")
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS economic_fiscal (anio INTEGER, gobierno_id TEXT, indicador TEXT, valor REAL, unidad TEXT, moneda TEXT, precios_corrientes_o_constantes TEXT, base_referencia TEXT, periodicidad TEXT, sector TEXT, serie_origen TEXT, hecho_verificado TEXT, interpretacion TEXT, fuente_id TEXT, nivel_confianza TEXT, observaciones TEXT)")
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS social_conflicts (anio INTEGER, fecha_inicio TEXT, fecha_fin TEXT, tipo_conflicto TEXT, actor_principal TEXT, actor_secundario TEXT, demanda TEXT, ubicacion_departamento TEXT, ubicacion_municipio TEXT, zona_urbana_rural TEXT, evento_desencadenante TEXT, numero_eventos REAL, duracion_dias REAL, escalamiento TEXT, muertes REAL, heridos REAL, detenciones REAL, estado_sitio INTEGER, intervencion_militar INTEGER, hecho_verificado TEXT, interpretacion TEXT, fuente_id TEXT, nivel_confianza TEXT, observaciones TEXT)")
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS source_catalog (fuente_id TEXT PRIMARY KEY, titulo TEXT, tipo_documento TEXT, autor_institucion TEXT, fecha_publicacion TEXT, fecha_hecho_cubierto_inicio TEXT, fecha_hecho_cubierto_fin TEXT, url_o_archivo TEXT, archivo_local TEXT, paginas TEXT, cobertura_temporal TEXT, cobertura_geografica TEXT, sesgo_o_limitacion TEXT, tipo_fuente TEXT, nivel_confianza TEXT, notas TEXT)")
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS territorial_demographic (anio INTEGER, departamento TEXT, provincia TEXT, municipio TEXT, poblacion REAL, urbanizacion_pct REAL, migracion_neta REAL, alfabetizacion_pct REAL, poblacion_urbana REAL, poblacion_rural REAL, votos REAL, participacion REAL, voto_partido TEXT, conflictos_registrados REAL, produccion_regional REAL, hecho_verificado TEXT, interpretacion TEXT, fuente_id TEXT, nivel_confianza TEXT, observaciones TEXT)")
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS macro_shocks (event_id TEXT PRIMARY KEY, anio INTEGER, fecha_inicio TEXT, fecha_fin TEXT, categoria TEXT, evento TEXT, materia_prima TEXT, precio_indice REAL, shock_externo TEXT, impacto_fiscal_estimado REAL, impacto_social TEXT, impacto_politico TEXT, hecho_verificado TEXT, interpretacion TEXT, fuente_id TEXT, nivel_confianza TEXT, observaciones TEXT)")
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS presidential_orientation (anio INTEGER PRIMARY KEY, presidente TEXT NOT NULL, partido TEXT NOT NULL, ideologia TEXT NOT NULL, regimen_electoral TEXT NOT NULL, certeza TEXT, nota TEXT, fuente_eleccion TEXT, fuente_ideologia TEXT)")
  cols_orient <- DBI::dbGetQuery(con, "PRAGMA table_info(presidential_orientation)")$name
  orient_extra <- c(
    tipo_entidad = "TEXT", coalicion_gobierno = "TEXT", periodo_gobierno = "TEXT",
    economia = "TEXT", social = "TEXT", institucional = "TEXT", territorial = "TEXT",
    relaciones_exteriores = "TEXT", fuentes_comparables = "TEXT", desacuerdo_explicito = "TEXT"
  )
  for (nm in names(orient_extra)) {
    if (!nm %in% cols_orient) DBI::dbExecute(con, paste("ALTER TABLE presidential_orientation ADD COLUMN", nm, orient_extra[[nm]]))
  }

  DBI::dbExecute(con, "CREATE VIEW IF NOT EXISTS panel_anual_historico AS SELECT year AS anio, authorities AS autoridades, n_authorities AS cantidad_autoridades, changes_est AS cambios_estimados, transition_year AS anio_transicion, military_or_de_facto_year AS anio_militar_o_de_facto, war_conflict AS guerra_o_conflicto, coup_transition AS golpe_o_transicion, political_crisis AS crisis_politica, reform_marker AS indicador_reforma, event_notes AS notas_eventos, source_file AS archivo_fuente FROM annual_panel")
  DBI::dbExecute(con, "DROP VIEW IF EXISTS documentos")
  DBI::dbExecute(con, "CREATE VIEW IF NOT EXISTS documentos AS SELECT doc_id AS id_documento, source_file AS archivo_fuente, title AS titulo, author AS autor, document_year AS anio_documento, historical_period AS periodo_historico, government AS gobierno, party_or_faction AS partido_o_faccion, source_type AS tipo_fuente, md5 AS huella_md5, hash_normalizado AS huella_normalizada_md5, char_count AS cantidad_caracteres, ocr_required AS requiere_ocr, raw_text AS texto_original, clean_text AS texto_limpio FROM documents")
  DBI::dbExecute(con, "CREATE VIEW IF NOT EXISTS oraciones AS SELECT doc_id AS id_documento, sentence_id AS id_oracion, sentence_text AS texto_oracion, event_year AS anio_evento, normalized_text AS texto_normalizado, tokens AS tokens, stems AS raices FROM sentences")
  DBI::dbExecute(con, "CREATE VIEW IF NOT EXISTS eventos_electorales AS SELECT * FROM electoral_events")
  DBI::dbExecute(con, "CREATE VIEW IF NOT EXISTS conflictos_sociales AS SELECT * FROM social_conflicts")
  DBI::dbExecute(con, "CREATE VIEW IF NOT EXISTS economia_fiscal AS SELECT * FROM economic_fiscal")
  DBI::dbExecute(con, "CREATE VIEW IF NOT EXISTS catalogo_de_fuentes AS SELECT * FROM source_catalog")
  DBI::dbExecute(con, "CREATE VIEW IF NOT EXISTS territorio_demografia AS SELECT * FROM territorial_demographic")
  DBI::dbExecute(con, "CREATE VIEW IF NOT EXISTS choques_macroeconomicos AS SELECT * FROM macro_shocks")

  files <- list.files(P$raw, recursive = TRUE, full.names = TRUE, all.files = FALSE)
  files <- files[file.info(files)$isdir %in% FALSE]
  if (length(files)) {
    for (f in files) {
      inf <- file.info(f)
      nm <- basename(f)
      DBI::dbExecute(
        con,
        "INSERT OR REPLACE INTO source_files(file_name,file_path,file_type,bytes,modified_at) VALUES(?,?,?,?,?)",
        params = list(nm, normalizePath(f, winslash = "/", mustWork = FALSE), tolower(tools::file_ext(f)), as.numeric(inf$size), as.character(inf$mtime))
      )
    }
  }

  fd <- file.path(P$clean, "docs.rds")
  fo <- file.path(P$clean, "oraciones.rds")
  if (file.exists(fd)) {
    d <- readRDS(fd)
    for (nm in c("doc_id", "archivo", "titulo", "autor", "anio_documento", "periodo_historico", "gobierno_asociado", "partido_o_faccion", "fuente_tipo", "hash_md5", "hash_normalizado", "n_chars", "ocr_requerido", "texto_raw", "texto_clean")) {
      if (!nm %in% names(d)) d[[nm]] <- NA
    }
    d <- dplyr::transmute(
      d,
      doc_id, source_file = archivo, title = titulo, author = autor, document_year = anio_documento,
      historical_period = periodo_historico, government = gobierno_asociado, party_or_faction = partido_o_faccion,
      source_type = fuente_tipo, md5 = hash_md5, hash_normalizado = hash_normalizado, char_count = n_chars,
      ocr_required = as.integer(ocr_requerido), raw_text = texto_raw, clean_text = texto_clean
    )
    DBI::dbExecute(con, "DELETE FROM sentences")
    DBI::dbExecute(con, "DELETE FROM documents")
    DBI::dbAppendTable(con, "documents", d)
    if (file.exists(fo)) {
      s <- readRDS(fo)
      if (nrow(s)) {
        names(s)[names(s) == "oracion_id"] <- "sentence_id"
        names(s)[names(s) == "texto"] <- "sentence_text"
        names(s)[names(s) == "anio_evento"] <- "event_year"
        names(s)[names(s) == "texto_norm"] <- "normalized_text"
        names(s)[names(s) == "tokens"] <- "tokens"
        names(s)[names(s) == "stems"] <- "stems"
        DBI::dbAppendTable(con, "sentences", s[, c("doc_id", "sentence_id", "sentence_text", "event_year", "normalized_text", "tokens", "stems")])
      }
    }
  }

  f1 <- file.path(P$raw, "serie_anual_Bolivia_1825_1925.csv")
  f2 <- file.path(P$raw, "serie_anual_Bolivia_1925_2026.csv")
  annual <- list()
  if (file.exists(f1)) {
    x <- readr::read_csv(f1, show_col_types = FALSE)
    names(x) <- tolower(names(x))
    x$source_file <- basename(f1)
    annual[[length(annual) + 1]] <- x
  }
  if (file.exists(f2)) {
    x <- readr::read_csv(f2, show_col_types = FALSE)
    names(x) <- tolower(names(x))
    x$source_file <- basename(f2)
    annual[[length(annual) + 1]] <- x
  }
  if (length(annual)) {
    a <- dplyr::bind_rows(annual)
    if ("year" %in% names(a)) a$year <- as.integer(a$year)
    for (nm in c("authorities", "n_authorities", "changes_est", "transition_year", "military_or_de_facto_year", "war_conflict", "coup_transition", "political_crisis", "reform_marker", "event_notes", "source_file")) {
      if (!nm %in% names(a)) a[[nm]] <- NA
    }
    a <- dplyr::mutate(
      a,
      n_authorities = suppressWarnings(as.integer(n_authorities)),
      changes_est = suppressWarnings(as.integer(changes_est)),
      transition_year = suppressWarnings(as.integer(transition_year)),
      military_or_de_facto_year = suppressWarnings(as.integer(military_or_de_facto_year)),
      war_conflict = suppressWarnings(as.integer(war_conflict)),
      coup_transition = suppressWarnings(as.integer(coup_transition)),
      political_crisis = suppressWarnings(as.integer(political_crisis)),
      reform_marker = suppressWarnings(as.integer(reform_marker))
    )
    a <- a |>
      dplyr::group_by(year) |>
      dplyr::summarise(dplyr::across(dplyr::everything(), ~ {
        z <- .x[!is.na(.x) & .x != ""]
        if (!length(z)) NA
        else if (dplyr::cur_column() == "source_file") paste(unique(z), collapse = ";")
        else if (dplyr::cur_column() == "event_notes") paste(unique(z), collapse = " | ")
        else z[1]
      }), .groups = "drop") |>
      dplyr::arrange(year)
    DBI::dbExecute(con, "DELETE FROM annual_event_notes")
    DBI::dbExecute(con, "DELETE FROM annual_panel")
    DBI::dbAppendTable(con, "annual_panel", a[, c("year", "authorities", "n_authorities", "changes_est", "transition_year", "military_or_de_facto_year", "war_conflict", "coup_transition", "political_crisis", "reform_marker", "event_notes", "source_file")])
    notes <- a |>
      dplyr::filter(!is.na(event_notes), nzchar(event_notes)) |>
      dplyr::transmute(year, source_file, note = event_notes)
    if (nrow(notes)) DBI::dbAppendTable(con, "annual_event_notes", notes)

    nombres_es <- c(
      year = "anio", authorities = "autoridades", n_authorities = "cantidad_autoridades",
      changes_est = "cambios_estimados", transition_year = "anio_transicion",
      military_or_de_facto_year = "anio_militar_o_de_facto", war_conflict = "guerra_o_conflicto",
      coup_transition = "golpe_o_transicion", political_crisis = "crisis_politica",
      reform_marker = "indicador_reforma", event_notes = "notas_eventos", source_file = "archivo_fuente"
    )
    a_es <- a
    names(a_es) <- ifelse(names(a_es) %in% names(nombres_es), unname(nombres_es[names(a_es)]), names(a_es))
    readr::write_csv(a_es, file.path(P$tables, "dataset_panel_anual_formal.csv"))
  }

  structured <- c("01_electoral_sucesion.csv", "02_economia_fiscal.csv", "03_conflictividad_social.csv", "04_documentos_fuentes.csv", "05_territorio_demografia.csv", "06_eventos_macroshock.csv")
  target <- c("electoral_events", "economic_fiscal", "social_conflicts", "source_catalog", "territorial_demographic", "macro_shocks")
  for (i in seq_along(structured)) {
    f <- structured[i]
    pth <- file.path(P$raw, f)
    tbl <- target[i]
    if (file.exists(pth)) {
      x <- tryCatch(readr::read_csv(pth, show_col_types = FALSE), error = function(e) NULL)
      if (!is.null(x) && nrow(x)) {
        DBI::dbExecute(con, paste0("DELETE FROM ", tbl))
        DBI::dbAppendTable(con, tbl, as.data.frame(x))
        DBI::dbExecute(con, "DELETE FROM structured_records WHERE dataset_name=?", params = list(tools::file_path_sans_ext(f)))
        for (j in seq_len(nrow(x))) {
          jsonrow <- jsonlite::toJSON(as.list(x[j, ]), auto_unbox = TRUE, na = "null")
          DBI::dbExecute(con, "INSERT INTO structured_records(dataset_name,record_no,source_file,record_json) VALUES(?,?,?,?)", params = list(tools::file_path_sans_ext(f), j, f, jsonrow))
        }
      }
    }
  }

  orient_path <- file.path(P$raw, "07_orientacion_presidencial.csv")
  if (file.exists(orient_path)) {
    orient <- readr::read_csv(orient_path, show_col_types = FALSE)
    if (nrow(orient)) {
      DBI::dbExecute(con, "DELETE FROM presidential_orientation")
      DBI::dbAppendTable(con, "presidential_orientation", as.data.frame(orient))
    }
  }

  dictionary <- tibble::tribble(
    ~table_name, ~field, ~description, ~type,
    "annual_panel", "year", "AÃ±o de referencia del panel anual", "integer",
    "annual_panel", "authorities", "Autoridades registradas en el aÃ±o; texto fuente, no normalizado", "text",
    "annual_panel", "n_authorities", "NÃºmero de autoridades segÃºn fuente", "integer",
    "annual_panel", "changes_est", "Cambios de autoridad estimados en fuente", "integer",
    "annual_panel", "transition_year", "Indicador de aÃ±o de transiciÃ³n segÃºn fuente", "integer",
    "annual_panel", "military_or_de_facto_year", "Indicador de aÃ±o militar/de facto segÃºn fuente", "integer",
    "annual_panel", "war_conflict", "Indicador de guerra/conflicto, disponible en una de las series", "integer",
    "annual_panel", "coup_transition", "Indicador de golpe/transiciÃ³n, disponible en una de las series", "integer",
    "annual_panel", "political_crisis", "Indicador de crisis polÃ­tica, disponible en una de las series", "integer",
    "annual_panel", "reform_marker", "Indicador de reforma segÃºn fuente", "integer",
    "annual_panel", "event_notes", "Notas de evento; descripciÃ³n fuente no codificada", "text",
    "documents", "doc_id", "Identificador interno derivado de hash", "text",
    "documents", "md5", "Hash MD5 del documento/texto original", "text",
    "documents", "hash_normalizado", "MD5 de texto normalizado Unicode NFKC, minÃºsculas y espacios", "text",
    "documents", "raw_text", "Texto extraÃ­do original", "text",
    "documents", "clean_text", "Texto tras reglas de limpieza registradas", "text",
    "sentences", "event_year", "AÃ±o explÃ­cito detectado o aÃ±o del documento", "integer",
    "sentences", "tokens", "Tokens tras reglas de preprocesamiento", "text",
    "sentences", "stems", "Stems en espaÃ±ol", "text",
    "source_files", "file_path", "Ruta local del archivo fuente", "text",
    "presidential_orientation", "anio", "AÃ±o de inicio de la presidencia electa", "integer",
    "presidential_orientation", "partido", "Partido o frente del presidente electo", "text",
    "presidential_orientation", "ideologia", "ClasificaciÃ³n polÃ­tica interpretativa con fuente enlazada", "text",
    "presidential_orientation", "regimen_electoral", "Tipo de acceso al mandato; separado de ideologÃ­a", "text",
    "presidential_orientation", "certeza", "Confianza cualitativa de la clasificaciÃ³n", "text",
    "presidential_orientation", "fuente_eleccion", "Fuente para el hecho electoral", "text",
    "presidential_orientation", "fuente_ideologia", "Fuente para la clasificaciÃ³n ideolÃ³gica", "text",
    "presidential_orientation", "tipo_entidad", "Partido, frente o alianza; tipo de organizaciÃ³n", "text",
    "presidential_orientation", "coalicion_gobierno", "CoaliciÃ³n o alianza de gobierno separada del partido", "text",
    "presidential_orientation", "periodo_gobierno", "Periodo de mandato/contexto gubernamental", "text",
    "presidential_orientation", "economia", "DimensiÃ³n econÃ³mica pendiente de codificaciÃ³n comparativa", "text",
    "presidential_orientation", "social", "DimensiÃ³n social pendiente de codificaciÃ³n comparativa", "text",
    "presidential_orientation", "institucional", "DimensiÃ³n institucional pendiente de codificaciÃ³n comparativa", "text",
    "presidential_orientation", "territorial", "DimensiÃ³n territorial pendiente de codificaciÃ³n comparativa", "text",
    "presidential_orientation", "relaciones_exteriores", "DimensiÃ³n de polÃ­tica exterior pendiente de codificaciÃ³n comparativa", "text",
    "presidential_orientation", "fuentes_comparables", "URLs de fuentes de elecciÃ³n y clasificaciÃ³n", "text",
    "presidential_orientation", "desacuerdo_explicito", "Registro explÃ­cito de discusiÃ³n/controversia de clasificaciÃ³n", "text"
  )

  for (i in seq_along(structured)) {
    f <- file.path(P$raw, structured[i])
    if (file.exists(f)) {
      hdr <- names(readr::read_csv(f, n_max = 0, show_col_types = FALSE))
      dictionary <- dplyr::bind_rows(dictionary, tibble::tibble(
        table_name = target[i],
        field = hdr,
        description = "Campo de plantilla estructurada; revisar definiciÃ³n operacional y fuente antes de usar.",
        type = "por validar"
      ))
    }
  }

  tablas_es <- c(
    annual_panel = "panel_anual_historico", documents = "documentos", sentences = "oraciones",
    source_files = "inventario_archivos", electoral_events = "eventos_electorales",
    economic_fiscal = "economia_fiscal", social_conflicts = "conflictos_sociales",
    source_catalog = "catalogo_de_fuentes", territorial_demographic = "territorio_demografia",
    macro_shocks = "choques_macroeconomicos", presidential_orientation = "orientacion_presidencial"
  )
  campos_es <- c(
    year = "anio", authorities = "autoridades", n_authorities = "cantidad_autoridades",
    changes_est = "cambios_estimados", transition_year = "anio_transicion",
    military_or_de_facto_year = "anio_militar_o_de_facto", war_conflict = "guerra_o_conflicto",
    coup_transition = "golpe_o_transicion", political_crisis = "crisis_politica",
    reform_marker = "indicador_reforma", event_notes = "notas_eventos", source_file = "archivo_fuente",
    document_year = "anio_documento", party_or_faction = "partido_o_faccion", raw_text = "texto_original",
    clean_text = "texto_limpio", event_year = "anio_evento", sentence_text = "texto_oracion"
  )
  dictionary$table_name <- ifelse(dictionary$table_name %in% names(tablas_es), unname(tablas_es[dictionary$table_name]), dictionary$table_name)
  dictionary$field <- ifelse(dictionary$field %in% names(campos_es), unname(campos_es[dictionary$field]), dictionary$field)
  names(dictionary) <- c("nombre_tabla", "campo", "descripcion", "tipo")
  readr::write_csv(dictionary, file.path(P$tables, "diccionario_dataset.csv"))
  readr::write_csv(DBI::dbReadTable(con, "source_files"), file.path(P$tables, "inventario_fuentes.csv"))

  quality <- tibble::tibble(
    control = c("filas_panel_anual", "primer_anio_panel", "ultimo_anio_panel", "anios_duplicados", "filas_documentos", "filas_oraciones", "documentos_que_requieren_ocr"),
    valor = c(
      if (exists("a")) nrow(a) else 0,
      if (exists("a") && nrow(a)) min(a$year, na.rm = TRUE) else NA,
      if (exists("a") && nrow(a)) max(a$year, na.rm = TRUE) else NA,
      if (exists("a") && nrow(a)) sum(duplicated(a$year)) else 0,
      if (exists("d")) nrow(d) else 0,
      if (exists("s")) nrow(s) else 0,
      if (exists("d")) sum(d$ocr_required == 1, na.rm = TRUE) else 0
    ),
    estado = c("INFORMACION", "INFORMACION", "INFORMACION", "CORRECTO", "INFORMACION", "INFORMACION", "REVISAR")
  )
  readr::write_csv(quality, file.path(P$tables, "validacion_dataset.csv"))

  nombres_tabla_es <- c(
    source_files = "inventario_archivos", documents = "documentos",
    sentences = "oraciones", annual_panel = "panel_anual_historico",
    annual_event_notes = "notas_de_eventos_anuales", structured_records = "registros_estructurados",
    electoral_events = "eventos_electorales", economic_fiscal = "economia_fiscal",
    social_conflicts = "conflictos_sociales", source_catalog = "catalogo_de_fuentes",
    territorial_demographic = "territorio_demografia", macro_shocks = "choques_macroeconomicos",
    presidential_orientation = "orientacion_presidencial"
  )
  nombres_campo_es <- c(
    source_id = "id_fuente", file_name = "nombre_archivo", file_path = "ruta_archivo",
    file_type = "tipo_archivo", bytes = "tamano_bytes", modified_at = "fecha_modificacion",
    ingested_at = "fecha_ingreso", doc_id = "id_documento", source_file = "archivo_fuente",
    title = "titulo", author = "autor", document_year = "anio_documento", historical_period = "periodo_historico",
    government = "gobierno", party_or_faction = "partido_o_faccion", source_type = "tipo_fuente",
    md5 = "huella_md5", char_count = "cantidad_caracteres", ocr_required = "requiere_ocr",
    raw_text = "texto_original", clean_text = "texto_limpio", sentence_id = "id_oracion",
    sentence_text = "texto_oracion", event_year = "anio_evento", normalized_text = "texto_normalizado",
    tokens = "tokens", stems = "raices", year = "anio", authorities = "autoridades",
    n_authorities = "cantidad_autoridades", changes_est = "cambios_estimados",
    transition_year = "anio_transicion", military_or_de_facto_year = "anio_militar_o_de_facto",
    war_conflict = "guerra_o_conflicto", coup_transition = "golpe_o_transicion",
    political_crisis = "crisis_politica", reform_marker = "indicador_reforma",
    event_notes = "notas_eventos", event_id = "id_evento", note = "nota",
    dataset_name = "nombre_conjunto", record_no = "numero_registro", record_json = "registro_json"
  )

  tablas_base <- DBI::dbGetQuery(con, "SELECT name FROM sqlite_master WHERE type='table' AND name NOT LIKE 'sqlite_%'")$name
  for (tbl in tablas_base) {
    x <- DBI::dbReadTable(con, tbl)
    names(x) <- ifelse(names(x) %in% names(nombres_campo_es), unname(nombres_campo_es[names(x)]), names(x))
    nm <- unname(nombres_tabla_es[tbl])
    if (is.na(nm)) nm <- gsub("_", " ", tbl)
    readr::write_csv(x, file.path(P$tables, paste0("tabla_", nm, ".csv")))
  }

  panel_analisis <- file.path(P$tables, "series_anuales.csv")
  if (file.exists(panel_analisis)) {
    x <- readr::read_csv(panel_analisis, show_col_types = FALSE)
    ejes_es <- c(
      economia_fiscalidad = "economia_y_fisco", institucionalidad_constitucion = "instituciones_y_constitucion",
      tierra_recursos = "tierra_y_recursos", conflictividad_social = "conflictividad_social",
      relaciones_exteriores = "relaciones_exteriores", infraestructura_educ_salud = "infraestructura_educacion_y_salud"
    )
    nombres <- c(
      anio = "anio", periodo = "periodo_historico", gobierno_id = "gestion_de_gobierno",
      n_oraciones = "cantidad_oraciones", n_hechos = "cantidad_hechos", tono_discurso = "tono_del_discurso",
      tiene_texto = "hay_texto", peso_total = "peso_documental_total", enp = "numero_efectivo_de_partidos",
      pedersen = "volatilidad_electoral_pedersen", entrantes = "partidos_entrantes",
      ganador = "partido_mas_votado", share_ganador = "proporcion_del_partido_mas_votado",
      idx_precios_mat_primas = "indice_de_precios_de_materias_primas",
      autoridades_historicas = "autoridades_segun_cronologia", cantidad_autoridades_historicas = "cantidad_autoridades_segun_fuente",
      cambios_autoridad = "cambios_de_autoridad", anio_transicion = "anio_de_transicion",
      anio_militar_o_de_facto = "anio_de_gobierno_militar_o_de_facto", conflicto_armado = "conflicto_armado",
      golpe_o_transicion = "golpe_o_transicion_registrado", crisis_politica = "crisis_politica_registrada",
      notas_historicas = "notas_historicas", fuente_historica = "archivo_de_origen"
    )
    nombres_es <- vapply(names(x), function(nm) {
      if (nm %in% names(nombres)) return(unname(nombres[nm]))
      if (startsWith(nm, "peso_")) {
        eje <- sub("^peso_", "", nm)
        trad <- unname(ejes_es[eje])
        return(paste0("peso_", if (length(trad) && !is.na(trad)) trad else eje))
      }
      if (startsWith(nm, "share_")) {
        eje <- sub("^share_", "", nm)
        trad <- unname(ejes_es[eje])
        return(paste0("proporcion_", if (length(trad) && !is.na(trad)) trad else eje))
      }
      extra <- c(
        n_oraciones = "cantidad_oraciones", n_hechos = "cantidad_hechos", tono_discurso = "tono_del_discurso",
        tiene_texto = "hay_texto", gobierno_id = "gestion_de_gobierno", idx_precios_mat_primas = "indice_de_precios_de_materias_primas",
        guerra_global = "guerra_mundial", depresion_global = "depresion_mundial", guerra_fria = "guerra_fria",
        crisis_deuda_regional = "crisis_deuda_regional", boom_materias_primas = "auge_de_materias_primas",
        pandemia = "pandemia", guerra_regional_bolivia = "guerra_en_bolivia", dictaduras_cono_sur = "dictaduras_del_cono_sur",
        ola_izquierda_regional = "ola_de_izquierda_regional", share_conflictividad_social = "proporcion_conflictividad_social",
        log_n = "logaritmo_oraciones", lectura_historica = "interpretacion_historica",
        principales_factores = "factores_principales", categoria = "coincidencia_de_metodos",
        flag_gmm = "senal_gmm", flag_lof = "senal_lof", gmm_score = "puntaje_rareza_gmm",
        lof = "puntaje_densidad_local", regimen = "grupo_de_perfil", PC1 = "componente_principal_1",
        PC2 = "componente_principal_2", gmm_incertidumbre = "incertidumbre_gmm"
      )
      if (nm %in% names(extra)) return(unname(extra[nm]))
      nm
    }, character(1))
    names(x) <- nombres_es
    readr::write_csv(x, file.path(P$tables, "dataset_analisis_anual_es.csv"))
  }

  log_msg("Dataset formal SQLite actualizado: ", db_path)
  invisible(db_path)
}
