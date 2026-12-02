if (!exists("P")) source(file.path("R", "00_utils.R"))
req_pkgs(c("pdftools", "readtext", "officer", "quanteda", "SnowballC", "stringi", "jsonlite"))

generar_datos_sinteticos <- function() {
  set.seed(CFG$seed)
  d <- file.path(P$raw, "sintetico")
  dir.create(d, showWarnings = FALSE, recursive = TRUE)
  par <- tibble::tribble(
    ~partido, ~ini, ~fin,
    "Conservador", 1880, 1898, "Liberal", 1898, 1919, "Republicano", 1915, 1936, "PIR", 1940, 1952,
    "FSB", 1950, 1985, "MNR", 1951, 2005, "ADN", 1979, 2002, "MIR", 1980, 2006, "CONDEPA", 1989, 2000,
    "UCS", 1989, 2003, "NFR", 1997, 2005, "MAS", 1997, 2025, "CC", 2014, 2025, "Creemos", 2020, 2025, "Libre", 2024, 2025
  )
  yrs <- seq(1884, 2024, by = 4)
  prev <- NULL
  el <- list()
  for (y in yrs) {
    act <- par$partido[par$ini <= y & y <= par$fin]
    if (length(act) < 2) act <- c(act, "Independientes")
    a <- 1 + 25 * ifelse(act %in% names(prev), prev[act], 0)
    a[is.na(a)] <- 1
    s <- rgamma(length(act), shape = a)
    s <- s / sum(s)
    names(s) <- act
    el[[length(el) + 1]] <- tibble::tibble(anio = y, partido = act, share = as.numeric(s))
    prev <- s
  }
  el <- dplyr::bind_rows(el)
  gan <- el |> dplyr::group_by(anio) |> dplyr::slice_max(share, n = 1) |> dplyr::ungroup()
  gob <- dplyr::bind_rows(
    tibble::tibble(ini = seq(1825, 1880, by = 5), fin = pmin(seq(1829, 1884, by = 5), 1883), partido = "Sin partido"),
    tibble::tibble(ini = gan$anio + 1, fin = gan$anio + 4, partido = gan$partido)
  ) |>
    dplyr::mutate(gobierno_id = sprintf("Gestion %d-%d (%s)", ini, fin, partido)) |>
    dplyr::filter(fin >= ini)
  readr::write_csv(gob, file.path(d, "gobiernos.csv"))
  readr::write_csv(el, file.path(d, "elecciones.csv"))

  A <- 1825:2025
  r <- function(a, b) A >= a & A <= b
  ctx <- tibble::tibble(
    anio = A,
    guerra_global = r(1914, 1918) | r(1939, 1945),
    depresion_global = r(1929, 1933),
    guerra_fria = r(1947, 1991),
    crisis_deuda_regional = r(1982, 1989),
    boom_materias_primas = r(2003, 2014),
    pandemia = r(2020, 2021),
    guerra_regional_bolivia = r(1879, 1884) | r(1932, 1935),
    independencias_sudamericanas = r(1825, 1830),
    dictaduras_cono_sur = r(1964, 1985),
    ola_izquierda_regional = r(2003, 2015),
    idx_precios_mat_primas = round(100 + cumsum(rnorm(length(A), 0, 4)), 1)
  )
  readr::write_csv(ctx, file.path(d, "contexto_regional.csv"))

  tpl <- list(
    economia_fiscalidad = c(
      "En {Y}, el gobierno devaluó la moneda y aprobó un presupuesto con déficit del {N}%.",
      "En {Y}, se suscribió un acuerdo de deuda por {N} millones que provocó inflación."
    ),
    institucionalidad_constitucion = c(
      "En {Y}, se promulgó una reforma constitucional y se convocó a elecciones.",
      "En {Y}, el congreso aprobó una ley que no tuvo respaldo del tribunal."
    ),
    tierra_recursos = c(
      "En {Y}, se nacionalizó la minería del estaño y se creó una empresa estatal con {N} mil trabajadores.",
      "En {Y}, se decretó una reforma agraria sobre {N} mil hectáreas que generaron disputas por la tierra."
    ),
    conflictividad_social = c(
      "En {Y}, hubo huelga y bloqueo de caminos con {N} muertos por la represión.",
      "En {Y}, no hubo diálogo y la protesta derivó en insurrección."
    ),
    relaciones_exteriores = c(
      "En {Y}, se firmó un tratado de frontera con un país vecino.",
      "En {Y}, el FMI y la diplomacia con Estados Unidos condujeron a un acuerdo."
    ),
    infraestructura_educ_salud = c(
      "En {Y}, se construyó un ferrocarril de {N} kilómetros y se inauguró una escuela.",
      "En {Y}, no se logró ampliar el hospital ni la educación rural."
    )
  )
  tipos <- c("decreto", "acta", "cronica", "ensayo", "analisis_historico", "programa_gobierno")
  meta <- list()
  for (y in seq(1825, 2025, by = 3)) {
    ey <- pmax(1825, y - sample(0:10, 6, replace = TRUE))
    ej <- sample(names(tpl), 6, replace = TRUE)
    fr <- purrr::map2_chr(ej, ey, function(e, yy) {
      s <- sample(tpl[[e]], 1)
      s <- sub("{Y}", yy, s, fixed = TRUE)
      sub("{N}", sample(2:90, 1), s, fixed = TRUE)
    })
    cierre <- if (sin(y / 15) > 0) "La situación mostró crecimiento y estabilidad." else "La crisis y la violencia dominaron el periodo."
    arch <- sprintf("doc_%d.txt", y)
    writeLines(c(sprintf("Informe sobre la gestión de %d", y), paste(fr, collapse = " "), cierre), file.path(d, arch), useBytes = TRUE)
    meta[[length(meta) + 1]] <- tibble::tibble(
      archivo = arch, titulo = sprintf("Informe %d", y), autor = "Sintético",
      anio_documento = y, fuente_tipo = sample(tipos, 1), partido_o_faccion = NA_character_
    )
  }
  file.copy(file.path(d, "doc_1825.txt"), file.path(d, "doc_1825_copia.txt"), overwrite = TRUE)
  meta <- dplyr::bind_rows(meta, dplyr::mutate(meta[[1]], archivo = "doc_1825_copia.txt"))
  readr::write_csv(meta, file.path(d, "metadatos.csv"))
  log_msg("Datos sintéticos generados en ", d, " (ILUSTRATIVOS)")
}

RESERVADOS <- c(
  "gobiernos", "elecciones", "contexto_regional", "metadatos", "partidos_destino",
  "01_electoral_sucesion", "02_economia_fiscal", "03_conflictividad_social",
  "04_documentos_fuentes", "05_territorio_demografia", "06_eventos_macroshock",
  "07_orientacion_presidencial", "serie_anual_bolivia_1825_1925", "serie_anual_bolivia_1925_2026", "elecciones_fuentes_y_validacion",
  "elecciones_presidenciales_detalle_2019_2025", "fuentes_verificacion",
  "frecuencia_palabras", "tfidf_top", "sentimiento_anual", "sentimiento_por_documento",
  "sentimiento_clasificaciones", "sentimiento_lexico", "sentimiento_muestras_negativas", "sentimiento_muestras_positivas",
  "calidad_extraccion", "reglas_limpieza", "mineria_texto", "mineria_textual"
)

DIRS_DERIVADOS <- c(
  "outputs", "output", "results", "resultados", "tables", "tablas", "reports", "reportes",
  "logs", "log", "cache", "snapshots", "snapshot", "data_clean", "data_cleaned", "data_processed", "processed", "clean"
)

es_reservado <- function(path) tolower(tools::file_path_sans_ext(basename(path))) %in% RESERVADOS

es_derivado <- function(path, raiz = P$raw) {
  norm <- tolower(normalizePath(path, winslash = "/", mustWork = FALSE))
  root <- tolower(normalizePath(raiz, winslash = "/", mustWork = FALSE))
  rel <- sub(paste0("^", root, "/?"), "", norm)
  partes <- strsplit(rel, "/", fixed = TRUE)[[1]]
  any(partes %in% DIRS_DERIVADOS) || grepl("(^|/)(pipeline|corrida|run)[_-]?([0-9]{8}|[0-9]{6})", rel)
}

ARCHIVOS_DERIVADOS <- c(
  "mineria-texto-data.js", "mineria-texto.json", "atlas-data.js", "extraccion-data.js",
  "docs.rds", "oraciones.rds", "bolivia_dataset.sqlite", "pipeline.log", "bg_stdout.txt"
)

es_archivo_derivado <- function(path) basename(tolower(path)) %in% ARCHIVOS_DERIVADOS || es_reservado(path)

es_csv_documental <- function(path) {
  tryCatch({
    l1 <- readLines(path, n = 1, warn = FALSE, encoding = "UTF-8")
    delims <- c(",", ";", "\t", "|")
    d <- delims[which.max(vapply(delims, function(x) lengths(regmatches(l1, gregexpr(x, l1, fixed = TRUE))), 1L))]
    hdr <- names(readr::read_delim(path, delim = d, n_max = 0, show_col_types = FALSE, progress = FALSE))
    hdr <- tolower(trimws(hdr))
    any(hdr %in% c(
      "texto", "text", "contenido", "documento", "cuerpo", "content", "body",
      "texto_completo", "document_text", "full_text"
    ))
  }, error = function(e) FALSE)
}

leer_csv_docs <- function(path) {
  l1 <- readLines(path, n = 1, warn = FALSE, encoding = "UTF-8")
  d <- c(",", ";", "\t", "|")[which.max(vapply(c(",", ";", "\t", "|"), function(x) lengths(regmatches(l1, gregexpr(x, l1, fixed = TRUE))), 1L))]
  rd <- function(enc) {
    readr::read_delim(
      path,
      delim = d,
      col_types = readr::cols(.default = "c"),
      locale = readr::locale(encoding = enc),
      show_col_types = FALSE,
      progress = FALSE
    )
  }
  df <- tryCatch(rd("UTF-8"), warning = function(w) rd("latin1"), error = function(e) rd("latin1"))
  names(df) <- tolower(trimws(names(df)))
  pref <- intersect(c(
    "texto", "text", "contenido", "documento", "cuerpo", "content", "body",
    "texto_completo", "document_text", "full_text"
  ), names(df))
  if (!length(pref)) {
    log_msg("CSV estructurado omitido del corpus documental (sin columna de texto explícita): ", basename(path), level = "INFO")
    return(tibble::tibble(
      texto_raw = character(), titulo = character(), autor = character(),
      anio_documento = integer(), fuente_tipo = character(), partido_o_faccion = character(),
      archivo = character()
    ))
  }
  col <- pref[1]
  out <- tibble::tibble(texto_raw = df[[col]])
  for (cn in c("titulo", "autor", "anio_documento", "fuente_tipo", "partido_o_faccion")) {
    out[[cn]] <- if (cn %in% names(df)) df[[cn]] else NA_character_
  }
  out$anio_documento <- suppressWarnings(as.integer(out$anio_documento))
  out <- out[!is.na(out$texto_raw) & nchar(trimws(out$texto_raw)) > 0, ]
  out$archivo <- sprintf("%s#fila%d", basename(path), seq_len(nrow(out)))
  log_msg("CSV ", basename(path), ": ", nrow(out), " documentos (columna de texto: '", col, "', separador '", d, "')")
  out
}

leer_doc <- function(path) {
  if (length(path) != 1L || is.na(path) || !nzchar(trimws(path)) || !file.exists(path)) {
    stop("Ruta vacía o archivo inexistente; revise la ubicación de la fuente.")
  }
  ext <- tolower(tools::file_ext(path))
  orig <- path
  path <- tempfile(pattern = "bsxxii_", fileext = paste0(".", ext))
  if (!isTRUE(file.copy(orig, path, overwrite = TRUE))) {
    stop("No se pudo copiar el archivo para su lectura: ", basename(orig))
  }
  on.exit(unlink(path), add = TRUE)
  switch(ext,
         pdf = {
           pages <- pdftools::pdf_text(path)
           if (requireNamespace("tesseract", quietly = TRUE)) {
             low <- which(nchar(trimws(pages)) < 30)
             if (length(low)) {
               ocr <- tryCatch(pdftools::pdf_ocr_text(path, pages = low, language = "spa", dpi = 300), error = function(e) character())
               if (length(ocr)) pages[low] <- ifelse(nchar(trimws(ocr)) > nchar(trimws(pages[low])), ocr, pages[low])
             }
           }
           paste(pages, collapse = "\n")
         },
         docx = tryCatch({
           s <- officer::docx_summary(officer::read_docx(path))
           paste(s$text[s$content_type %in% c("paragraph", "table cell")], collapse = "\n")
         }, error = function(e) readtext::readtext(path)$text),
         doc = if (nzchar(Sys.which("antiword"))) {
           paste(system2("antiword", shQuote(path), stdout = TRUE), collapse = "\n")
         } else {
           readtext::readtext(path)$text
         },
         txt = , md = paste(readLines(path, encoding = "UTF-8", warn = FALSE), collapse = "\n"),
         json = {
           obj <- jsonlite::fromJSON(path, simplifyVector = FALSE)
           collect <- function(z) {
             if (is.character(z)) return(z[nchar(trimws(z)) > 40])
             if (is.list(z)) return(unlist(lapply(z, collect), use.names = FALSE))
             character()
           }
           paste(collect(obj), collapse = "\n")
         },
         stop("extensión no soportada: ", ext)
  )
}

metricas_texto <- function(raw, clean) {
  words <- stringr::str_extract_all(clean, "[\\p{L}][\\p{L}'-]*")[[1]]
  nums <- stringr::str_extract_all(clean, "(?<!\\w)(?:US\\$|Bs\\.?|USD|EUR)?\\s*\\d[\\d.,]*(?:%|\\s*(?:millones?|mil|km|hectareas?|personas?|votos))?(?!\\w)")[[1]]
  dates <- stringr::str_extract_all(clean, "\\b(?:1[89]\\d{2}|20\\d{2})\\b")[[1]]
  tibble::tibble(
    n_palabras = length(words),
    n_parrafos = max(1L, stringr::str_count(raw, "\\n\\s*\\n") + 1L),
    n_cifras = length(nums),
    cifras_extraidas = paste(unique(trimws(nums)), collapse = " | "),
    anios_mencionados = paste(unique(dates), collapse = " | "),
    proporcion_reemplazo = ifelse(nchar(raw) > 0, stringr::str_count(raw, "\uFFFD") / nchar(raw), 0),
    calidad_extraccion = dplyr::case_when(
      nchar(trimws(clean)) < 50 ~ "muy_baja",
      nchar(trimws(clean)) < 250 ~ "baja",
      TRUE ~ "utilizable"
    )
  )
}

REGLAS_LIMPIEZA <- tibble::tribble(
  ~patron, ~reemplazo, ~motivo,
  "\u017F", "s", "OCR: s larga histórica",
  "\uFB01", "fi", "OCR: ligadura",
  "\uFB02", "fl", "OCR: ligadura",
  "[\u2018\u2019]", "'", "Comillas tipográficas",
  "[\u201C\u201D\u00AB\u00BB]", "\"", "Comillas tipográficas",
  "(?i)\\bxefe\\b", "jefe", "Ortografía histórica",
  "(?i)\\bjeneral\\b", "general", "Ortografía histórica",
  "(?i)\\bexército\\b", "ejército", "Ortografía histórica",
  "(?i)\\bindíjena", "indígena", "Ortografía histórica",
  "(?i)\\bgobierno\\s+jeneral\\b", "gobierno general", "Ortografía histórica"
)

limpiar_texto <- function(x) {
  x <- stringi::stri_trans_nfc(iconv(x, to = "UTF-8", sub = ""))
  x <- gsub("-[ \t]*\n[ \t]*", "", x)
  x <- gsub("([^\n.!?:;])\n(?!\n)", "\\1 ", x, perl = TRUE)
  for (i in seq_len(nrow(REGLAS_LIMPIEZA))) {
    x <- gsub(REGLAS_LIMPIEZA$patron[i], REGLAS_LIMPIEZA$reemplazo[i], x, perl = TRUE)
  }
  x <- gsub("[ \t]+", " ", x)
  trimws(gsub("\n{2,}", "\n", x))
}

ascii <- function(x) stringi::stri_trans_general(stringi::stri_trans_tolower(x), "Latin-ASCII")
NEG_WORDS <- c("no", "nunca", "jamas", "sin", "ni", "tampoco", "nada", "ningun", "ninguno", "ninguna")
STOP_ES <- unique(ascii(quanteda::stopwords("es")))
proteger_siglas <- function(x) gsub(paste0("\\b(", paste(SIGLAS, collapse = "|"), ")\\b"), "sigla_\\L\\1", x, perl = TRUE)

marcar_neg <- function(tok, v = 3) {
  out <- tok
  for (i in which(tok %in% NEG_WORDS)) {
    if (i < length(tok)) {
      j <- (i + 1):min(i + v, length(tok))
      out[j] <- ifelse(out[j] %in% NEG_WORDS, out[j], paste0("neg_", out[j]))
    }
  }
  out
}

tokenizar <- function(txt) {
  x <- ascii(proteger_siglas(txt))
  lst <- as.list(quanteda::tokens(x, remove_punct = TRUE, remove_numbers = TRUE, remove_symbols = TRUE))
  lapply(lst, function(t) {
    t <- marcar_neg(t)
    b <- sub("^neg_", "", t)
    t[!(b %in% STOP_ES) & nchar(b) > 2]
  })
}

stem_tok <- function(t) {
  neg <- startsWith(t, "neg_")
  b <- sub("^neg_", "", t)
  paste0(ifelse(neg, "neg_", ""), SnowballC::wordStem(b, "spanish"))
}

paso_01 <- function(sintetico = FALSE) {
  set.seed(CFG$seed)
  reales <- list.files(P$raw, "\\.(pdf|docx?|txt|md|csv|json)$", ignore.case = TRUE, full.names = TRUE, recursive = TRUE)
  reales <- reales[!grepl("(^|/)sintetico(/|$)", tolower(normalizePath(reales, winslash = "/", mustWork = FALSE)))]
  reales <- reales[!vapply(reales, es_derivado, logical(1))]
  reales <- reales[!vapply(reales, es_archivo_derivado, logical(1))]
  reales <- reales[!grepl("\\.csv$", reales, ignore.case = TRUE) | !vapply(reales, es_reservado, logical(1))]
  reales <- reales[!grepl("\\.csv$", reales, ignore.case = TRUE) | vapply(reales, es_csv_documental, logical(1))]

  if (sintetico || !length(reales)) {
    generar_datos_sinteticos()
    files <- list.files(file.path(P$raw, "sintetico"), "\\.txt$", full.names = TRUE)
    files <- files[file.exists(files) & nzchar(files)]
  } else {
    files <- reales
  }
  log_msg("Archivos a ingestar: ", length(files))

  meta <- leer_base("metadatos")
  md5_texto <- function(x) {
    vapply(x, function(t) {
      f <- tempfile()
      writeLines(t, f, useBytes = TRUE)
      h <- unname(tools::md5sum(f))
      unlink(f)
      h
    }, "")
  }
  normalizar_hash_texto <- function(x) stringi::stri_trans_nfkc(tolower(stringi::stri_replace_all_regex(x, "\\s+", " ")))
  hash_norm <- function(x) md5_texto(normalizar_hash_texto(x))

  filas <- purrr::map(files, function(f) {
    tryCatch({
      if (length(f) != 1L || is.na(f) || !nzchar(trimws(f)) || !file.exists(f)) {
        stop("Ruta vacía o archivo no encontrado; se omite esta entrada.")
      }
      if (grepl("\\.csv$", f, ignore.case = TRUE)) {
        r <- leer_csv_docs(f)
        r$ruta <- f
        r$hash_md5 <- md5_texto(r$texto_raw)
        r$hash_normalizado <- hash_norm(r$texto_raw)
        r$n_chars <- nchar(r$texto_raw)
        r$ocr_requerido <- FALSE
        r
      } else {
        t <- leer_doc(f)
        tibble::tibble(
          archivo = basename(f),
          ruta = f,
          hash_md5 = unname(tools::md5sum(f)),
          texto_raw = t,
          hash_normalizado = hash_norm(t),
          n_chars = nchar(t),
          ocr_requerido = nchar(trimws(t)) < 50
        )
      }
    }, error = function(e) {
      log_msg("Fallo al leer ", basename(f), ": ", conditionMessage(e), level = "WARN")
      NULL
    })
  })

  docs <- dplyr::bind_rows(filas)
  if (!nrow(docs)) stop("No se pudo leer ningún documento")

  n0 <- nrow(docs)
  docs <- dplyr::distinct(docs, hash_normalizado, .keep_all = TRUE)
  log_msg("Deduplicación por hash normalizado (NFKC, minúsculas y espacios): ", n0 - nrow(docs), " duplicados eliminados")

  if (is.null(meta)) meta <- tibble::tibble(archivo = character())
  mc <- c("titulo", "autor", "anio_documento", "fuente_tipo", "partido_o_faccion")
  for (cn in mc) {
    if (!cn %in% names(meta)) meta[[cn]] <- NA
    if (!cn %in% names(docs)) docs[[cn]] <- NA
  }
  meta <- dplyr::distinct(meta, archivo, .keep_all = TRUE)
  meta[mc] <- lapply(meta[mc], as.character)
  docs[mc] <- lapply(docs[mc], as.character)

  docs <- docs |>
    dplyr::left_join(meta[c("archivo", mc)], by = "archivo", suffix = c("", ".m"))
  for (cn in mc) {
    docs[[cn]] <- dplyr::coalesce(docs[[cn]], docs[[paste0(cn, ".m")]])
  }

  docs <- docs |>
    dplyr::mutate(
      anio_documento = dplyr::coalesce(
        suppressWarnings(as.integer(anio_documento)),
        as.integer(stringr::str_extract(archivo, "(1[89]\\d\\d|20[0-2]\\d)")),
        as.integer(stringr::str_extract(texto_raw, "(1[89]\\d\\d|20[0-2]\\d)"))
      ),
      titulo = dplyr::coalesce(titulo, tools::file_path_sans_ext(archivo)),
      fuente_tipo = dplyr::coalesce(fuente_tipo, "otro"),
      doc_id = paste0("D", substr(hash_normalizado, 1, 16)),
      periodo_historico = periodo_de(anio_documento),
      gobierno_asociado = gobierno_de(anio_documento),
      texto_clean = purrr::map_chr(texto_raw, limpiar_texto)
    )
  docs <- dplyr::bind_cols(docs, purrr::map2_dfr(docs$texto_raw, docs$texto_clean, metricas_texto))

  ors <- purrr::map_dfr(seq_len(nrow(docs)), function(i) {
    s <- stringi::stri_split_boundaries(gsub("\n", ". ", docs$texto_clean[i]), type = "sentence")[[1]]
    s <- trimws(s)
    s <- s[nchar(s) > 15]
    if (!length(s)) return(NULL)
    tk <- tokenizar(s)
    tibble::tibble(
      doc_id = docs$doc_id[i],
      oracion_id = seq_along(s),
      texto = s,
      anio_evento = dplyr::coalesce(as.integer(stringr::str_extract(s, "\\b(1[89]\\d{2}|20[0-2]\\d)\\b")), docs$anio_documento[i]),
      texto_norm = ascii(s),
      tokens = purrr::map_chr(tk, paste, collapse = " "),
      stems = purrr::map_chr(tk, ~ paste(stem_tok(.x), collapse = " "))
    )
  })

  docs_db <- docs |>
    dplyr::select(
      doc_id, archivo, titulo, autor, anio_documento, periodo_historico,
      gobierno_asociado, partido_o_faccion, fuente_tipo, hash_md5, hash_normalizado,
      n_chars, n_palabras, n_parrafos, n_cifras, cifras_extraidas, anios_mencionados,
      proporcion_reemplazo, calidad_extraccion, ocr_requerido, texto_raw, texto_clean
    ) |>
    dplyr::mutate(partido_o_faccion = as.character(partido_o_faccion), autor = as.character(autor))

  saveRDS(docs_db, file.path(P$clean, "docs.rds"))
  saveRDS(ors, file.path(P$clean, "oraciones.rds"))
  readr::write_csv(dplyr::select(docs_db, -texto_raw, -texto_clean), file.path(P$tables, "docs_meta.csv"))
  save_tbl(dplyr::select(
    docs_db, doc_id, archivo, anio_documento, n_chars, n_palabras, n_parrafos,
    n_cifras, cifras_extraidas, anios_mencionados, proporcion_reemplazo, calidad_extraccion, ocr_requerido
  ), "calidad_extraccion")
  readr::write_csv(REGLAS_LIMPIEZA, file.path(P$tables, "reglas_limpieza.csv"))
  db_ingest_docs(docs_db, dplyr::select(ors, doc_id, oracion_id, texto, anio_evento, tokens, stems))
  log_msg("Documentos: ", nrow(docs_db), " | oraciones: ", nrow(ors), " | OCR pendiente: ", sum(docs_db$ocr_requerido))
  invisible(list(docs = docs_db, oraciones = ors))
}

if (sys.nframe() == 0) paso_01()
