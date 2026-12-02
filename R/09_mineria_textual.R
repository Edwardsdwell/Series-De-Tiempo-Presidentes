if (!exists("P")) source(file.path("R", "00_utils.R"))
req_pkgs(c("quanteda", "jsonlite", "SnowballC", "stringr", "dplyr", "readr", "Matrix"))
if (!exists("tono") || !exists("LEX_POS") || !exists("LEX_NEG")) source(file.path("R", "02_extraccion_gestiones_pesos.R"), encoding = "UTF-8")

paso_08 <- function() {
  ors_path <- file.path(P$clean, "oraciones.rds")
  if (!file.exists(ors_path)) stop("Falta oraciones.rds. Ejecute primero el paso 01.")
  ors <- readRDS(ors_path)
  if (!nrow(ors)) stop("No hay oraciones procesadas. Revise el paso 01 y las fuentes del corpus.")
  docs_path <- file.path(P$clean, "docs.rds")
  docs <- if (file.exists(docs_path)) readRDS(docs_path) else tibble::tibble(doc_id = character(), titulo = character(), archivo = character(), anio_documento = integer())
  if (!all(c("doc_id", "oracion_id", "texto", "anio_evento", "tokens", "stems") %in% names(ors))) stop("La tabla de oraciones no tiene los campos necesarios para minería textual.")
  ors$stems[is.na(ors$stems)] <- ""
  ors$tokens[is.na(ors$tokens)] <- ""

  token_list <- strsplit(ors$tokens, " ", fixed = TRUE)
  token_list <- lapply(token_list, function(x) sub("^neg_", "", x))
  token_list <- lapply(token_list, function(x) x[nzchar(x) & nchar(x) > 2])
  frec <- sort(table(unlist(token_list, use.names = FALSE)), decreasing = TRUE)
  frecuencia <- tibble::tibble(termino = names(frec), frecuencia = as.integer(frec)) |> dplyr::slice_head(n = 60)

  stems_input <- ors$stems
  names(stems_input) <- make.unique(paste0(ors$doc_id, "_S", ors$oracion_id), sep = "_")
  toks <- quanteda::tokens(stems_input, what = "word", remove_punct = FALSE, remove_symbols = FALSE)
  dfm_ng <- quanteda::dfm(quanteda::tokens_ngrams(toks, n = 1:2))
  dfm_ng <- quanteda::dfm_trim(dfm_ng, min_docfreq = 4, docfreq_type = "count")
  dfm_ng <- quanteda::dfm_trim(dfm_ng, max_docfreq = 0.85, docfreq_type = "prop")
  tfidf <- quanteda::dfm_tfidf(dfm_ng, scheme_tf = "count", scheme_df = "inverse", base = 10)
  medias <- Matrix::colMeans(tfidf)
  orden <- order(medias, decreasing = TRUE)
  tabla_tfidf <- tibble::tibble(termino = names(medias)[orden], tfidf_medio = as.numeric(medias[orden]) |> round(6)) |> dplyr::slice_head(n = 60)

  scores <- tono(ors$stems)
  tokens_stem <- strsplit(ors$stems, " ", fixed = TRUE)
  hits <- vapply(tokens_stem, function(t) {
    b <- sub("^neg_", "", t)
    sum(b %in% c(LEX_POS, LEX_NEG))
  }, integer(1))
  resultados <- tibble::tibble(
    doc_id = ors$doc_id, oracion_id = ors$oracion_id,
    anio = ors$anio_evento, texto = ors$texto, tono_lexico = scores, hits_lexico = hits,
    clasificacion = dplyr::case_when(
      hits == 0 ~ "sin_evidencia_lexica",
      scores > 0 ~ "positivo",
      scores < 0 ~ "negativo",
      TRUE ~ "balanceado_con_hits"
    )
  )
  resumen_anual <- resultados |>
    dplyr::group_by(anio) |>
    dplyr::summarise(
      oraciones = dplyr::n(), con_lexico = sum(hits_lexico > 0), sin_lexico = sum(hits_lexico == 0),
      positivas = sum(clasificacion == "positivo"), negativas = sum(clasificacion == "negativo"),
      balanceadas_con_hits = sum(clasificacion == "balanceado_con_hits"),
      tono_medio = if (any(hits_lexico > 0)) mean(tono_lexico[hits_lexico > 0]) else NA_real_, .groups = "drop"
    )
  resumen_documentos <- resultados |>
    dplyr::group_by(doc_id) |>
    dplyr::summarise(
      oraciones = dplyr::n(), con_lexico = sum(hits_lexico > 0), sin_lexico = sum(hits_lexico == 0),
      positivas = sum(clasificacion == "positivo"), negativas = sum(clasificacion == "negativo"),
      balanceadas_con_hits = sum(clasificacion == "balanceado_con_hits"),
      tono_medio = if (any(hits_lexico > 0)) mean(tono_lexico[hits_lexico > 0]) else NA_real_, .groups = "drop"
    ) |>
    dplyr::left_join(dplyr::select(docs, doc_id, titulo, archivo, anio_documento), by = "doc_id")
  tabla_lexico <- resultados |>
    dplyr::filter(hits_lexico > 0) |>
    dplyr::mutate(clasificacion = factor(clasificacion, levels = c("positivo", "negativo", "balanceado_con_hits"))) |>
    dplyr::count(clasificacion, name = "oraciones")
  tabla_lexico_term <- ors |>
    dplyr::select(doc_id, oracion_id, stems) |>
    dplyr::left_join(dplyr::select(resultados, doc_id, oracion_id, hits_lexico), by = c("doc_id", "oracion_id")) |>
    dplyr::filter(hits_lexico > 0) |>
    dplyr::mutate(tokens = strsplit(stems, " ")) |>
    tidyr::unnest(tokens) |>
    dplyr::mutate(termino = sub("^neg_", "", tokens)) |>
    dplyr::filter(termino %in% c(LEX_POS, LEX_NEG)) |>
    dplyr::mutate(clasificacion = ifelse(termino %in% LEX_POS, "positivo", "negativo")) |>
    dplyr::count(clasificacion, termino, name = "frecuencia") |>
    dplyr::arrange(dplyr::desc(frecuencia))
  negativos <- resultados |>
    dplyr::filter(clasificacion == "negativo") |>
    dplyr::arrange(tono_lexico) |>
    dplyr::slice_head(n = 20) |>
    dplyr::select(anio, tono_lexico, hits_lexico, texto)
  positivos <- resultados |>
    dplyr::filter(clasificacion == "positivo") |>
    dplyr::arrange(dplyr::desc(tono_lexico)) |>
    dplyr::slice_head(n = 20) |>
    dplyr::select(anio, tono_lexico, hits_lexico, texto)

  save_tbl(frecuencia, "frecuencia_palabras")
  save_tbl(tabla_tfidf, "tfidf_top")
  save_tbl(resumen_anual, "sentimiento_anual")
  save_tbl(resumen_documentos, "sentimiento_por_documento")
  save_tbl(tabla_lexico, "sentimiento_clasificaciones")
  save_tbl(tabla_lexico_term, "sentimiento_lexico")
  save_tbl(negativos, "sentimiento_muestras_negativas")
  save_tbl(positivos, "sentimiento_muestras_positivas")

  met <- list(
    totalOraciones = nrow(ors), totalDocumentos = dplyr::n_distinct(ors$doc_id),
    anioMin = suppressWarnings(min(ors$anio_evento, na.rm = TRUE)), anioMax = suppressWarnings(max(ors$anio_evento, na.rm = TRUE)),
    vocabularioTFIDF = ncol(dfm_ng), configuracionTFIDF = list(
      min_documentos = 4, max_proporcion_documentos = 0.85,
      ngramas = "unigramas y bigramas", unidad = "oración", insumo = "stems del paso 01"
    ),
    metodoTono = "Léxico positivo/negativo del paso 02; score replicado sobre stems almacenados; no es opinión pública ni evaluación objetiva.",
    oracionesConLexico = sum(hits > 0), coberturaLexicaPct = round(100 * sum(hits > 0) / nrow(ors), 2),
    conteosSentimiento = as.list(table(factor(resultados$clasificacion, levels = c("positivo", "negativo", "balanceado_con_hits", "sin_evidencia_lexica"))))
  )
  payload <- list(
    meta = met, tfidf = tabla_tfidf, frecuencia = frecuencia, sentimientoAnual = resumen_anual,
    sentimientoDocumentos = resumen_documentos, clasificaciones = tabla_lexico, lexico = tabla_lexico_term,
    muestrasNegativas = negativos, muestrasPositivas = positivos
  )
  js <- paste0("window.MINERIA_TEXTUAL = ", jsonlite::toJSON(payload, dataframe = "rows", auto_unbox = TRUE, na = "null", null = "null", digits = 8), ";\n")
  writeLines(js, file.path(PROJ, "app", "data", "mineria-texto-data.js"), useBytes = TRUE)
  log_msg("Minería textual: ", nrow(ors), " oraciones; vocabulario TF-IDF=", ncol(dfm_ng), "; cobertura léxica=", if (nrow(ors)) round(100 * sum(hits > 0) / nrow(ors), 1) else 0, "%")
  invisible(payload)
}
if (sys.nframe() == 0) paso_08()
