limpiar_celdas_dataset <- function(x) {
  if (is.character(x)) {
    x <- stringi::stri_trans_nfc(x)
    x <- gsub("\\r\\n?", "\\n", x)
    x <- gsub("[\\t ]+", " ", x)
    x <- trimws(x)
  }
  x
}

exportar_dataset_maestro <- function(incluir_texto_completo_en_corpus = FALSE,
                                     max_csv_mb = 32,
                                     max_rds_mb = 64) {
  req_pkgs(c("readr", "dplyr", "tibble", "stringi"))
  if (isTRUE(incluir_texto_completo_en_corpus)) {
    stop("Modo inseguro deshabilitado: los textos completos se conservan una sola vez por documento.")
  }
  max_csv_mb <- suppressWarnings(as.numeric(max_csv_mb))
  max_rds_mb <- suppressWarnings(as.numeric(max_rds_mb))
  if (!is.finite(max_csv_mb) || max_csv_mb < 1 || max_csv_mb > 64) {
    stop("max_csv_mb debe estar entre 1 y 64 MB.")
  }
  if (!is.finite(max_rds_mb) || max_rds_mb < 1 || max_rds_mb > 128) {
    stop("max_rds_mb debe estar entre 1 y 128 MB.")
  }

  destino <- file.path(P$clean, "dataset_maestro")
  subdirs <- c("datos_estructurados", "resultados_derivados")
  dir.create(destino, recursive = TRUE, showWarnings = FALSE)
  for (d in subdirs) dir.create(file.path(destino, d), recursive = TRUE, showWarnings = FALSE)

  docs_path <- file.path(P$clean, "docs.rds")
  ors_path <- file.path(P$clean, "oraciones.rds")
  comprobar_rds <- function(path) {
    if (!file.exists(path)) return(invisible(FALSE))
    mb <- file.info(path)$size / 1024^2
    if (is.na(mb) || mb > max_rds_mb) {
      stop("Archivo RDS excede el límite seguro de ", max_rds_mb, " MB: ", basename(path),
           ". No se cargó en memoria.")
    }
    invisible(TRUE)
  }
  comprobar_rds(docs_path)
  comprobar_rds(ors_path)

  docs <- if (file.exists(docs_path)) readRDS(docs_path) else tibble::tibble()
  ors  <- if (file.exists(ors_path)) readRDS(ors_path) else tibble::tibble()
  docs <- as.data.frame(docs, stringsAsFactors = FALSE)
  ors  <- as.data.frame(ors, stringsAsFactors = FALSE)
  n_docs <- nrow(docs)
  n_ors <- nrow(ors)

  for (d in subdirs) {
    carpeta <- file.path(destino, d)
    olds <- list.files(carpeta, full.names = TRUE, all.files = FALSE)
    if (length(olds)) unlink(olds, recursive = TRUE, force = TRUE)
  }
  stale <- file.path(destino, c("documentos_preprocesados.csv", "oraciones_preprocesadas.csv",
                                "dataset_maestro_oraciones.csv", "diccionario_corpus.csv", "manifiesto.csv", "README.md"))
  stale <- stale[file.exists(stale)]
  if (length(stale)) unlink(stale, force = TRUE)

  if (nrow(docs)) {
    readr::write_csv(docs, file.path(destino, "documentos_preprocesados.csv"), na = "")
  }
  if (nrow(ors)) {
    readr::write_csv(ors, file.path(destino, "oraciones_preprocesadas.csv"), na = "")
  }

  if (nrow(docs) && nrow(ors) && all(c("doc_id") %in% names(docs)) &&
      "doc_id" %in% names(ors)) {
    meta_base <- c("doc_id", "archivo", "titulo", "autor", "anio_documento",
                   "periodo_historico", "gobierno_asociado", "partido_o_faccion", "fuente_tipo",
                   "hash_md5", "hash_normalizado", "n_chars", "n_palabras", "n_parrafos",
                   "n_cifras", "cifras_extraidas", "anios_mencionados", "proporcion_reemplazo",
                   "calidad_extraccion", "ocr_requerido")
    meta_cols <- intersect(meta_base, names(docs))
    corpus <- dplyr::left_join(ors, docs[, meta_cols, drop = FALSE], by = "doc_id")
    preferred <- c("doc_id", "archivo", "titulo", "autor", "anio_documento",
                   "periodo_historico", "gobierno_asociado", "partido_o_faccion", "fuente_tipo",
                   "oracion_id", "texto", "anio_evento", "texto_norm", "tokens", "stems",
                   "hash_md5", "hash_normalizado", "texto_raw", "texto_clean")
    corpus <- corpus[, c(intersect(preferred, names(corpus)),
                         setdiff(names(corpus), preferred)), drop = FALSE]
    readr::write_csv(corpus, file.path(destino, "dataset_maestro_oraciones.csv"), na = "")
    rm(corpus); invisible(gc())
  }
  rm(docs, ors); invisible(gc())

  raw_csv <- list.files(P$raw, pattern = "\\.csv$", recursive = TRUE,
                        full.names = TRUE, ignore.case = TRUE)
  raw_csv <- raw_csv[!grepl("(^|/)sintetico(/|$)",
                            normalizePath(raw_csv, winslash = "/", mustWork = FALSE), ignore.case = TRUE)]
  if (exists("es_derivado", mode = "function")) {
    raw_csv <- raw_csv[!vapply(raw_csv, es_derivado, logical(1))]
  }
  omitidos <- character()
  umbral <- as.numeric(max_csv_mb) * 1024^2
  raw_root <- normalizePath(P$raw, winslash = "/", mustWork = FALSE)
  for (f in raw_csv) {
    tam <- file.info(f)$size
    if (!is.na(tam) && tam > umbral) {
      omitidos <- c(omitidos, paste0(basename(f), " (", round(tam / 1024^2, 1), " MB; supera ", max_csv_mb, " MB)"))
      next
    }
    ruta <- normalizePath(f, winslash = "/", mustWork = FALSE)
    rel <- substring(ruta, nchar(raw_root) + 2L)
    nm <- paste0(tools::file_path_sans_ext(rel), "_limpio.csv")
    nm <- gsub("[/\\\\]", "__", nm)
    x <- tryCatch(readr::read_csv(f, show_col_types = FALSE, progress = FALSE,
                                  locale = readr::locale(encoding = "UTF-8")), error = function(e) NULL)
    if (!is.null(x)) {
      x[] <- lapply(x, limpiar_celdas_dataset)
      readr::write_csv(x, file.path(destino, "datos_estructurados", nm), na = "")
      rm(x); invisible(gc())
    } else {
      omitidos <- c(omitidos, paste0(basename(f), " (no se pudo leer como CSV UTF-8)"))
    }
  }

  tabdir <- P$tables
  deriv <- if (dir.exists(tabdir)) list.files(tabdir, pattern = "\\.csv$",
                                              full.names = TRUE, recursive = FALSE) else character()
  for (f in deriv) {
    tam <- file.info(f)$size
    if (!is.na(tam) && tam > umbral) {
      omitidos <- c(omitidos, paste0(basename(f), " (resultado derivado > ", max_csv_mb, " MB)"))
      next
    }
    x <- tryCatch(readr::read_csv(f, show_col_types = FALSE, progress = FALSE), error = function(e) NULL)
    if (!is.null(x)) {
      readr::write_csv(x, file.path(destino, "resultados_derivados", basename(f)), na = "")
      rm(x); invisible(gc())
    }
  }

  dic <- tibble::tibble(
    campo = c("doc_id", "archivo", "titulo", "autor", "anio_documento", "periodo_historico",
              "gobierno_asociado", "partido_o_faccion", "fuente_tipo", "hash_md5", "hash_normalizado",
              "texto_raw", "texto_clean", "oracion_id", "texto", "anio_evento", "texto_norm", "tokens", "stems"),
    descripcion = c("Identificador único del documento", "Archivo de origen", "Título del documento",
                    "Autor o entidad autora", "Año del documento", "Periodo histórico asignado",
                    "Gobierno asociado al año", "Partido o facción, si consta", "Tipo de fuente",
                    "Hash del archivo o contenido original", "Hash de texto normalizado para deduplicación",
                    "Texto extraído antes de la limpieza", "Texto luego de las reglas de limpieza",
                    "Número de oración dentro del documento", "Oración segmentada",
                    "Año explícito detectado en la oración o año documental como respaldo",
                    "Texto normalizado para comparación", "Tokens filtrados y negaciones marcadas",
                    "Raíces obtenidas mediante stemming español")
  )
  readr::write_csv(dic, file.path(destino, "diccionario_corpus.csv"), na = "")

  files <- list.files(destino, recursive = TRUE, full.names = TRUE, all.files = FALSE)
  files <- files[!dir.exists(files)]
  manifiesto <- tibble::tibble(
    archivo = substring(files, nchar(normalizePath(destino, winslash = "/", mustWork = FALSE)) + 2L),
    bytes = as.numeric(file.info(files)$size),
    filas_csv = NA_integer_
  )
  if (length(omitidos)) {
    manifiesto <- dplyr::bind_rows(manifiesto,
                                   tibble::tibble(archivo = paste0("NO_EXPORTADO: ", omitidos), bytes = NA_real_, filas_csv = NA_integer_))
  }
  readr::write_csv(manifiesto, file.path(destino, "manifiesto.csv"), na = "")

  readme <- c("# Dataset maestro BSXXII", "",
              paste0("Generado: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S")), "",
              "## Contenido", "- documentos_preprocesados.csv: una fila por documento, con textos originales y limpios.",
              "- oraciones_preprocesadas.csv: oraciones, año detectado, tokens y raíces.",
              "- dataset_maestro_oraciones.csv: corpus plano con metadatos documentales; una fila por oración.",
              "- datos_estructurados/: copias de CSV tabulares de data_raw.",
              "- resultados_derivados/: tablas analíticas de outputs/tables.",
              "- diccionario_corpus.csv: definición de campos.", "- manifiesto.csv: archivos exportados y archivos omitidos.", "",
              "## Memoria y tamaño", "Por defecto el corpus por oración NO repite texto_raw ni texto_clean; ambos se conservan una sola vez por documento. Para incluirlos repetidos use incluir_texto_completo_en_corpus=TRUE, con mayor consumo de RAM y disco.",
              paste0("Los CSV de data_raw y outputs/tables mayores a ", max_csv_mb, " MB se omiten de la copia portable y se registran en manifiesto.csv; los originales no se modifican."), "",
              "## Políticas", "- No se imputan votos, cifras económicas ni eventos ausentes.",
              "- Los datos sintéticos se excluyen.", "- Fuentes tabulares y resultados derivados permanecen separados.",
              "- El corpus no sustituye los CSV fuente ni SQLite.", "")
  writeLines(readme, file.path(destino, "README.md"), useBytes = TRUE)

  zip_path <- file.path(P$clean, "dataset_maestro.zip")
  if (file.exists(zip_path)) unlink(zip_path)
  zip_files <- list.files(destino, recursive = TRUE, full.names = TRUE, all.files = FALSE)
  zip_files <- zip_files[!dir.exists(zip_files)]
  oldwd <- getwd(); on.exit(setwd(oldwd), add = TRUE)
  setwd(P$clean)
  utils::zip(zipfile = zip_path,
             files = file.path("dataset_maestro", substring(zip_files, nchar(destino) + 2L)),
             flags = "-r6X")
  setwd(oldwd)
  log_msg("Dataset maestro exportado: ", destino, " | ZIP: ", zip_path,
          " | documentos: ", n_docs, " | oraciones: ", n_ors,
          " | CSV omitidos por tamaño/lectura: ", length(omitidos))
  invisible(list(path = destino, zip = zip_path, documentos = n_docs,
                 oraciones = n_ors, omitidos = omitidos))
}
