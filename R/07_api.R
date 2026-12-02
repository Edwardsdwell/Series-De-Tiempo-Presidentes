if (!exists("P", inherits = TRUE)) source(file.path(Sys.getenv("BOL_PROJ", getwd()), "R", "00_utils.R"), encoding = "UTF-8")
source(file.path(Sys.getenv("BOL_PROJ", getwd()), "R", "08_dataset_formal.R"), encoding = "UTF-8")
JOB <- new.env()

seguro <- function(x) {
  x <- basename(gsub("\\\\", "/", as.character(x)))
  x <- gsub("[^A-Za-z0-9._ ()-]", "_", x)
  trimws(x)
}

`%||%` <- function(x, y) if (is.null(x) || !length(x)) y else x
MAX_UPLOAD_BYTES <- 25 * 1024^2
EXTENSIONES_PERMITIDAS <- c("pdf", "doc", "docx", "txt", "md", "csv", "json")

tail_log <- function(path, n = 160L, max_bytes = 256 * 1024) {
  if (!file.exists(path)) return(character())
  n <- suppressWarnings(as.integer(n))
  if (is.na(n)) n <- 160L
  n <- max(1L, min(500L, n))
  size <- file.info(path)$size
  if (is.na(size) || size <= 0) return(character())
  con <- file(path, open = "rb")
  on.exit(close(con), add = TRUE)
  inicio <- max(0, size - max_bytes)
  seek(con, where = inicio, origin = "start")
  raw <- readBin(con, what = "raw", n = min(max_bytes, size - inicio))
  txt <- rawToChar(raw)
  enc <- iconv(txt, from = "UTF-8", to = "UTF-8", sub = "")
  if (is.na(enc)) enc <- ""
  lineas <- strsplit(enc, "\\r?\\n", perl = TRUE)[[1]]
  if (inicio > 0 && length(lineas)) lineas <- lineas[-1]
  utils::tail(lineas, n)
}

#* @get /
function(res) {
  res$status <- 302
  res$setHeader("Location", "/ui/")
  ""
}

#* @serializer unboxedJSON
#* @get /api/estado
function() {
  corr <- !is.null(JOB$p) && JOB$p$is_alive()
  pa <- file.path(P$logs, "paso_actual.txt")
  archivos_raw <- list.files(P$raw, "\\.(pdf|docx?|txt|md|csv|json)$", ignore.case = TRUE, full.names = TRUE, recursive = TRUE)
  archivos_raw <- archivos_raw[!grepl("(^|/)sintetico(/|$)", tolower(normalizePath(archivos_raw, winslash = "/", mustWork = FALSE)))]
  carpetas_derivadas <- c("outputs", "output", "results", "resultados", "tables", "tablas", "reports", "reportes", "logs", "log", "cache", "snapshots", "snapshot", "data_clean", "data_cleaned", "data_processed", "processed", "clean")
  norm_raw <- tolower(normalizePath(archivos_raw, winslash = "/", mustWork = FALSE))
  rel_raw <- sub(paste0("^", tolower(normalizePath(P$raw, winslash = "/", mustWork = FALSE)), "/?"), "", norm_raw)
  archivos_raw <- archivos_raw[!vapply(strsplit(rel_raw, "/", fixed = TRUE), function(parts) any(parts %in% carpetas_derivadas), logical(1))]
  archivos_raw <- archivos_raw[!tolower(basename(archivos_raw)) %in% c("mineria-texto-data.js", "mineria-texto.json", "atlas-data.js", "extraccion-data.js", "docs.rds", "oraciones.rds", "bolivia_dataset.sqlite", "pipeline.log", "bg_stdout.txt")]
  reserved <- c("gobiernos", "elecciones", "contexto_regional", "metadatos", "partidos_destino", "01_electoral_sucesion", "02_economia_fiscal", "03_conflictividad_social", "04_documentos_fuentes", "05_territorio_demografia", "06_eventos_macroshock", "07_orientacion_presidencial", "08_conflictos_belicos", "09_conflicto_gobiernos", "serie_anual_bolivia_1825_1925", "serie_anual_bolivia_1925_2026", "elecciones_fuentes_y_validacion", "frecuencia_palabras", "tfidf_top", "sentimiento_anual", "sentimiento_por_documento", "sentimiento_clasificaciones", "sentimiento_lexico", "sentimiento_muestras_negativas", "sentimiento_muestras_positivas", "calidad_extraccion", "reglas_limpieza", "mineria_texto", "mineria_textual")
  archivos_raw <- archivos_raw[!grepl("\\.csv$", archivos_raw, ignore.case = TRUE) | !tolower(tools::file_path_sans_ext(basename(archivos_raw))) %in% reserved]
  list(
    corriendo = corr,
    paso = if (file.exists(pa)) trimws(paste(readLines(pa, warn = FALSE), collapse = "")) else "",
    db_configurada = file.exists(file.path(P$clean, "bolivia_dataset.sqlite")),
    n_docs_raw = length(archivos_raw),
    tablas = { z <- tools::file_path_sans_ext(list.files(P$tables, "\\.csv$")); z[!grepl("^sqlite_", z)] },
    graficos = list.files(P$plots, "\\.png$"),
    interactivos = list.files(P$rep, "\\.html$")
  )
}

#* @serializer unboxedJSON
#* @post /api/ejecutar
function(pasos = "1,2,3,4,5,6,7,8,9,10", sintetico = "false") {
  if (!is.null(JOB$p) && JOB$p$is_alive()) return(list(ok = FALSE, mensaje = "Ya hay una ejecución en curso"))
  ps <- unique(as.integer(strsplit(pasos, ",", fixed = TRUE)[[1]]))
  ps <- ps[!is.na(ps) & ps %in% 1:10]
  if (!length(ps)) return(list(ok = FALSE, mensaje = "Selecciona al menos un paso válido (1–10)."))
  sint <- tolower(sintetico) == "true"
  JOB$p <- callr::r_bg(function(proj, ps, sint) {
    Sys.setenv(BOL_PROJ = proj)
    setwd(proj)
    source("run_pipeline.R", encoding = "UTF-8")
    run_pipeline(ps, sint)
  }, args = list(PROJ, ps, sint), stdout = file.path(P$logs, "bg_stdout.txt"), stderr = "2>&1")
  list(ok = TRUE, mensaje = paste("Pasos en ejecución:", paste(ps, collapse = ",")))
}

#* @serializer unboxedJSON
#* @get /api/logs
function(n = 150) {
  f <- file.path(P$logs, "pipeline.log")
  list(lineas = as.list(tail_log(f, n)))
}

#* @serializer unboxedJSON
#* @post /api/subir
#* @parser octet
function(req, nombre = "documento.bin") {
  tryCatch({
    cl <- suppressWarnings(as.numeric(req$headers[["content-length"]] %||% req$HTTP_CONTENT_LENGTH))
    if (length(cl) && is.finite(cl[1]) && cl[1] > MAX_UPLOAD_BYTES) {
      stop("Archivo demasiado grande. Límite: 25 MB.")
    }
    body <- req$body
    if (!is.raw(body) || !length(body)) stop("El archivo llegó vacío o el cuerpo no se pudo leer.")
    if (length(body) > MAX_UPLOAD_BYTES) stop("Archivo demasiado grande. Límite: 25 MB.")
    fname <- seguro(nombre)
    if (!nzchar(fname) || fname %in% c(".", "..")) stop("Nombre de archivo no válido.")
    ext <- tolower(tools::file_ext(fname))
    if (!ext %in% EXTENSIONES_PERMITIDAS) stop("Tipo de archivo no permitido.")
    dest <- file.path(P$raw, fname)
    if (file.exists(dest)) stop("Ya existe un archivo con ese nombre. No se sobrescribió; renómbralo o reemplázalo manualmente.")
    writeBin(body, dest)
    bytes <- file.size(dest)
    if (is.na(bytes) || bytes != length(body)) {
      unlink(dest)
      stop("La escritura quedó incompleta.")
    }
    list(ok = TRUE, archivo = basename(dest), bytes = bytes)
  }, error = function(e) list(ok = FALSE, mensaje = conditionMessage(e)))
}

#* @get /api/tabla
function(nombre, n = 300) {
  nombre <- tools::file_path_sans_ext(seguro(nombre))
  f <- file.path(P$tables, paste0(nombre, ".csv"))
  if (!file.exists(f)) return(list(error = "No existe"))
  n <- suppressWarnings(as.integer(n))
  if (is.na(n)) n <- 300L
  n <- max(1L, min(500L, n))
  utils::head(readr::read_csv(f, show_col_types = FALSE, progress = FALSE), n)
}

#* @serializer unboxedJSON
#* @post /api/dataset/construir
function() {
  tryCatch({
    p <- formalizar_dataset()
    list(ok = TRUE, mensaje = paste("Dataset SQLite actualizado:", p))
  }, error = function(e) list(ok = FALSE, mensaje = conditionMessage(e)))
}

#* @serializer unboxedJSON
#* @post /api/politica/actualizar
function() {
  tryCatch({
    node <- Sys.which("node")
    if (!nzchar(node)) stop("Node.js 20 o superior es necesario para actualizar el radar.")
    script <- file.path(PROJ, "tools", "scrape_politica.mjs")
    salida <- system2(node, shQuote(script), stdout = TRUE, stderr = TRUE)
    status <- attr(salida, "status")
    if (!is.null(status) && status != 0) stop(paste(utils::tail(salida, 3), collapse = " "))
    list(ok = TRUE, mensaje = utils::tail(salida, 1))
  }, error = function(e) list(ok = FALSE, mensaje = conditionMessage(e)))
}

#* @serializer unboxedJSON
#* @post /api/atlas/reconstruir
function() {
  tryCatch({
    node <- Sys.which("node")
    if (!nzchar(node)) stop("Node.js 20 o superior es necesario para reconstruir el snapshot.")
    salida <- system2(node, shQuote(file.path(PROJ, "tools", "build_atlas_snapshot.mjs")), stdout = TRUE, stderr = TRUE)
    if (!is.null(attr(salida, "status"))) stop(paste(utils::tail(salida, 2), collapse = " "))
    list(ok = TRUE, mensaje = utils::tail(salida, 1))
  }, error = function(e) list(ok = FALSE, mensaje = conditionMessage(e)))
}
