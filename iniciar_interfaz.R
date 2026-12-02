archivo_actual <- tryCatch(sys.frame(1)$ofile, error = function(e) NULL)
if (is.null(archivo_actual) || !nzchar(archivo_actual)) {
  argumentos <- commandArgs(trailingOnly = FALSE)
  archivo_arg <- grep("^--file=", argumentos, value = TRUE)
  if (length(archivo_arg)) archivo_actual <- sub("^--file=", "", archivo_arg[1])
}
directorios <- unique(c(
  getwd(),
  if (!is.null(archivo_actual) && nzchar(archivo_actual)) dirname(normalizePath(archivo_actual, winslash = "/", mustWork = FALSE)),
  dirname(getwd()),
  dirname(dirname(getwd()))
))
raiz <- NULL
for (inicio in directorios) {
  actual <- normalizePath(inicio, winslash = "/", mustWork = FALSE)
  for (i in 0:6) {
    candidato <- actual
    if (i > 0) for (j in seq_len(i)) candidato <- dirname(candidato)
    if (file.exists(file.path(candidato, "R", "00_utils.R")) &&
        file.exists(file.path(candidato, "R", "07_api.R")) &&
        file.exists(file.path(candidato, "app", "index.html"))) {
      raiz <- candidato
      break
    }
  }
  if (!is.null(raiz)) break
}
if (is.null(raiz)) {
  stop("No se encontro la carpeta del proyecto. Debe contener R/00_utils.R, R/07_api.R y app/index.html.", call. = FALSE)
}
raiz <- normalizePath(raiz, winslash = "/", mustWork = TRUE)
setwd(raiz)
Sys.setenv(BOL_PROJ = raiz)
utils_env <- new.env(parent = globalenv())
tryCatch(
  source(file.path(raiz, "R", "00_utils.R"), local = utils_env, encoding = "UTF-8"),
  error = function(e) stop(
    "No se pudo cargar R/00_utils.R. Detalle: ", conditionMessage(e), call. = FALSE
  )
)
if (!exists("req_pkgs", envir = utils_env, inherits = FALSE)) {
  stop("R/00_utils.R no definio req_pkgs(). Reemplaza el archivo por la version corregida.", call. = FALSE)
}
list2env(as.list(utils_env, all.names = TRUE), envir = .GlobalEnv)
req_pkgs(c("plumber", "callr", "jsonlite"))
api <- plumber::pr(file.path(raiz, "R", "07_api.R"))
api <- plumber::pr_static(api, "/ui", file.path(raiz, "app"))
api <- plumber::pr_static(api, "/outputs", P$out)
api <- plumber::pr_static(api, "/reports", P$rep)
utils::browseURL("http://127.0.0.1:8000/ui/")
plumber::pr_run(api, host = "127.0.0.1", port = 8000, docs = FALSE)
