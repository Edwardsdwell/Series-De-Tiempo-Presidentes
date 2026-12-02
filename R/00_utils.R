PROJ <- normalizePath(Sys.getenv("BOL_PROJ", getwd()), winslash = "/")
P <- list(raw = file.path(PROJ, "data_raw"), clean = file.path(PROJ, "data_clean"),
          out = file.path(PROJ, "outputs"), plots = file.path(PROJ, "outputs", "plots"),
          tables = file.path(PROJ, "outputs", "tables"), logs = file.path(PROJ, "outputs", "logs"),
          rep = file.path(PROJ, "reports"), sql = file.path(PROJ, "sql"))
invisible(lapply(P, dir.create, showWarnings = FALSE, recursive = TRUE))

CFG <- list(
  anio_ini = 1825L, anio_fin = as.integer(format(Sys.Date(), "%Y")), seed = 2026L,
  lambda_decay = 0.01,
  w_tipo = c(hecho_acto = 1.0, consecuencia_documentada = 1.2, discurso = 0.3),
  w_fuente = c(decreto = 1.0, acta = 1.0, ley = 1.0, cronica = 0.7, analisis_historico = 0.6,
               ensayo = 0.5, programa_gobierno = 0.4, otro = 0.5),
  respaldo_max = 2.5,
  min_train_elecciones = 8L, ventana_rolling = 10L, ventana_vigencia = 8L,
  anom_q = 0.05, lof_k = 8L, gmm_G = 1:6,
  n_sim = 1000L, umbral_entrante = 0.10, h_elecciones = 3L,
  tscv = TRUE
)

PERIODOS <- tibble::tribble(~ini, ~fin, ~periodo,
  1825, 1879, "Fundacional y caudillismo", 1880, 1899, "Oligarquia conservadora",
  1900, 1919, "Liberal", 1920, 1935, "Republicano y Guerra del Chaco",
  1936, 1951, "Socialismo militar y reordenamiento", 1952, 1963, "Revolucion Nacional",
  1964, 1981, "Regimenes militares", 1982, 2005, "Democracia pactada",
  2006, 2019, "Estado Plurinacional / Proceso de cambio", 2020, 2100, "Recomposicion contemporanea")
periodo_de <- function(a) vapply(a, function(x) {
  i <- which(PERIODOS$ini <= x & x <= PERIODOS$fin)
  if (is.na(x) || !length(i)) NA_character_ else PERIODOS$periodo[i[1]] }, "")

SIGLAS <- c("MNR","MAS","ADN","MIR","UCS","CONDEPA","NFR","FSB","PIR","POR","COB","CSUTCB",
            "CIDOB","YPFB","COMIBOL","FMI","CNE","TCP","CC","MSM","UN","PDC","APB","ONU","OEA","CAF")

req_pkgs <- function(pk) {
  miss <- pk[!vapply(pk, requireNamespace, logical(1), quietly = TRUE)]
  if (length(miss)) stop("Faltan paquetes: ", paste(miss, collapse = ", "),
                         ". Ejecute source('install_deps.R')", call. = FALSE)
  invisible(lapply(pk, function(p) suppressPackageStartupMessages(library(p, character.only = TRUE))))
}
req_pkgs(c("dplyr", "tidyr", "purrr", "stringr", "tibble", "readr", "ggplot2"))

log_msg <- function(..., level = "INFO") {
  line <- sprintf("%s [%s] %s", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), level, paste0(...))
  cat(line, "\n")
  cat(line, "\n", file = file.path(P$logs, "pipeline.log"), append = TRUE, sep = "")
}
safe_step <- function(nombre, fn) {
  tryCatch({ log_msg("INICIO ", nombre); fn(); log_msg("FIN ", nombre); TRUE },
           error = function(e) { log_msg("ERROR ", nombre, ": ", conditionMessage(e), level = "ERROR"); FALSE })
}

db_con <- function() NULL
db_init <- function(con) invisible(FALSE)
db_save <- function(df, name) invisible(FALSE)
db_ingest_docs <- function(docs, oraciones) invisible(FALSE)

save_tbl <- function(df, name) {
  saveRDS(df, file.path(P$tables, paste0(name, ".rds")))
  readr::write_csv(df, file.path(P$tables, paste0(name, ".csv"))); db_save(df, name); invisible(df)
}
leer_tabla <- function(name) {
  f <- file.path(P$tables, paste0(name, ".rds"))
  if (!file.exists(f)) stop("Falta la tabla '", name, "'. Ejecute el paso previo.")
  readRDS(f)
}
save_plot <- function(p, name, w = 9, h = 5)
  ggplot2::ggsave(file.path(P$plots, paste0(name, ".png")), p, width = w, height = h, dpi = 120)
leer_base <- function(nombre) {
  for (f in c(file.path(P$raw, paste0(nombre, ".csv")), file.path(P$raw, "sintetico", paste0(nombre, ".csv"))))
    if (file.exists(f)) return(readr::read_csv(f, show_col_types = FALSE))
  NULL
}
gobierno_de <- function(anio) {
  g <- leer_base("gobiernos"); if (is.null(g)) return(rep(NA_character_, length(anio)))
  out <- g$gobierno_id[pmax(findInterval(anio, g$ini), 1)]
  out[is.na(anio) | anio < min(g$ini) | anio > max(g$fin)] <- NA; out
}
