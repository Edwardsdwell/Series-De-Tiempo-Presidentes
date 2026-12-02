if (.Platform$OS.type == "windows") try(Sys.setlocale("LC_CTYPE", "English_United States.1252"), silent = TRUE)
source(file.path("R", "00_utils.R"), encoding = "UTF-8")
for (f in list.files("R", "^0[1-6].*\\.R$", full.names = TRUE)) source(f, encoding = "UTF-8")
source("R/08_dataset_formal.R", encoding = "UTF-8")
source("R/09_mineria_textual.R", encoding = "UTF-8")
source("R/10_dataset_maestro.R", encoding = "UTF-8")
source("R/11_conflictos_belicos.R", encoding = "UTF-8")

PASOS <- list(`1` = function(s) paso_01(sintetico = s), `2` = function(s) paso_02(), `3` = function(s) paso_03(),
              `4` = function(s) paso_04(), `5` = function(s) paso_05(), `6` = function(s) paso_06(), `7` = function(s) formalizar_dataset(), `8` = function(s) paso_08(), `9` = function(s) exportar_dataset_maestro(),
              `10` = function(s) paso_10_conflictos_belicos())
NOMBRES <- c("01 ingesta y preprocesamiento", "02 gestiones y pesos factuales", "03 series de tiempo y partidos",
             "04 ganadores esperados vs reales", "05 anomalias GMM/LOF", "06 predicciones y escenarios", "07 dataset formal SQLite", "08 minerÃ­a de texto", "09 exportaciÃ³n dataset maestro", "10 conflictos bÃ©licos y efectos sobre gobiernos")

run_pipeline <- function(pasos = 1:10, sintetico = FALSE) {
  set.seed(CFG$seed); log_msg("=== Pipeline: pasos ", paste(pasos, collapse = ","), " ===")
  writeLines(as.character(Sys.time()), file.path(P$logs, "inicio.txt"))
  fallidos <- integer()
  dependencias <- list(
    `2` = 1L,
    `3` = 1:2,
    `4` = 1:3,
    `5` = 1:3,
    `6` = c(1:3, 5L),
    `7` = 1:6,
    `8` = 1:2,
    `9` = 1:8,
    `10` = integer()
  )
  seleccionados <- sort(unique(as.integer(pasos)))
  invalidos <- seleccionados[is.na(seleccionados) | !seleccionados %in% 1:10]
  if (length(invalidos)) stop("Pasos no vÃ¡lidos: ", paste(invalidos, collapse = ", "))
  faltantes <- unique(unlist(lapply(as.character(seleccionados), function(k) {
    setdiff(dependencias[[k]], seleccionados)
  }), use.names = FALSE))
  if (length(faltantes)) {
    stop("SelecciÃ³n incompleta. Incluye tambiÃ©n los pasos previos: ",
      paste(sort(faltantes), collapse = ", "),
      ". Esto evita mezclar resultados nuevos con resultados antiguos.")
  }
  pasos <- seleccionados
  for (p in pasos) {
    writeLines(NOMBRES[p], file.path(P$logs, "paso_actual.txt"))
    deps <- dependencias[[as.character(p)]]
    bloqueado <- length(deps) > 0 && any(deps %in% fallidos)
    if (bloqueado) {
      log_msg("OMITIDO ", NOMBRES[p], ": fallÃ³ un paso seleccionado del que depende; se evita usar resultados antiguos.", level = "WARN")
      fallidos <- c(fallidos, p)
      next
    }
    ok <- safe_step(NOMBRES[p], function() PASOS[[as.character(p)]](sintetico))
    if (!isTRUE(ok)) fallidos <- c(fallidos, p)
  }
  if (length(fallidos)) log_msg("Resumen: pasos fallidos/omitidos = ", paste(fallidos, collapse = ", "), ". No se deben interpretar snapshots como corrida Ã­ntegra.", level = "WARN")
  writeLines("", file.path(P$logs, "paso_actual.txt")); log_msg("=== Pipeline terminado ===")
}
if (sys.nframe() == 0) {
  a <- commandArgs(TRUE); pa <- sub("--pasos=", "", a[grepl("^--pasos=", a)])
  run_pipeline(if (length(pa)) as.integer(strsplit(pa, ",")[[1]]) else 1:10, sintetico = "--sintetico" %in% a)
}
