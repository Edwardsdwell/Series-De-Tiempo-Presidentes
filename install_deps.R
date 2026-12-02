paquetes <- c(
  "dplyr", "tidyr", "purrr", "stringr", "tibble", "readr", "ggplot2",
  "pdftools", "readtext", "officer", "quanteda", "SnowballC", "stringi",
  "forecast", "mclust", "dbscan", "DBI", "RSQLite", "plumber", "callr",
  "jsonlite", "plotly", "htmlwidgets", "Matrix"
)
faltantes <- paquetes[!vapply(paquetes, requireNamespace, logical(1), quietly = TRUE)]
if (length(faltantes)) {
  install.packages(faltantes, repos = "https://cloud.r-project.org", dependencies = TRUE)
}
no_instalados <- paquetes[!vapply(paquetes, requireNamespace, logical(1), quietly = TRUE)]
if (length(no_instalados)) {
  stop("No se pudieron instalar estos paquetes: ", paste(no_instalados, collapse = ", "), call. = FALSE)
}
message("Dependencias verificadas: ", length(paquetes), " paquetes.")
