suppressPackageStartupMessages(library(readr))
f <- read_csv('data_raw/elecciones.csv',show_col_types=FALSE)
stopifnot(all(c('contienda','anio','organizacion','votos','votos_validos','porcentaje','vuelta','fuente','partido','share','metricas_elegibles') %in% names(f)))
stopifnot(!anyDuplicated(paste(f$contienda,f$vuelta,f$organizacion)))
for (key in unique(paste(f$contienda,f$vuelta))) { x <- f[paste(f$contienda,f$vuelta)==key,]; stopifnot(length(unique(x$votos_validos))==1); stopifnot(sum(x$votos)==unique(x$votos_validos)); stopifnot(abs(sum(x$porcentaje)-100)<0.02); stopifnot(all(x$porcentaje>=0 & x$porcentaje<=100)); stopifnot(all(nzchar(x$fuente))); stopifnot(all(x$share >= 0 & x$share <= 1)); stopifnot(abs(sum(x$share)-1)<0.0002) }
message('ValidaciÃ³n electoral OK: denominadores, suma de votos, porcentaje, fuente y claves Ãºnicas.')
