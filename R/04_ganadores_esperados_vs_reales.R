if (!exists("P")) source(file.path("R", "00_utils.R"))
req_pkgs(c("forecast"))

FORM <- gano ~ prev_share + delta_prev + incumbente + incumbente_racha + incumbente_conflicto + frag_opos
enp_de <- function(s) if (length(s) == 0 || sum(s) == 0) NA_real_ else 1 / sum((s / sum(s))^2)

construir_features <- function(el, panel) {
  elecs <- sort(unique(el$anio))
  gan <- el |> dplyr::group_by(anio) |> dplyr::slice_max(share, n = 1, with_ties = FALSE) |> dplyr::ungroup() |>
    dplyr::select(anio, ganador = partido)
  gan$racha <- sapply(seq_len(nrow(gan)), function(i) { r <- 1; while (i - r >= 1 && gan$ganador[i - r] == gan$ganador[i]) r <- r + 1; r })
  purrr::map_dfr(seq_along(elecs)[-1], function(i) {
    t <- elecs[i]; cur <- dplyr::filter(el, anio == t); prev <- dplyr::filter(el, anio == elecs[i - 1])
    prev2 <- if (i > 2) dplyr::filter(el, anio == elecs[i - 2]) else prev[0, ]
    wp <- gan$ganador[i - 1]; rp <- gan$racha[i - 1]
    win <- (t - 4):(t - 1); pw <- panel[panel$anio %in% win, ]
    conf <- mean(pw$share_conflictividad_social, na.rm = TRUE); conf <- ifelse(is.nan(conf), 0, conf)
    cur |> dplyr::mutate(
      gano = as.integer(partido == gan$ganador[i]),
      prev_share = prev$share[match(partido, prev$partido)] |> tidyr::replace_na(0),
      prev2_share = prev2$share[match(partido, prev2$partido)] |> tidyr::replace_na(0),
      delta_prev = prev_share - prev2_share, incumbente = as.integer(partido == wp),
      incumbente_racha = incumbente * rp, incumbente_conflicto = incumbente * conf,
      frag_opos = enp_de(prev$share[prev$partido != wp]), enp_prev = enp_de(prev$share)) |>
      dplyr::select(anio, partido, share, gano, prev_share, delta_prev, incumbente, incumbente_racha,
                    incumbente_conflicto, frag_opos, enp_prev)
  })
}

ajustar_predecir <- function(tr, te) {
  m <- tryCatch(suppressWarnings(glm(FORM, data = tr, family = binomial)), error = function(e) NULL)
  p <- if (!is.null(m)) suppressWarnings(predict(m, te, type = "response")) else NULL
  if (is.null(p) || any(!is.finite(p))) {
    m <- suppressWarnings(glm(gano ~ prev_share, data = tr, family = binomial)); p <- predict(m, te, type = "response")
  }
  p / sum(p)
}

paso_04 <- function() {
  el <- leer_base("elecciones"); panel <- leer_tabla("series_anuales"); set.seed(CFG$seed)
  if (is.null(el) || !all(c("anio", "partido", "share") %in% names(el)) || !nrow(el)) {
    log_msg("Sin data_raw/elecciones.csv con anio, partido y share: se omite la validación de ganadores; no se imputan votos ni candidatos.", level = "WARN")
    stale <- c("ganadores_modelo_detalle", "ganadores_esperados_vs_reales", "metricas_modelo_ganadores", "calibracion_ganadores", "divergencias", "validacion_series")
    unlink(file.path(P$tables, paste0(stale, c(".csv"))), force = TRUE)
    unlink(file.path(P$tables, paste0(stale, c(".rds"))), force = TRUE)
    unlink(file.path(P$plots, c("04_prob_ganador_observado.png", "04_calibracion.png")), force = TRUE)
    return(invisible(list(omitido = TRUE, motivo = "No hay una serie electoral verificable.")))
  }
  d <- construir_features(el, panel); elecs <- sort(unique(d$anio))
  if (length(elecs) <= CFG$min_train_elecciones) {
    log_msg("Paso 04 omitido: hay ", length(elecs), " contienda(s) verificadas; se requieren más de ", CFG$min_train_elecciones, " para validación temporal. No se ajusta ni se inventa un modelo.", level = "WARN")
    stale <- c("ganadores_modelo_detalle", "ganadores_esperados_vs_reales", "metricas_modelo_ganadores", "calibracion_ganadores", "divergencias", "validacion_series")
    unlink(file.path(P$tables, paste0(stale, ".csv")), force = TRUE); unlink(file.path(P$tables, paste0(stale, ".rds")), force = TRUE)
    return(invisible(list(omitido = TRUE, motivo = "Insuficientes elecciones para validación temporal")))
  }
  res <- purrr::map_dfr(c("expanding", "rolling"), function(esq) purrr::map_dfr(seq_along(elecs), function(i) {
    if (i <= CFG$min_train_elecciones) return(NULL)
    ini <- if (esq == "rolling") max(1, i - CFG$ventana_rolling) else 1
    tr <- dplyr::filter(d, anio %in% elecs[ini:(i - 1)]); te <- dplyr::filter(d, anio == elecs[i])
    if (sum(tr$gano) < 3 || nrow(te) < 2) return(NULL)
    te$prob <- tryCatch(ajustar_predecir(tr, te), error = function(e) rep(NA_real_, nrow(te)))
    te$esquema <- esq; te
  }))
  if (!nrow(res)) stop("Pocas elecciones para validar (min_train_elecciones)")

  comp <- res |> dplyr::group_by(esquema, anio) |> dplyr::summarise(
    observado = partido[gano == 1], esperado = partido[which.max(prob)], prob_esperado = max(prob),
    prob_observado = prob[gano == 1], acierto = observado == esperado,
    margen_esperado = sort(prob, TRUE)[1] - sort(prob, TRUE)[2], .groups = "drop")
  base <- d |> dplyr::group_by(anio) |> dplyr::summarise(
    b_persist = partido[incumbente == 1][1] == partido[gano == 1], b_prevmax = partido[which.max(prev_share)] == partido[gano == 1], .groups = "drop") |>
    dplyr::filter(anio %in% comp$anio)
  met <- res |> dplyr::group_by(esquema) |> dplyr::summarise(brier = mean((prob - gano)^2, na.rm = TRUE), n_candidaturas = dplyr::n(), .groups = "drop") |>
    dplyr::left_join(comp |> dplyr::group_by(esquema) |> dplyr::summarise(
      n_elecciones = dplyr::n(), accuracy_top1 = mean(acierto), logloss = mean(-log(pmax(prob_observado, 1e-4))), .groups = "drop"), by = "esquema") |>
    dplyr::mutate(acc_base_persistencia = mean(base$b_persist, na.rm = TRUE), acc_base_mayor_apoyo_previo = mean(base$b_prevmax, na.rm = TRUE))
  cal <- res |> dplyr::mutate(bin = cut(prob, breaks = seq(0, 1, 0.1), include.lowest = TRUE)) |>
    dplyr::group_by(esquema, bin) |> dplyr::summarise(prob_media = mean(prob), frec_observada = mean(gano), n = dplyr::n(), .groups = "drop")

  ctxcols <- intersect(c("guerra_global", "depresion_global", "guerra_fria", "crisis_deuda_regional", "boom_materias_primas", "pandemia",
                         "guerra_regional_bolivia", "dictaduras_cono_sur", "ola_izquierda_regional"), names(panel))
  div <- comp |> dplyr::filter(!acierto) |> dplyr::rowwise() |> dplyr::mutate(
    shocks_exogenos = { w <- panel[panel$anio %in% (anio - 3):anio, ctxcols, drop = FALSE]
    paste(names(which(colSums(w, na.rm = TRUE) > 0)), collapse = "; ") },
    lectura_tentativa = dplyr::case_when(
      nzchar(shocks_exogenos) ~ "posible ruptura por shock exógeno (contexto regional/mundial)",
      prob_observado < 0.10 ~ "señal débil en variables previas: movilización/otros factores no capturados en texto",
      TRUE ~ "resultado cercano: margen bajo entre esperado y observado")) |> dplyr::ungroup()

  vs <- NULL
  if (CFG$tscv) vs <- tryCatch({
    y <- ts(panel$share_conflictividad_social[panel$anio <= max(panel$anio[panel$tiene_texto])], start = CFG$anio_ini)
    ini <- min(60, floor(length(y) / 2))
    e1 <- forecast::tsCV(y, function(x, h) forecast::forecast(forecast::auto.arima(x, approximation = TRUE), h = h), h = 1, initial = ini)
    e0 <- forecast::tsCV(y, forecast::naive, h = 1, initial = ini)
    dmp <- tryCatch(forecast::dm.test(na.omit(e1), na.omit(e0), h = 1)$p.value, error = function(e) NA_real_)
    tibble::tibble(modelo = c("auto.arima", "naive"), rmse = c(sqrt(mean(e1^2, na.rm = TRUE)), sqrt(mean(e0^2, na.rm = TRUE))),
                   mae = c(mean(abs(e1), na.rm = TRUE), mean(abs(e0), na.rm = TRUE)), p_valor_diebold_mariano = c(dmp, NA))
  }, error = function(e) { log_msg("tsCV omitido: ", conditionMessage(e), level = "WARN"); NULL })

  save_tbl(res, "ganadores_modelo_detalle"); save_tbl(comp, "ganadores_esperados_vs_reales"); save_tbl(met, "metricas_modelo_ganadores")
  save_tbl(cal, "calibracion_ganadores"); save_tbl(div, "divergencias")
  if (!is.null(vs)) save_tbl(vs, "validacion_series")

  save_plot(ggplot(comp, aes(anio, prob_observado, colour = esquema)) + geom_line() + geom_point(aes(shape = acierto)) +
              geom_hline(yintercept = 0.5, linetype = 2) + labs(title = "Probabilidad que el modelo asignaba al ganador real", x = NULL, y = "P(ganador observado)") +
              theme_minimal(), "04_prob_ganador_observado")
  save_plot(ggplot(cal, aes(prob_media, frec_observada, colour = esquema, size = n)) + geom_abline(linetype = 2) + geom_point() +
              labs(title = "Calibración (predicho vs. frecuencia observada)", x = "Probabilidad media predicha", y = "Frecuencia observada") + theme_minimal(), "04_calibracion")

  writeLines(c("# Justificación del método (módulo 04)", "",
               "**Objetivo.** Contrastar el desenlace observado con el que habría esperado un modelo que solo ve información previa a cada elección.", "",
               "**Modelo.** Regresión logística de 'ganó' por candidatura con: apoyo previo, cambio de apoyo, condición de oficialista, racha en el poder, interacción oficialista×conflictividad documentada (ventana de 4 años previos) y fragmentación de la oposición. Las probabilidades se normalizan por elección.", "",
               "**Selección y validación.** Validación temporal estricta (expanding y rolling window): cada elección se predice con modelos entrenados únicamente con elecciones anteriores; no hay fuga de información. Se reportan exactitud top-1, Brier, log-loss, calibración por deciles y dos líneas base (persistencia del ganador previo y mayor apoyo previo). Series anuales: validacióntemporal rolling-origin (`tsCV`) de auto.arima frente a ingenuo con test de Diebold-Mariano.", "",
               "**Supuestos y limitaciones.** Pocas elecciones y variables resumen -> intervalos amplios; los modelos no capturan movilización, fraude/anomalías de registro, golpes ni cambios de régimen; la lectura de divergencias es una clasificación por reglas, no una inferencia causal. Con datos sintéticos los resultados son solo demostrativos."),
             file.path(P$out, "justificacion_metodo.md"))
  invisible(comp)
}
if (sys.nframe() == 0) paso_04()
