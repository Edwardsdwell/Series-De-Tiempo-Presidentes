if (!exists("P")) source(file.path("R", "00_utils.R"))
req_pkgs(c("forecast"))

rdirichlet1 <- function(alpha) {
  g <- rgamma(length(alpha), shape = pmax(alpha, 1e-6))
  g / sum(g)
}

wilson <- function(x, n, z = 1.96) {
  p <- x / n
  d <- 1 + z^2 / n
  c <- p + z^2 / (2 * n)
  a <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2))
  c((c - a) / d, (c + a) / d)
}

simular_eleccion <- function(s_prev, ganador_prev, V, E, kappa) {
  e <- min(E, V)
  inc <- rdirichlet1(s_prev * kappa) * (1 - e)
  nuevo <- if (e > 0.005) e else 0
  s <- c(inc, if (nuevo > 0) nuevo)
  nm <- c(names(s_prev), if (nuevo > 0) "NUEVO_ENTRANTE")
  names(s) <- nm
  list(
    ganador = nm[which.max(s)],
    enp = 1 / sum(s^2),
    entrante = nuevo,
    tipo = if (nm[which.max(s)] == ganador_prev) "incumbente"
    else if (nm[which.max(s)] == "NUEVO_ENTRANTE") "nuevo_entrante"
    else "otro_existente"
  )
}

plot_html <- function(p, nombre) {
  tryCatch({
    req_pkgs(c("plotly", "htmlwidgets"))
    w <- plotly::ggplotly(p)
    f <- file.path(P$rep, paste0(nombre, ".html"))
    tryCatch(
      htmlwidgets::saveWidget(w, f, selfcontained = TRUE),
      error = function(e) htmlwidgets::saveWidget(w, f, selfcontained = FALSE, libdir = "lib")
    )
  }, error = function(e) log_msg("HTML interactivo omitido (", nombre, "): ", conditionMessage(e), level = "WARN"))
}

paso_06 <- function() {
  set.seed(CFG$seed)
  el <- leer_base("elecciones")
  ev <- leer_tabla("sistema_partidos_elecciones")
  panel <- leer_tabla("series_anuales")
  h <- CFG$h_elecciones

  sc <- setdiff(grep("^share_", names(panel), value = TRUE), "share_ganador")
  pb <- panel[panel$tiene_texto, ] |>
    dplyr::mutate(bin = 5 * (anio %/% 5)) |>
    dplyr::group_by(bin) |>
    dplyr::summarise(dplyr::across(dplyr::all_of(sc), mean), .groups = "drop") |>
    dplyr::slice_tail(n = 15)

  cl <- purrr::map_dfr(sc, function(v) {
    m <- lm(pb[[v]] ~ pb$bin)
    z <- summary(m)$coefficients
    tibble::tibble(
      eje = sub("^share_", "", v),
      pendiente_por_5anios = unname(z[2, 1]) * 5,
      ee = unname(z[2, 2]) * 5,
      p_pendiente_positiva = 1 - pt(-z[2, 1] / z[2, 2], df = m$df.residual),
      nivel_actual = tail(pb[[v]], 1)
    )
  }) |>
    dplyr::arrange(dplyr::desc(p_pendiente_positiva))
  save_tbl(cl, "clivajes_emergentes")

  if (is.null(el) || !all(c("anio", "partido", "share") %in% names(el)) || !nrow(el) || !nrow(ev)) {
    log_msg("Sin cuotas de voto verificadas: se omiten fragmentación y Monte Carlo partidario. Se conserva la tendencia ideológica/partidaria de la serie curada.", level = "WARN")
    orient_path <- file.path(P$raw, "07_orientacion_presidencial.csv")
    orient <- if (file.exists(orient_path)) readr::read_csv(orient_path, show_col_types = FALSE) else tibble::tibble()
    tendencia <- tibble::tibble(
      dimension = character(), valor = character(), probabilidad = double(),
      n_historia = integer(), anio_corte = integer(), vida_media_anos = double(), metodo = character()
    )
    if (nrow(orient) && all(c("anio", "partido", "ideologia") %in% names(orient))) {
      corte <- max(orient$anio, na.rm = TRUE)
      orient <- orient |> dplyr::mutate(peso_recencia = 0.5 ^ ((corte - anio) / 12))
      tendencia <- dplyr::bind_rows(
        orient |>
          dplyr::group_by(ideologia) |>
          dplyr::summarise(probabilidad = sum(peso_recencia) / sum(orient$peso_recencia), n_historia = dplyr::n(), .groups = "drop") |>
          dplyr::transmute(dimension = "ideologia", valor = ideologia, probabilidad, n_historia),
        orient |>
          dplyr::group_by(partido) |>
          dplyr::summarise(probabilidad = sum(peso_recencia) / sum(orient$peso_recencia), n_historia = dplyr::n(), .groups = "drop") |>
          dplyr::transmute(dimension = "partido", valor = partido, probabilidad, n_historia)
      ) |>
        dplyr::mutate(
          anio_corte = corte,
          vida_media_anos = 12,
          metodo = "Frecuencia histórica ponderada; no calibrada con encuestas"
        )
    }
    save_tbl(tendencia, "proyeccion_tendencia_politica")
    stale <- c("proyeccion_fragmentacion", "escenarios_resumen")
    unlink(file.path(P$tables, paste0(stale, ".csv")), force = TRUE)
    unlink(file.path(P$tables, paste0(stale, ".rds")), force = TRUE)
    save_tbl(tibble::tibble(
      escenario = "Sin estimación: faltan cuotas de voto observadas",
      probabilidad = NA_real_, ic95_lo = NA_real_, ic95_hi = NA_real_,
      nota = "No se fabrican votos; consulte proyeccion_tendencia_politica para la estimación histórica ponderada."
    ), "escenarios_futuros")
    unlink(file.path(P$rep, c("interactivo_fragmentacion.html", "interactivo_escenarios.html")), force = TRUE)
    return(invisible(tendencia))
  }

  y <- ts(ev$enp, start = 1, frequency = 1)
  fa <- forecast::forecast(forecast::auto.arima(y), h = h, level = c(80, 95))
  fr <- tibble::tibble(
    horizonte = 1:h,
    enp_media = as.numeric(fa$mean),
    lo80 = fa$lower[, 1],
    hi80 = fa$upper[, 1],
    lo95 = fa$lower[, 2],
    hi95 = fa$upper[, 2]
  )
  save_tbl(fr, "proyeccion_fragmentacion")

  last <- max(el$anio)
  s_prev <- el$share[el$anio == last]
  names(s_prev) <- el$partido[el$anio == last]
  gp <- names(s_prev)[which.max(s_prev)]
  Vh <- tail(stats::na.omit(ev$pedersen), 10)
  Eh <- tail(stats::na.omit(ev$entrantes), 10)
  Vh <- Vh[is.finite(Vh) & Vh >= 0]
  Eh <- Eh[is.finite(Eh) & Eh >= 0]

  if (!length(Vh) || !length(Eh) || length(s_prev) < 2L || any(!is.finite(s_prev)) || sum(s_prev) <= 0) {
    log_msg("Monte Carlo omitido: se requiere al menos un valor válido de volatilidad y entrantes, y cuotas previas positivas para 2 o más partidos.", level = "WARN")
    save_tbl(tibble::tibble(
      escenario = "Sin estimación: insumos insuficientes para simulación",
      probabilidad = NA_real_, ic95_lo = NA_real_, ic95_hi = NA_real_,
      nota = "No se usa sample() sobre vectores vacíos ni se inventan datos."
    ), "escenarios_futuros")
    unlink(file.path(P$tables, "escenarios_resumen.csv"), force = TRUE)
    unlink(file.path(P$tables, "escenarios_resumen.rds"), force = TRUE)
    unlink(file.path(P$rep, c("interactivo_fragmentacion.html", "interactivo_escenarios.html")), force = TRUE)
    return(invisible(NULL))
  }

  objetivo <- mean(Vh)
  grid_k <- c(10, 20, 30, 50, 80, 120)
  err <- sapply(grid_k, function(kk) abs(mean(replicate(300, 0.5 * sum(abs(rdirichlet1(s_prev * kk) - s_prev)))) - objetivo))
  kap <- grid_k[which.min(err)]

  sims <- purrr::map(seq_len(CFG$n_sim), ~ simular_eleccion(
    s_prev, gp,
    Vh[sample.int(length(Vh), 1)] * runif(1, .8, 1.2),
    Eh[sample.int(length(Eh), 1)] * runif(1, .7, 1.3),
    kap
  ))
  enp <- purrr::map_dbl(sims, "enp")
  ent <- purrr::map_dbl(sims, "entrante")
  tip <- purrr::map_chr(sims, "tipo")
  N <- length(sims)
  q75 <- quantile(ev$enp, 0.75)

  fila <- function(nm, x) {
    w <- wilson(sum(x), N)
    tibble::tibble(escenario = nm, probabilidad = mean(x), ic95_lo = w[1], ic95_hi = w[2])
  }

  esc <- dplyr::bind_rows(
    fila("Continuidad: gana el partido incumbente", tip == "incumbente"),
    fila("Alternancia entre partidos ya existentes", tip == "otro_existente"),
    fila("Ganador es un nuevo entrante", tip == "nuevo_entrante"),
    fila(sprintf("Reconfiguración: entrante >= %d%% de votos", round(100 * CFG$umbral_entrante)), ent >= CFG$umbral_entrante),
    fila("Alta fragmentación (ENP > percentil 75 histórico)", enp > q75)
  ) |>
    dplyr::mutate(nota = "Escenarios no excluyentes; probabilidades condicionadas a supuestos del modelo (kappa calibrado, volatilidad y entrada bootstrap de las últimas 10 elecciones)")

  save_tbl(esc, "escenarios_futuros")
  save_tbl(tibble::tibble(
    enp_media = mean(enp),
    enp_lo95 = quantile(enp, .025),
    enp_hi95 = quantile(enp, .975),
    entrante_mediana = median(ent),
    entrante_p95 = quantile(ent, .95),
    kappa = kap
  ), "escenarios_resumen")

  div <- tryCatch(leer_tabla("divergencias"), error = function(e) NULL)
  an <- tryCatch(leer_tabla("anomalias_anuales"), error = function(e) NULL)
  if (!is.null(div) && !is.null(an) && nrow(div)) {
    cr <- div |>
      dplyr::rowwise() |>
      dplyr::mutate(
        anomalia_cercana = {
          a <- an[an$anio %in% (anio - 3):anio & an$categoria != "ninguno", ]
          if (nrow(a)) paste(unique(a$categoria), collapse = "/") else ""
        }
      ) |>
      dplyr::ungroup()
    save_tbl(cr, "divergencias_vs_anomalias")
  }

  fdf <- dplyr::bind_rows(
    tibble::tibble(x = ev$anio, enp = ev$enp, tipo = "historico"),
    tibble::tibble(x = max(ev$anio) + 4 * (1:h), enp = fr$enp_media, tipo = "proyeccion")
  )
  plot_html(
    ggplot(fdf, aes(x, enp, colour = tipo)) +
      geom_line() +
      geom_point() +
      geom_ribbon(data = tibble::tibble(x = max(ev$anio) + 4 * (1:h), lo = fr$lo95, hi = fr$hi95),
                  aes(x, ymin = lo, ymax = hi), inherit.aes = FALSE, alpha = .2) +
      labs(title = "N efectivo de partidos: historia y proyección (IC 95%)", x = NULL, y = "ENP") +
      theme_minimal(),
    "interactivo_fragmentacion"
  )

  plot_html(
    ggplot(esc, aes(reorder(escenario, probabilidad), probabilidad)) +
      geom_col(fill = "#0F6E56") +
      geom_errorbar(aes(ymin = ic95_lo, ymax = ic95_hi), width = .3) +
      coord_flip() +
      labs(title = "Escenarios del próximo ciclo (probabilidad e IC 95%)", x = NULL, y = NULL) +
      theme_minimal(),
    "interactivo_escenarios"
  )

  cmp <- tryCatch(leer_tabla("ganadores_esperados_vs_reales"), error = function(e) NULL)
  if (!is.null(cmp)) {
    plot_html(
      ggplot(cmp, aes(anio, prob_observado, colour = esquema, text = paste(observado, "vs", esperado))) +
        geom_line() +
        geom_point() +
        labs(title = "Prob. asignada al ganador real", x = NULL, y = NULL) +
        theme_minimal(),
      "interactivo_esperado_vs_real"
    )
  }

  an2 <- tryCatch(leer_tabla("anomalias_anuales"), error = function(e) NULL)
  if (!is.null(an2)) {
    plot_html(
      ggplot(an2, aes(anio, gmm_score, colour = categoria, text = paste("LOF:", round(lof, 2)))) +
        geom_point() +
        labs(title = "Anomalías por año (GMM/LOF)", x = NULL, y = "-log densidad") +
        theme_minimal(),
      "interactivo_anomalias"
    )
  }

  invisible(esc)
}

if (sys.nframe() == 0) paso_06()
