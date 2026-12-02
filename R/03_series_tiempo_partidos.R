if (!exists("P")) source(file.path("R", "00_utils.R"))

metricas_elecciones <- function(el) {
  if ("metricas_elegibles" %in% names(el)) el <- dplyr::filter(el, tolower(metricas_elegibles) == "true")
  if ("vuelta" %in% names(el)) el <- dplyr::filter(el, as.integer(vuelta) == 1L)
  elecs <- sort(unique(el$anio))
  purrr::map_dfr(seq_along(elecs), function(i) {
    cur <- dplyr::filter(el, anio == elecs[i])
    vistos <- unique(el$partido[el$anio < elecs[i]])
    volat <- NA_real_
    if (i > 1) {
      a <- dplyr::full_join(cur, dplyr::filter(el, anio == elecs[i - 1]), by = "partido", suffix = c("", ".p"))
      volat <- 0.5 * sum(abs(tidyr::replace_na(a$share, 0) - tidyr::replace_na(a$share.p, 0)))
    }
    tibble::tibble(
      anio = elecs[i],
      enp = 1 / sum(cur$share^2),
      pedersen = volat,
      entrantes = sum(cur$share[!cur$partido %in% vistos]),
      ganador = cur$partido[which.max(cur$share)],
      share_ganador = max(cur$share)
    )
  })
}

paso_03 <- function() {
  pe <- leer_tabla("panel_anual_eje")
  pt <- leer_tabla("panel_anual_tono")
  ctx <- leer_base("contexto_regional")
  el <- leer_base("elecciones")

  validar_electoral <- function(x) {
    if (is.null(x) || !nrow(x)) return(FALSE)
    req <- c("contienda", "anio", "organizacion", "votos", "votos_validos", "porcentaje", "vuelta", "fuente")
    if (!all(req %in% names(x))) return(FALSE)
    x <- x |>
      dplyr::mutate(
        votos = as.numeric(votos),
        votos_validos = as.numeric(votos_validos),
        porcentaje = as.numeric(porcentaje),
        vuelta = as.integer(vuelta)
      )
    if (any(
      !is.finite(x$votos) | x$votos < 0 |
      !is.finite(x$votos_validos) | x$votos_validos <= 0 |
      !is.finite(x$porcentaje) | x$porcentaje < 0 | x$porcentaje > 100 |
      is.na(x$vuelta) | x$vuelta < 1 | is.na(x$fuente) | !nzchar(x$fuente)
    )) return(FALSE)
    if (anyDuplicated(paste(x$contienda, x$vuelta, x$organizacion))) return(FALSE)
    for (k in unique(paste(x$contienda, x$vuelta))) {
      z <- x[paste(x$contienda, x$vuelta) == k, ]
      if (length(unique(z$votos_validos)) != 1 || sum(z$votos) != unique(z$votos_validos) || abs(sum(z$porcentaje) - 100) > 0.02) return(FALSE)
    }
    TRUE
  }

  electoral_ok <- validar_electoral(el)
  if (!electoral_ok) {
    log_msg("Auditoría electoral falló: métricas ENP/Pedersen/ganadores bloqueadas.", level = "WARN")
    el <- NULL
  }
  if (!is.null(el)) {
    el$partido <- if ("partido" %in% names(el)) el$partido else el$organizacion
    el$share <- if ("share" %in% names(el)) as.numeric(el$share) else as.numeric(el$porcentaje) / 100
    if ("metricas_elegibles" %in% names(el)) el <- dplyr::filter(el, tolower(metricas_elegibles) == "true")
    if ("vuelta" %in% names(el)) el <- dplyr::filter(el, as.integer(vuelta) == 1L)
  }
  if (!is.null(el)) {
    faltan <- setdiff(c("anio", "partido", "share"), names(el))
    if (length(faltan)) {
      log_msg("Base electoral omitida; faltan columnas: ", paste(faltan, collapse = ", "), level = "WARN")
      el <- NULL
    }
  }
  if (!is.null(el)) {
    el <- el |>
      dplyr::mutate(
        anio = suppressWarnings(as.integer(anio)),
        partido = as.character(partido),
        share = suppressWarnings(as.numeric(share))
      ) |>
      dplyr::filter(!is.na(anio), !is.na(partido), nzchar(partido), is.finite(share), share >= 0)
  }
  if (is.null(el) || !nrow(el)) {
    log_msg("No hay cuotas de voto verificadas en data_raw/elecciones.csv; se calculará el panel histórico sin métricas electorales.", level = "WARN")
    el <- tibble::tibble(anio = integer(), partido = character(), share = double())
    ev <- tibble::tibble(anio = integer(), enp = double(), pedersen = double(), entrantes = double(), ganador = character(), share_ganador = double())
  } else {
    ev <- metricas_elecciones(el)
  }

  wide <- pe |>
    dplyr::select(anio, eje, peso) |>
    tidyr::pivot_wider(names_from = eje, values_from = peso, names_prefix = "peso_", values_fill = 0)
  pcols <- grep("^peso_", names(wide), value = TRUE)
  tot <- rowSums(wide[pcols])
  sh <- sweep(as.matrix(wide[pcols]), 1, ifelse(tot > 0, tot, 1), "/")
  colnames(sh) <- sub("^peso_", "share_", pcols)
  wide <- dplyr::bind_cols(wide, tibble::as_tibble(sh), peso_total = tot)

  panel <- tibble::tibble(anio = CFG$anio_ini:CFG$anio_fin) |>
    dplyr::left_join(wide, by = "anio") |>
    dplyr::left_join(pt, by = "anio") |>
    dplyr::left_join(ev, by = "anio") |>
    tidyr::fill(enp, pedersen, entrantes, ganador, share_ganador, .direction = "down") |>
    dplyr::mutate(
      dplyr::across(c(dplyr::starts_with("peso_"), dplyr::starts_with("share_"), n_oraciones, n_hechos), ~ tidyr::replace_na(.x, 0)),
      tiene_texto = n_oraciones > 0,
      periodo = periodo_de(anio),
      gobierno_id = gobierno_de(anio)
    )
  if (!is.null(ctx)) panel <- dplyr::left_join(panel, ctx, by = "anio")
  if (!"share_conflictividad_social" %in% names(panel)) panel$share_conflictividad_social <- 0

  f1 <- file.path(P$raw, "serie_anual_Bolivia_1825_1925.csv")
  f2 <- file.path(P$raw, "serie_anual_Bolivia_1925_2026.csv")
  fuentes_anuales <- list()
  for (f in c(f1, f2)) {
    if (file.exists(f)) {
      z <- readr::read_csv(f, show_col_types = FALSE)
      names(z) <- tolower(names(z))
      if ("year" %in% names(z)) {
        z$anio <- as.integer(z$year)
        fuentes_anuales[[length(fuentes_anuales) + 1]] <- z
      }
    }
  }
  if (length(fuentes_anuales)) {
    hist <- dplyr::bind_rows(fuentes_anuales) |>
      dplyr::group_by(anio) |>
      dplyr::summarise(
        dplyr::across(dplyr::everything(), ~ {
          v <- .x[!is.na(.x) & .x != ""]
          if (!length(v)) NA else if (dplyr::cur_column() == "event_notes") paste(unique(v), collapse = " | ") else v[1]
        }),
        .groups = "drop"
      )
    hist <- dplyr::transmute(
      hist,
      anio,
      autoridades_historicas = .data$authorities,
      cantidad_autoridades_historicas = suppressWarnings(as.integer(.data$n_authorities)),
      cambios_autoridad = suppressWarnings(as.integer(.data$changes_est)),
      anio_transicion = suppressWarnings(as.integer(.data$transition_year)),
      anio_militar_o_de_facto = suppressWarnings(as.integer(.data$military_or_de_facto_year)),
      conflicto_armado = suppressWarnings(as.integer(.data$war_conflict)),
      golpe_o_transicion = suppressWarnings(as.integer(.data$coup_transition)),
      crisis_politica = suppressWarnings(as.integer(.data$political_crisis)),
      notas_historicas = .data$event_notes,
      fuente_historica = if ("source_file" %in% names(hist)) as.character(.data$source_file) else NA_character_
    )
    panel <- dplyr::left_join(panel, hist, by = "anio")
  } else {
    panel$autoridades_historicas <- NA_character_
    panel$cantidad_autoridades_historicas <- NA_integer_
    panel$cambios_autoridad <- NA_integer_
    panel$anio_transicion <- NA_integer_
    panel$anio_militar_o_de_facto <- NA_integer_
    panel$conflicto_armado <- NA_integer_
    panel$golpe_o_transicion <- NA_integer_
    panel$crisis_politica <- NA_integer_
    panel$notas_historicas <- NA_character_
    panel$fuente_historica <- NA_character_
  }

  save_tbl(panel, "series_anuales")
  save_tbl(ev, "sistema_partidos_elecciones")

  metricas <- intersect(c(
    "tono_discurso", "n_oraciones", "n_hechos", "peso_total",
    "share_economia_fiscalidad", "share_institucionalidad_constitucion",
    "share_tierra_recursos", "share_conflictividad_social",
    "share_relaciones_exteriores", "share_infraestructura_educ_salud",
    "enp", "pedersen"
  ), names(panel))
  if (!nrow(el)) metricas <- setdiff(metricas, c("enp", "pedersen"))
  cov_or <- if ("n_oraciones" %in% names(panel)) panel$n_oraciones else rep(NA_real_, nrow(panel))
  cov_tx <- if ("tiene_texto" %in% names(panel)) panel$tiene_texto else rep(FALSE, nrow(panel))

  senales <- purrr::map_dfr(metricas, function(v) {
    x <- panel[[v]]
    med <- stats::median(x, na.rm = TRUE)
    mad0 <- stats::mad(x, constant = 1, na.rm = TRUE)
    tibble::tibble(
      anio = panel$anio,
      indicador = v,
      valor = x,
      media_5y = vapply(seq_along(x), function(i) mean(x[max(1, i - 4):i], na.rm = TRUE), numeric(1)),
      delta_interanual = x - dplyr::lag(x),
      z_robusto = if (is.finite(mad0) && mad0 > 0) (x - med) / (1.4826 * mad0) else NA_real_,
      cobertura_oraciones = cov_or,
      cobertura_textual = cov_tx
    ) |>
      dplyr::mutate(
        direccion_5y = dplyr::case_when(
          media_5y > dplyr::lag(media_5y) ~ "sube",
          media_5y < dplyr::lag(media_5y) ~ "baja",
          TRUE ~ "estable"
        ),
        senal_revision = abs(z_robusto) >= 3 & (indicador %in% c("enp", "pedersen") | cobertura_oraciones >= 3)
      )
  })
  save_tbl(senales, "senales_temporales")

  if (nrow(el)) {
    ciclo <- el |>
      dplyr::group_by(partido) |>
      dplyr::summarise(
        primer_anio = min(anio),
        ultimo_anio = max(anio),
        n_elecciones = dplyr::n(),
        share_max = max(share),
        anio_pico = anio[which.max(share)],
        share_final = share[which.max(anio)],
        pendiente_share = if (dplyr::n() >= 3) unname(coef(lm(share ~ anio))[2]) else NA_real_,
        .groups = "drop"
      ) |>
      dplyr::mutate(
        estado = dplyr::case_when(
          ultimo_anio >= max(el$anio) - CFG$ventana_vigencia ~ "vigente",
          share_max >= 0.10 ~ "quedo_en_el_camino_tras_auge",
          TRUE ~ "quedo_en_el_camino_marginal"
        ),
        destino_curado = NA_character_
      )
    dest <- leer_base("partidos_destino")
    if (!is.null(dest)) ciclo <- dplyr::rows_update(ciclo, dplyr::select(dest, partido, destino_curado), by = "partido", unmatched = "ignore")
    save_tbl(ciclo, "ciclo_vida_partidos")

    elecs <- sort(unique(el$anio))
    clave <- paste(el$partido, el$anio)
    dm <- el |>
      dplyr::arrange(partido, anio) |>
      dplyr::group_by(partido) |>
      dplyr::mutate(
        delta = share - dplyr::lag(share, default = dplyr::first(share)),
        edad = anio - min(anio),
        rel_pico = share / cummax(share)
      ) |>
      dplyr::ungroup() |>
      dplyr::left_join(dplyr::select(ev, anio, enp), by = "anio") |>
      dplyr::mutate(
        sig = elecs[match(anio, elecs) + 1],
        y = as.integer(!is.na(sig) & !(paste(partido, sig) %in% clave[el$share >= 0.02]))
      ) |>
      dplyr::filter(!is.na(sig))
    if (nrow(dm) > 30 && sum(dm$y) > 3) {
      m <- suppressWarnings(glm(y ~ share + delta + edad + rel_pico + enp, data = dm, family = binomial))
      cf <- as.data.frame(summary(m)$coefficients)
      cf$variable <- rownames(cf)
      cf$odds_ratio <- exp(cf$Estimate)
      names(cf) <- c("coef", "ee", "z", "p", "variable", "odds_ratio")
      save_tbl(tibble::as_tibble(cf[, c("variable", "coef", "ee", "z", "p", "odds_ratio")]), "modelo_declive_partidos")
    } else {
      log_msg("Pocos datos para el modelo de declive de partidos", level = "WARN")
    }
  } else {
    log_msg("Sin cuotas electorales verificadas: se omiten ciclo de vida y modelo de declive partidario.", level = "WARN")
    save_tbl(tibble::tibble(
      partido = character(), primer_anio = integer(), ultimo_anio = integer(), n_elecciones = integer(),
      share_max = double(), anio_pico = integer(), share_final = double(), pendiente_share = double(),
      estado = character(), destino_curado = character()
    ), "ciclo_vida_partidos")
  }

  sc <- grep("^share_", names(panel), value = TRUE)
  sc <- setdiff(sc, "share_ganador")
  X <- panel[panel$tiene_texto, c("anio", sc)]
  if (nrow(X) > 10) {
    X2 <- as.matrix(X[sc])
    X2 <- X2[, apply(X2, 2, sd) > 0, drop = FALSE]
    pc <- prcomp(X2, scale. = TRUE)
    save_tbl(tibble::tibble(anio = X$anio, PC1 = pc$x[, 1], PC2 = pc$x[, 2]), "clivajes_pca")
    ld <- as.data.frame(pc$rotation[, 1:2])
    ld$eje <- rownames(ld)
    save_tbl(tibble::as_tibble(ld), "clivajes_cargas")
  }

  if (nrow(el)) {
    save_plot(
      ggplot(ev, aes(anio)) +
        geom_line(aes(y = enp, colour = "N efectivo de partidos")) +
        geom_line(aes(y = pedersen * 10, colour = "Volatilidad x10")) +
        geom_point(aes(y = enp)) +
        labs(title = "Sistema de partidos: fragmentación y volatilidad", x = NULL, y = NULL, colour = NULL) +
        theme_minimal(),
      "03_enp_volatilidad"
    )
    save_plot(
      ggplot(el, aes(anio, share, fill = partido)) +
        geom_area(position = "stack") +
        labs(title = "Composición electoral por partido (ilustrativa si es sintética)", x = NULL, y = "Proporción") +
        theme_minimal(),
      "03_partidos_area"
    )
  } else {
    log_msg("Se omiten los gráficos electorales: falta una serie de voto observada; no se sustituye por datos sintéticos.", level = "WARN")
  }

  save_plot(
    ggplot(panel[panel$tiene_texto, ], aes(anio, share_conflictividad_social)) +
      geom_col(fill = "#993C1D") +
      labs(title = "Conflictividad social documentada (participación en el peso factual)", x = NULL, y = NULL) +
      theme_minimal(),
    "03_conflictividad"
  )

  invisible(panel)
}

if (sys.nframe() == 0) paso_03()
