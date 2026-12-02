if (!exists("P")) source(file.path("R", "00_utils.R"))
req_pkgs(c("mclust", "dbscan"))

preparar_espacio <- function(X) {
  X <- as.matrix(X)
  storage.mode(X) <- "numeric"
  for (j in seq_len(ncol(X))) {
    med <- stats::median(X[, j], na.rm = TRUE)
    if (!is.finite(med)) med <- 0
    X[!is.finite(X[, j]), j] <- med
  }
  X <- X[, apply(X, 2, function(v) sd(v, na.rm = TRUE) > 1e-8), drop = FALSE]
  if (ncol(X) < 2) stop("Se requieren al menos dos variables con variación")
  Z <- scale(X)
  pc <- prcomp(Z)
  nk <- max(2, min(which(cumsum(pc$sdev^2) / sum(pc$sdev^2) >= 0.9), 6, ncol(Z)))
  list(S = pc$x[, 1:nk, drop = FALSE], var_expl = sum(pc$sdev[1:nk]^2) / sum(pc$sdev^2))
}

score_gmm <- function(S, G) {
  fit <- mclust::Mclust(S, G = G, verbose = FALSE)
  ld <- mclust::dens(data = S, modelName = fit$modelName, parameters = fit$parameters, logarithm = TRUE)
  list(score = -ld, G = fit$G, modelo = fit$modelName, clase = fit$classification, incertidumbre = fit$uncertainty)
}

flag_top <- function(x, q) x >= quantile(x, 1 - q, na.rm = TRUE)

detectar <- function(X, etiqueta, q = CFG$anom_q, k = CFG$lof_k, Gs = CFG$gmm_G) {
  if (nrow(X) < 15) {
    log_msg("Anomalías: muy pocas filas (", nrow(X), ") para ", deparse(substitute(etiqueta)))
    return(NULL)
  }
  X <- as.matrix(X)
  storage.mode(X) <- "numeric"
  feature_names <- colnames(X)
  if (is.null(feature_names)) feature_names <- paste0("variable_", seq_len(ncol(X)))
  X[!is.finite(X)] <- NA_real_
  for (j in seq_len(ncol(X))) {
    m <- median(X[, j], na.rm = TRUE)
    if (!is.finite(m)) m <- 0
    X[is.na(X[, j]), j] <- m
  }
  colnames(X) <- feature_names
  keep <- apply(X, 2, function(v) sd(v, na.rm = TRUE) > 1e-8)
  if (sum(keep) < 2) {
    log_msg("Anomalías: menos de dos variables con variación", level = "WARN")
    return(NULL)
  }
  sp <- preparar_espacio(X)
  S <- sp$S
  n <- nrow(S)
  g0 <- score_gmm(S, Gs)
  l0 <- dbscan::lof(S, minPts = min(k, n - 1))
  base <- tibble::tibble(
    etiqueta = etiqueta, PC1 = S[, 1], PC2 = S[, 2], gmm_score = g0$score, regimen = g0$clase,
    gmm_incertidumbre = g0$incertidumbre, lof = l0, flag_gmm = flag_top(g0$score, q), flag_lof = flag_top(l0, q)
  ) |>
    dplyr::mutate(categoria = dplyr::case_when(
      flag_gmm & flag_lof ~ "ambos",
      flag_gmm ~ "solo_GMM",
      flag_lof ~ "solo_LOF",
      TRUE ~ "ninguno"
    ))
  Zraw <- scale(X)
  Zraw[!is.finite(Zraw)] <- 0
  base$principales_factores <- apply(abs(Zraw), 1, function(z) paste(feature_names[order(z, decreasing = TRUE)[seq_len(min(3, length(z)))]], collapse = ", "))
  base$lectura <- ifelse(
    base$categoria == "ninguno",
    "perfil dentro del rango observado",
    paste0("perfil inusual en: ", base$principales_factores, "; revisar cobertura y fuentes")
  )
  grid <- tidyr::expand_grid(G = c(2, 3, 4), k = pmin(c(5, 8, 12, 20), n - 1))
  fl <- purrr::pmap(grid, function(G, k) {
    list(
      g = tryCatch(flag_top(score_gmm(S, G)$score, q), error = function(e) rep(NA, n)),
      l = flag_top(dbscan::lof(S, minPts = k), q)
    )
  })
  sens <- dplyr::bind_cols(grid, tibble::tibble(
    n_gmm = purrr::map_int(fl, ~ sum(.x$g, na.rm = TRUE)),
    n_lof = purrr::map_int(fl, ~ sum(.x$l)),
    interseccion = purrr::map_int(fl, ~ sum(.x$g & .x$l, na.rm = TRUE)),
    jaccard = purrr::map_dbl(fl, ~ {
      u <- sum(.x$g | .x$l, na.rm = TRUE)
      if (u == 0) NA_real_ else sum(.x$g & .x$l, na.rm = TRUE) / u
    })
  ))
  base$frecuencia_flag_gmm <- rowMeans(sapply(fl, function(z) z$g), na.rm = TRUE)
  base$frecuencia_flag_lof <- rowMeans(sapply(fl, function(z) z$l))
  list(res = base, sens = sens, G = g0$G, modelo = g0$modelo, var_expl = sp$var_expl)
}

paso_05 <- function() {
  set.seed(CFG$seed)
  panel <- leer_tabla("series_anuales")
  cols <- c(grep("^share_", names(panel), value = TRUE), "tono_discurso", "enp", "pedersen", "entrantes")
  cols <- setdiff(cols, c("share_ganador"))
  cols <- c(cols, intersect("idx_precios_mat_primas", names(panel)))
  pa <- panel
  pa$log_n <- log1p(tidyr::replace_na(pa$n_oraciones, 0))
  pa$tono_discurso[is.na(pa$tono_discurso) | is.nan(pa$tono_discurso)] <- 0
  historicas <- intersect(c(
    "cantidad_autoridades_historicas", "cambios_autoridad",
    "anio_transicion", "anio_militar_o_de_facto", "conflicto_armado",
    "golpe_o_transicion", "crisis_politica"
  ), names(pa))
  features <- unique(c(intersect(cols, names(pa)), "log_n", historicas))
  A <- detectar(as.matrix(pa[features]), pa$anio)
  if (!is.null(A)) {
    ra <- dplyr::mutate(A$res, anio = etiqueta, periodo = periodo_de(etiqueta)) |>
      dplyr::left_join(dplyr::select(pa, anio, dplyr::any_of(c(
        "autoridades_historicas",
        "cantidad_autoridades_historicas", "cambios_autoridad", "anio_transicion",
        "anio_militar_o_de_facto", "conflicto_armado", "golpe_o_transicion",
        "crisis_politica", "notas_historicas", "fuente_historica", "tiene_texto",
        "ganador"
      ))), by = "anio") |>
      dplyr::mutate(lectura_historica = dplyr::case_when(
        golpe_o_transicion == 1 | anio_militar_o_de_facto == 1 ~ "Episodio militar o de facto registrado por la fuente anual; revisar autoridad, transición y contexto.",
        cambios_autoridad >= 2 | cantidad_autoridades_historicas >= 3 ~ "Sucesión presidencial intensa según el recuento anual de autoridades.",
        TRUE ~ lectura
      ))
    save_tbl(dplyr::select(ra, -etiqueta), "anomalias_anuales")
    save_tbl(A$sens, "anomalias_sensibilidad_anual")
    log_msg(
      "Anomalías anuales: G=", A$G, " (", A$modelo, "), varianza PCA=", round(A$var_expl, 2),
      ", ambos=", sum(ra$categoria == "ambos")
    )
    pal <- c(ambos = "#A32D2D", solo_GMM = "#BA7517", solo_LOF = "#185FA5", ninguno = "#B4B2A9")
    save_plot(
      ggplot(ra, aes(PC1, PC2, colour = categoria)) +
        geom_point(size = 2.5, alpha = .85) +
        scale_colour_manual(values = pal) +
        labs(title = "Anomalías (años): espacio PCA", subtitle = "GMM (verosimilitud) vs LOF (densidad local)") +
        theme_minimal(),
      "05_anomalias_pca"
    )
    save_plot(
      ggplot(ra, aes(anio, gmm_score, colour = categoria)) +
        geom_segment(aes(xend = anio, yend = min(gmm_score)), colour = "grey80") +
        geom_point() +
        scale_colour_manual(values = pal) +
        labs(title = "Puntaje de anomalía GMM (-log densidad) por año", x = NULL, y = "-log f(x)") +
        theme_minimal(),
      "05_anomalias_timeline"
    )
    save_plot(
      ggplot(A$sens, aes(factor(k), factor(G), fill = jaccard)) +
        geom_tile() +
        geom_text(aes(label = round(jaccard, 2))) +
        scale_fill_gradient(low = "white", high = "#0F6E56") +
        labs(title = "Acuerdo GMM-LOF (Jaccard) según k y G", x = "k (LOF)", y = "G (GMM)") +
        theme_minimal(),
      "05_sensibilidad"
    )
  }
  evento_1989 <- tibble::tibble(
    anio = 1989L, tipo_de_senal = "desacople entre voto popular y elección congresal",
    autoridad_elegida = "Jaime Paz Zamora", partido = "MIR",
    orden_en_voto_popular = 3L, primero_en_voto_popular = "Gonzalo Sánchez de Lozada (MNR)",
    segundo_en_voto_popular = "Hugo Banzer (ADN)", alianza_o_pacto = "Acuerdo Patriótico (MIR-ADN)",
    mecanismo = "Elección por el Congreso Nacional",
    interpretacion = "El tercero en voto popular fue elegido presidente mediante el mecanismo congresal previsto; señal institucional para contextualizar, no prueba de irregularidad.",
    fuente = "Atlas Electoral del Órgano Electoral Plurinacional, tomo I, elecciones de 1989",
    url_fuente = "https://web.oep.org.bo/wp-content/uploads/2017/03/Atlas_Electoral_tomo-I_Cap_I-II.pdf",
    confianza = "alta"
  )
  save_tbl(evento_1989, "anomalias_electorales_contextuales")
  historicas <- if (all(c("golpe_o_transicion", "anio_militar_o_de_facto") %in% names(pa))) {
    pa |>
      dplyr::filter(
        golpe_o_transicion == 1 | anio_militar_o_de_facto == 1 |
          cambios_autoridad >= 2 | cantidad_autoridades_historicas >= 3
      ) |>
      dplyr::transmute(
        anio, tipo_de_senal = dplyr::case_when(
          golpe_o_transicion == 1 ~ "golpe o transición según fuente",
          anio_militar_o_de_facto == 1 ~ "gobierno militar o de facto según fuente",
          TRUE ~ "múltiples autoridades o cambios en un año"
        ),
        autoridades = autoridades_historicas, partido = NA_character_,
        cambios_autoridad, notas = notas_historicas, fuente = fuente_historica,
        texto_interpretativo = "Registro anual para revisión histórica; no es una calificación de gobierno."
      )
  } else {
    tibble::tibble()
  }
  save_tbl(historicas, "episodios_presidenciales_historicos")
  ms <- tryCatch(leer_tabla("menciones_ejes"), error = function(e) NULL)
  oc <- tryCatch(leer_tabla("oraciones_clasificadas"), error = function(e) NULL)
  if (!is.null(ms) && !is.null(oc)) {
    ej <- ms |>
      dplyr::count(doc_id, eje) |>
      tidyr::pivot_wider(names_from = eje, values_from = n, values_fill = 0)
    dd <- oc |>
      dplyr::group_by(doc_id) |>
      dplyr::summarise(n_or = dplyr::n(), tono = mean(tono_lexico), p_hechos = mean(tipo_enunciado != "discurso"), .groups = "drop") |>
      dplyr::left_join(ej, by = "doc_id") |>
      dplyr::mutate(dplyr::across(where(is.numeric), ~ tidyr::replace_na(.x, 0)))
    D <- detectar(as.matrix(dd[setdiff(names(dd), "doc_id")]), dd$doc_id)
    if (!is.null(D)) {
      save_tbl(dplyr::rename(dplyr::select(D$res, doc_id = etiqueta, gmm_score, lof, flag_gmm, flag_lof, categoria), doc_id = doc_id), "anomalias_documentos")
      save_tbl(D$sens, "anomalias_sensibilidad_docs")
    }
  }
  invisible(A)
}

if (sys.nframe() == 0) paso_05()
