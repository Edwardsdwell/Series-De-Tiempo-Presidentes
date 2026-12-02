if (!exists("P")) source(file.path("R", "00_utils.R"))
req_pkgs(c("SnowballC"))

EJES <- list(
  economia_fiscalidad = "econom|fiscal|impuest|presupuest|deficit|inflacion|moneda|devalu|deuda|arancel|banco|comerci|exportac|salari|precio",
  institucionalidad_constitucion = "constituc|asamble|congreso|elecc|reform|decret|ley|parlament|judicial|tribunal|golpe|sufragi|junta|referendo",
  tierra_recursos = "tierra|agrari|mineri|mina|estano|plata|gas|hidrocarb|petrol|litio|nacionaliz|territor|hectare",
  conflictividad_social = "huelga|bloqueo|protesta|masacre|represi|marcha|motin|rebeli|levantamiento|conflict|paro|insurrec|muert",
  relaciones_exteriores = "tratado|frontera|chile|peru|argentin|brasil|paraguay|diplomac|embajad|estados|fmi|sigla_fmi|pacifico|chaco|acuerdo",
  infraestructura_educ_salud = "carretera|ferrocarril|escuela|educac|hospital|salud|universid|electrific|camino|alfabetiz|puente|aeropuerto|kilometr"
)

LEX_POS <- SnowballC::wordStem(c("crecimiento", "estabilidad", "progreso", "acuerdo", "paz", "mejora", "desarrollo", "exito", "avance", "dialogo", "reconciliacion"), "spanish")
LEX_NEG <- SnowballC::wordStem(c("crisis", "deficit", "conflicto", "represion", "masacre", "caida", "inflacion", "pobreza", "violencia", "golpe", "derrota", "bloqueo", "huelga", "devaluacion", "deuda", "protesta", "insurreccion"), "spanish")
ACTO <- "decret|promulg|nacionaliz|construy|inaugur|firm|creo|aprob|reprim|devalu|suscrib|expropi|privatiz|convoc|disolv|reform|expuls|declar"
CONSEC <- "provoc|genero|deriv|caus|produj|origin|desencaden|result|condujer?o?|trajo"

tono <- function(stems) {
  vapply(strsplit(stems, " ", fixed = TRUE), function(t) {
    if (!length(t)) return(0)
    neg <- startsWith(t, "neg_")
    b <- sub("^neg_", "", t)
    sg <- ifelse(neg, -1, 1)
    s <- sum(sg[b %in% LEX_POS]) - sum(sg[b %in% LEX_NEG])
    h <- sum(b %in% c(LEX_POS, LEX_NEG))
    s / (h + 1)
  }, numeric(1))
}

magnitud <- function(txt) {
  vapply(txt, function(x) {
    x <- gsub("\\b(1[89]\\d\\d|20[0-2]\\d)\\b", "", x)
    n <- suppressWarnings(as.numeric(gsub(",", ".", unlist(stringr::str_extract_all(x, "\\d+(?:[.,]\\d+)?")))))
    if (!length(n) || all(is.na(n))) 1 else min(3, 1 + log10(1 + max(n, na.rm = TRUE)) / 2)
  }, numeric(1), USE.NAMES = FALSE)
}

paso_02 <- function() {
  docs <- readRDS(file.path(P$clean, "docs.rds"))
  ors <- readRDS(file.path(P$clean, "oraciones.rds"))

  s <- ors |>
    dplyr::left_join(dplyr::select(docs, doc_id, fuente_tipo, anio_documento), by = "doc_id") |>
    dplyr::mutate(
      tipo_enunciado = dplyr::case_when(
        stringr::str_detect(texto_norm, CONSEC) ~ "consecuencia_documentada",
        stringr::str_detect(texto_norm, ACTO) & (stringr::str_detect(texto_norm, "\\d") | !is.na(anio_evento)) ~ "hecho_acto",
        TRUE ~ "discurso"
      ),
      tono_lexico = tono(stems),
      magnitud = magnitud(texto),
      gobierno_id = gobierno_de(anio_evento)
    )

  H <- sapply(EJES, function(p) stringr::str_count(s$tokens, paste0("(^| )(neg_)?(", p, ")")))
  long <- dplyr::bind_cols(dplyr::select(s, doc_id, oracion_id), tibble::as_tibble(H)) |>
    tidyr::pivot_longer(-c(doc_id, oracion_id), names_to = "eje", values_to = "hits") |>
    dplyr::filter(hits > 0) |>
    dplyr::left_join(
      dplyr::select(s, doc_id, oracion_id, tipo_enunciado, tono_lexico, magnitud, gobierno_id, anio_evento, anio_documento, fuente_tipo),
      by = c("doc_id", "oracion_id")
    )
  if (!nrow(long)) stop("Ninguna oración coincidió con los ejes temáticos")

  long <- long |>
    dplyr::group_by(gobierno_id, eje, anio_evento) |>
    dplyr::mutate(n_fuentes_evento = dplyr::n_distinct(doc_id)) |>
    dplyr::ungroup() |>
    dplyr::mutate(
      w_tipo = unname(CFG$w_tipo[tipo_enunciado]),
      w_fuente = unname(dplyr::coalesce(CFG$w_fuente[fuente_tipo], CFG$w_fuente["otro"])),
      decaimiento = exp(-CFG$lambda_decay * pmax(0, dplyr::coalesce(anio_documento - anio_evento, 0L))),
      respaldo = pmin(CFG$respaldo_max, 1 + log(n_fuentes_evento)),
      peso = w_tipo * w_fuente * magnitud * decaimiento * respaldo
    )

  gestion <- long |>
    dplyr::group_by(gobierno_id, eje) |>
    dplyr::summarise(
      n_menciones = dplyr::n(),
      n_fuentes = dplyr::n_distinct(doc_id),
      n_hechos = sum(tipo_enunciado == "hecho_acto"),
      n_consecuencias = sum(tipo_enunciado == "consecuencia_documentada"),
      peso_hechos = sum(peso[tipo_enunciado == "hecho_acto"]),
      peso_consecuencias = sum(peso[tipo_enunciado == "consecuencia_documentada"]),
      peso_factual = sum(peso[tipo_enunciado != "discurso"]),
      tono_discurso_medio = mean(tono_lexico[tipo_enunciado == "discurso"], na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::mutate(tono_discurso_medio = ifelse(is.nan(tono_discurso_medio), NA_real_, tono_discurso_medio))

  panel_eje <- long |>
    dplyr::filter(tipo_enunciado != "discurso", !is.na(anio_evento)) |>
    dplyr::group_by(anio = anio_evento, eje) |>
    dplyr::summarise(peso = sum(peso), n = dplyr::n(), .groups = "drop")

  panel_tono <- s |>
    dplyr::filter(!is.na(anio_evento)) |>
    dplyr::group_by(anio = anio_evento) |>
    dplyr::summarise(
      tono_discurso = mean(tono_lexico[tipo_enunciado == "discurso"], na.rm = TRUE),
      n_oraciones = dplyr::n(),
      n_hechos = sum(tipo_enunciado != "discurso"),
      .groups = "drop"
    )

  save_tbl(dplyr::select(long, -w_tipo, -w_fuente), "menciones_ejes")
  save_tbl(gestion, "peso_gestion_eje")
  save_tbl(panel_eje, "panel_anual_eje")
  save_tbl(panel_tono, "panel_anual_tono")
  save_tbl(dplyr::select(s, doc_id, oracion_id, anio_evento, tipo_enunciado, tono_lexico), "oraciones_clasificadas")

  writeLines(c(
    "# Regla de ponderación factual (auditable)", "",
    "`peso = w_tipo × w_fuente × magnitud × decaimiento × respaldo`", "",
    "- **w_tipo**: hecho/acto, consecuencia documentada o discurso (el discurso pesa poco y NO entra en `peso_factual`).",
    "- **w_fuente**: confiabilidad documental según `fuente_tipo`.",
    "- **magnitud**: 1 + log10(1 + mayor cifra citada)/2, tope 3 (se excluyen años).",
    sprintf("- **decaimiento**: exp(-%.3f × años entre el evento y el documento que lo registra).", CFG$lambda_decay),
    sprintf("- **respaldo**: min(%.1f, 1 + ln(n° de documentos distintos para la misma gestión-eje-año)).", CFG$respaldo_max), "",
    "El peso mide magnitud documentada, no valor moral. El tono léxico se reporta por separado.", "",
    "Pesos vigentes:",
    paste0("- ", names(CFG$w_tipo), ": ", CFG$w_tipo),
    paste0("- ", names(CFG$w_fuente), ": ", CFG$w_fuente)
  ), file.path(P$out, "regla_ponderacion.md"))

  invisible(gestion)
}

if (sys.nframe() == 0) paso_02()
