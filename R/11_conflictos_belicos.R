if (!exists("P")) {
  .root_candidates <- unique(c(getwd(), dirname(getwd()), Sys.getenv("BOL_PROJ", "")))
  .root_candidates <- .root_candidates[nzchar(.root_candidates)]
  .root <- .root_candidates[vapply(.root_candidates, function(x) {
    file.exists(file.path(x, "R", "00_utils.R"))
  }, logical(1))]
  if (!length(.root)) stop("No se encuentra la raíz del proyecto BSXXII. Ejecute desde la carpeta principal.")
  source(file.path(.root[1], "R", "00_utils.R"), encoding = "UTF-8")
}
req_pkgs(c("stringi", "dplyr", "purrr", "readr", "tibble"))

TIPOS_CONFLICTO <- c(
  "guerra_independencia", "guerra_internacional", "conflicto_fronterizo",
  "guerra_civil", "insurreccion_armada", "guerrilla"
)
TIPOS_EXTERNOS <- c("guerra_independencia", "guerra_internacional", "conflicto_fronterizo")
RESULTADOS <- c("victoria", "derrota", "empate", "inconcluso", "cambio_de_gobierno", "sin_cambio_de_gobierno")
ROLES <- c(
  "conductor_guerra", "en_ejercicio_inicio", "en_ejercicio_durante", "en_ejercicio_cierre",
  "derrocado_durante", "derrocado_posguerra", "beneficiado", "sucesor_posguerra"
)
VINCULOS <- c("directo", "contribuyente", "contextual", "sin_evidencia")
MECANISMOS <- c(
  "golpe", "derrocamiento", "renuncia", "renuncia_forzada", "muerte", "termino_mandato",
  "entrega_a_junta_militar", "n_a"
)
NIVELES <- c("alta", "media", "baja")

COLS_CONFLICTOS <- c(
  "conflicto_id", "nombre", "alias", "tipo_conflicto", "anio_inicio", "anio_fin", "fecha_inicio",
  "fecha_fin", "adversario", "resultado", "perdida_territorial_km2", "bajas_bolivia_estimadas",
  "fuerzas_movilizadas_estimadas", "hecho_verificado", "interpretacion", "fuente_id", "nivel_confianza", "observaciones"
)
COLS_VINCULOS <- c(
  "vinculo_id", "conflicto_id", "presidente", "cargo", "rol_en_conflicto", "anio_salida",
  "mecanismo_salida", "vinculo_causal", "hecho_verificado", "interpretacion", "fuente_id", "nivel_confianza", "observaciones"
)

BELICO_CORE <- paste0(
  "(?<![a-z0-9])(",
  "guerra|guerras|batalla|batallas|belic[oa]s|armisticio|tregua|invasion|invadi[a-z]*|",
  "guerrilla[a-z]*|beligerante[a-z]*|combate[s]?|ultimatum|capitulacion|reclutamiento|conscripcion|veterano[s]?",
  ")(?![a-z0-9])"
)

.asc <- function(x) stringi::stri_trans_general(stringi::stri_trans_tolower(as.character(x)), "Latin-ASCII")
.sq <- function(x) trimws(gsub("\\s+", " ", x))
.clave_persona <- function(x) .sq(gsub("[^a-z0-9 ]", " ", gsub("\\([^)]*\\)", " ", .asc(x))))
.clave_mandato <- function(x) .sq(gsub("[^a-z0-9 ]", " ", .asc(x)))
.split_aut <- function(x) {
  if (is.na(x)) return(character())
  v <- trimws(strsplit(as.character(x), ";", fixed = TRUE)[[1]])
  v[nzchar(v)]
}
.num <- function(x) suppressWarnings(as.numeric(x))
.int <- function(x) suppressWarnings(as.integer(round(suppressWarnings(as.numeric(x)))))
.lgl_txt <- function(x) {
  z <- tolower(trimws(as.character(x)))
  ifelse(z %in% c("true", "t", "1", "si", "sí", "yes", "verdadero"), "true",
         ifelse(z %in% c("false", "f", "0", "no", "falso"), "false", NA_character_)
  )
}
.suma_na <- function(x) if (!length(x) || all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)

.leer_csv_chr <- function(path) {
  rd <- function(enc) {
    readr::read_csv(
      path,
      col_types = readr::cols(.default = "c"),
      na = c("", "NA"),
      locale = readr::locale(encoding = enc),
      show_col_types = FALSE,
      progress = FALSE
    )
  }
  df <- tryCatch(suppressWarnings(rd("UTF-8")), error = function(e) suppressWarnings(rd("latin1")))
  names(df) <- tolower(trimws(names(df)))
  df
}

.completar <- function(df, cols) {
  for (cn in setdiff(cols, names(df))) df[[cn]] <- NA_character_
  df[cols]
}

.pr <- function(archivo, fila, id, campo, severidad, detalle) {
  tibble::tibble(
    archivo = as.character(archivo),
    fila = as.integer(fila),
    id = as.character(id),
    campo = as.character(campo),
    severidad = as.character(severidad),
    detalle = as.character(detalle)
  )
}

validar_conflictos <- function(cf, vg, archivo_cf = "08_conflictos_belicos.csv", archivo_vg = "09_conflicto_gobiernos.csv") {
  pr <- list()
  add <- function(...) pr[[length(pr) + 1L]] <<- .pr(...)
  req <- c("conflicto_id", "nombre", "tipo_conflicto", "anio_inicio", "anio_fin")
  falt <- setdiff(req, names(cf))
  if (length(falt)) stop(archivo_cf, " sin columnas obligatorias: ", paste(falt, collapse = ", "))

  cf <- .completar(cf, COLS_CONFLICTOS)
  cf$.fila <- seq_len(nrow(cf)) + 1L
  malas <- integer()
  marcar <- function(i, campo, sev, det) {
    add(archivo_cf, cf$.fila[i], cf$conflicto_id[i], campo, sev, det)
    if (sev == "ERROR") malas <<- c(malas, i)
  }

  dup <- duplicated(cf$conflicto_id) | is.na(cf$conflicto_id) | !nzchar(trimws(cf$conflicto_id))
  for (i in which(dup)) marcar(i, "conflicto_id", "ERROR", "identificador vacío o repetido")

  anio_tope <- if (exists("CFG") && !is.null(CFG$anio_fin)) as.integer(CFG$anio_fin) else 2026L

  for (i in seq_len(nrow(cf))) {
    if (i %in% malas) next
    ai <- .int(cf$anio_inicio[i])
    af <- .int(cf$anio_fin[i])
    if (is.na(cf$nombre[i]) || !nzchar(trimws(cf$nombre[i]))) marcar(i, "nombre", "ERROR", "nombre vacío")
    if (is.na(cf$tipo_conflicto[i]) || !nzchar(trimws(cf$tipo_conflicto[i]))) {
      marcar(i, "tipo_conflicto", "ERROR", "tipo de conflicto vacío")
    } else if (!cf$tipo_conflicto[i] %in% TIPOS_CONFLICTO) {
      marcar(i, "tipo_conflicto", "ERROR", paste0("tipo fuera de vocabulario: ", cf$tipo_conflicto[i]))
    }
    if (is.na(ai) || is.na(af)) {
      marcar(i, "anio_inicio/anio_fin", "ERROR", "años no numéricos")
    } else {
      if (ai > af) marcar(i, "anio_inicio/anio_fin", "ERROR", "anio_inicio posterior a anio_fin")
      if (ai < 1800L || af > anio_tope) marcar(i, "anio_inicio/anio_fin", "ERROR", "años fuera de rango plausible")
    }

    fi <- if (is.na(cf$fecha_inicio[i])) as.Date(NA) else suppressWarnings(as.Date(cf$fecha_inicio[i], format = "%Y-%m-%d"))
    ff <- if (is.na(cf$fecha_fin[i])) as.Date(NA) else suppressWarnings(as.Date(cf$fecha_fin[i], format = "%Y-%m-%d"))
    if (!is.na(cf$fecha_inicio[i]) && is.na(fi)) marcar(i, "fecha_inicio", "ERROR", "formato inválido (use AAAA-MM-DD)")
    if (!is.na(cf$fecha_fin[i]) && is.na(ff)) marcar(i, "fecha_fin", "ERROR", "formato inválido (use AAAA-MM-DD)")
    if (!is.na(fi) && !is.na(ff) && fi > ff) marcar(i, "fecha_inicio/fecha_fin", "ERROR", "fecha_inicio posterior a fecha_fin")
    if (!is.na(fi) && !is.na(ai) && as.integer(format(fi, "%Y")) != ai) marcar(i, "fecha_inicio", "WARN", "el año de fecha_inicio no coincide con anio_inicio")
    if (!is.na(ff) && !is.na(af) && as.integer(format(ff, "%Y")) != af) marcar(i, "fecha_fin", "WARN", "el año de fecha_fin no coincide con anio_fin")
    if (!is.na(cf$resultado[i]) && !cf$resultado[i] %in% RESULTADOS) {
      marcar(i, "resultado", "WARN", paste0("resultado fuera de vocabulario: ", cf$resultado[i]))
    }

    for (cn in c("perdida_territorial_km2", "bajas_bolivia_estimadas", "fuerzas_movilizadas_estimadas")) {
      v <- cf[[cn]][i]
      if (!is.na(v) && nzchar(trimws(v))) {
        n <- .num(v)
        if (is.na(n) || n < 0) marcar(i, cn, "ERROR", "valor no numérico o negativo")
      }
    }

    if (is.na(cf$fuente_id[i]) || !nzchar(trimws(cf$fuente_id[i]))) marcar(i, "fuente_id", "ERROR", "sin fuente no se admite un hecho sin procedencia")
    if (!is.na(cf$nivel_confianza[i]) && !cf$nivel_confianza[i] %in% NIVELES) marcar(i, "nivel_confianza", "WARN", "nivel fuera de vocabulario (alta/media/baja)")

    hv <- .lgl_txt(cf$hecho_verificado[i])
    if (is.na(hv)) marcar(i, "hecho_verificado", "WARN", "valor no reconocido (true/false)")
    else if (hv == "false") marcar(i, "hecho_verificado", "REVISAR", "hecho aún no contrastado con una fuente concreta")

    al <- if (is.na(cf$alias[i])) character() else trimws(strsplit(cf$alias[i], ",", fixed = TRUE)[[1]])
    al <- al[nzchar(al)]
    if (any(nchar(al) < 5L)) marcar(i, "alias", "WARN", "alias de menos de 5 caracteres: riesgo de falsos positivos")
  }

  cf_ok <- cf[setdiff(seq_len(nrow(cf)), unique(malas)), , drop = FALSE]
  cf_ok <- dplyr::transmute(
    cf_ok,
    conflicto_id, nombre, alias, tipo_conflicto,
    anio_inicio = .int(anio_inicio), anio_fin = .int(anio_fin),
    fecha_inicio, fecha_fin, adversario, resultado,
    perdida_territorial_km2 = .num(perdida_territorial_km2),
    bajas_bolivia_estimadas = .num(bajas_bolivia_estimadas),
    fuerzas_movilizadas_estimadas = .num(fuerzas_movilizadas_estimadas),
    hecho_verificado = .lgl_txt(hecho_verificado),
    interpretacion, fuente_id, nivel_confianza, observaciones
  )

  vg <- .completar(vg, COLS_VINCULOS)
  vg$.fila <- seq_len(nrow(vg)) + 1L
  if (nrow(vg)) {
    sin_id <- which(is.na(vg$vinculo_id) | !nzchar(trimws(vg$vinculo_id)))
    usados <- vg$vinculo_id[!is.na(vg$vinculo_id) & nzchar(trimws(vg$vinculo_id))]
    contador <- 1L
    for (i in sin_id) {
      repeat {
        candidato <- sprintf("V_AUTO%05d", contador)
        contador <- contador + 1L
        if (!candidato %in% usados) break
      }
      vg$vinculo_id[i] <- candidato
      usados <- c(usados, candidato)
    }
  }

  malos_v <- integer()
  marcar_v <- function(i, campo, sev, det) {
    add(archivo_vg, vg$.fila[i], vg$vinculo_id[i], campo, sev, det)
    if (sev == "ERROR") malas_v <<- c(malos_v, i)
  }

  for (i in which(duplicated(vg$vinculo_id))) marcar_v(i, "vinculo_id", "ERROR", "vinculo_id repetido")
  clave_rol <- paste(vg$conflicto_id, .clave_persona(vg$presidente), vg$rol_en_conflicto)
  for (i in which(duplicated(clave_rol))) marcar_v(i, "presidente/rol", "ERROR", "mismo presidente y rol repetidos para el conflicto")

  for (i in seq_len(nrow(vg))) {
    if (i %in% malos_v) next
    j <- match(vg$conflicto_id[i], cf_ok$conflicto_id)
    if (is.na(j)) {
      marcar_v(i, "conflicto_id", "ERROR", paste0("conflicto inexistente o inválido: ", vg$conflicto_id[i]))
      next
    }
    if (is.na(vg$presidente[i]) || !nzchar(trimws(vg$presidente[i]))) marcar_v(i, "presidente", "ERROR", "presidente vacío")
    if (!is.na(vg$rol_en_conflicto[i]) && !vg$rol_en_conflicto[i] %in% ROLES) {
      marcar_v(i, "rol_en_conflicto", "ERROR", paste0("rol fuera de vocabulario: ", vg$rol_en_conflicto[i]))
    }
    if (!is.na(vg$vinculo_causal[i]) && !vg$vinculo_causal[i] %in% VINCULOS) marcar_v(i, "vinculo_causal", "WARN", "vínculo fuera de vocabulario")
    if (!is.na(vg$mecanismo_salida[i]) && !vg$mecanismo_salida[i] %in% MECANISMOS) marcar_v(i, "mecanismo_salida", "WARN", "mecanismo fuera de vocabulario")

    as_ <- .int(vg$anio_salida[i])
    if (!is.na(vg$anio_salida[i]) && nzchar(trimws(vg$anio_salida[i])) && is.na(as_)) marcar_v(i, "anio_salida", "ERROR", "año no numérico")
    if (!is.na(as_)) {
      ai <- cf_ok$anio_inicio[j]
      af <- cf_ok$anio_fin[j]
      if (!is.na(vg$rol_en_conflicto[i]) && vg$rol_en_conflicto[i] == "derrocado_durante" && (as_ < ai || as_ > af)) {
        marcar_v(i, "anio_salida", "WARN", "rol derrocado_durante, pero la salida cae fuera del periodo del conflicto")
      }
      if (!is.na(vg$rol_en_conflicto[i]) && vg$rol_en_conflicto[i] == "derrocado_posguerra" && (as_ <= af || as_ > af + 10L)) {
        marcar_v(i, "anio_salida", "WARN", "rol derrocado_posguerra, pero la salida no cae en los 10 años posteriores")
      }
    }
    if (is.na(vg$fuente_id[i]) || !nzchar(trimws(vg$fuente_id[i]))) marcar_v(i, "fuente_id", "ERROR", "sin fuente")
    hv <- .lgl_txt(vg$hecho_verificado[i])
    if (!is.na(hv) && hv == "false") marcar_v(i, "hecho_verificado", "REVISAR", "vínculo aún no contrastado con una fuente concreta")
  }

  vg_ok <- vg[setdiff(seq_len(nrow(vg)), unique(malos_v)), , drop = FALSE]
  vg_ok <- dplyr::transmute(
    vg_ok,
    vinculo_id, conflicto_id, presidente, cargo, rol_en_conflicto,
    anio_salida = .int(anio_salida), mecanismo_salida, vinculo_causal,
    hecho_verificado = .lgl_txt(hecho_verificado), interpretacion, fuente_id, nivel_confianza, observaciones
  )
  probs <- if (length(pr)) dplyr::bind_rows(pr) else .pr(character(), integer(), character(), character(), character(), character())
  list(conflictos = cf_ok, vinculos = vg_ok, problemas = probs)
}

.CONFL_CACHE <- new.env(parent = emptyenv())
cargar_conflictos <- function(forzar = FALSE) {
  f1 <- file.path(P$raw, "08_conflictos_belicos.csv")
  f2 <- file.path(P$raw, "09_conflicto_gobiernos.csv")
  if (!file.exists(f1)) return(NULL)
  info <- file.info(c(f1, f2))
  clave <- paste(ifelse(is.na(info$size), "NA", info$size),
                 ifelse(is.na(info$mtime), "NA", as.character(info$mtime)), collapse = "|")
  if (!forzar && !is.null(.CONFL_CACHE$val) && identical(.CONFL_CACHE$clave, clave)) return(.CONFL_CACHE$val)
  cf <- .leer_csv_chr(f1)
  vg <- if (file.exists(f2)) .leer_csv_chr(f2) else tibble::as_tibble(stats::setNames(rep(list(character()), length(COLS_VINCULOS)), COLS_VINCULOS))
  val <- validar_conflictos(cf, vg)
  assign("val", val, envir = .CONFL_CACHE)
  assign("clave", clave, envir = .CONFL_CACHE)
  val
}

detectar_conflictos_texto <- function(texto, anio = NA_integer_, conflictos = NULL) {
  n <- length(texto)
  tx <- .asc(ifelse(is.na(texto), "", texto))
  es_b <- if (n) stringi::stri_detect_regex(tx, BELICO_CORE) else logical()
  out <- tibble::tibble(es_belico = es_b, conflicto_ids = rep(NA_character_, n), conflicto_ids_anio = rep(NA_character_, n))
  if (is.null(conflictos)) {
    cv <- cargar_conflictos()
    conflictos <- if (is.null(cv)) NULL else cv$conflictos
  }
  if (!n || is.null(conflictos) || !nrow(conflictos)) return(out)

  anio <- rep_len(as.integer(anio), n)
  acc_a <- rep("", n)
  acc_y <- rep("", n)
  unir <- function(acc, hit, id) {
    acc[hit] <- ifelse(nzchar(acc[hit]), paste(acc[hit], id, sep = ";"), id)
    acc
  }

  for (k in seq_len(nrow(conflictos))) {
    id <- conflictos$conflicto_id[k]
    al <- if (is.na(conflictos$alias[k])) character() else unique(.sq(.asc(strsplit(conflictos$alias[k], ",", fixed = TRUE)[[1]])))
    al <- al[nzchar(al)]
    if (length(al)) {
      esc <- stringi::stri_replace_all_regex(al, "([.^$*+?()\\[\\]{}|\\\\])", "\\\\$1")
      rx <- paste0("(?<![a-z0-9])(", paste(esc, collapse = "|"), ")(?![a-z0-9])")
      acc_a <- unir(acc_a, stringi::stri_detect_regex(tx, rx), id)
    }
    activo <- !is.na(anio) & anio >= conflictos$anio_inicio[k] & anio <= conflictos$anio_fin[k]
    acc_y <- unir(acc_y, es_b & activo, id)
  }

  out$conflicto_ids <- ifelse(nzchar(acc_a), acc_a, NA_character_)
  out$conflicto_ids_anio <- ifelse(nzchar(acc_y), acc_y, NA_character_)
  out
}

leer_serie_anual <- function() {
  fs <- file.path(P$raw, c("serie_anual_Bolivia_1825_1925.csv", "serie_anual_Bolivia_1925_2026.csv"))
  fs <- fs[file.exists(fs)]
  if (!length(fs)) return(NULL)
  z <- dplyr::bind_rows(lapply(fs, .leer_csv_chr))
  if (!"year" %in% names(z)) return(NULL)
  cols <- c(
    "authorities", "n_authorities", "changes_est", "transition_year", "military_or_de_facto_year",
    "war_conflict", "coup_transition", "political_crisis", "reform_marker", "event_notes"
  )
  for (cn in setdiff(cols, names(z))) z[[cn]] <- NA_character_
  z$year <- .int(z$year)
  z <- z[!is.na(z$year), ]

  prim <- function(x) {
    v <- x[!is.na(x) & nzchar(trimws(x))]
    if (length(v)) v[1] else NA_character_
  }
  o <- z |>
    dplyr::group_by(year) |>
    dplyr::summarise(dplyr::across(dplyr::all_of(cols), prim), .groups = "drop") |>
    dplyr::arrange(year)

  lista <- lapply(o$authorities, .split_aut)
  prim_a <- vapply(lista, function(v) if (length(v)) v[1] else NA_character_, character(1))
  ult_a <- vapply(lista, function(v) if (length(v)) v[length(v)] else NA_character_, character(1))
  n_dist <- vapply(lista, function(v) length(unique(.clave_mandato(v))), integer(1))
  ult_prev <- if (length(ult_a) > 1L) c(NA_character_, head(ult_a, -1L)) else rep(NA_character_, length(ult_a))
  rel <- !is.na(ult_prev) & !is.na(prim_a) & .clave_mandato(ult_prev) != .clave_mandato(prim_a)
  tr_reg <- suppressWarnings(pmax(.int(o$coup_transition), .int(o$transition_year), na.rm = TRUE))
  tr_reg[is.infinite(tr_reg)] <- NA_integer_

  tibble::tibble(
    anio = o$year,
    autoridades = o$authorities,
    primera_autoridad = prim_a,
    ultima_autoridad = ult_a,
    cambios_serie = .int(o$changes_est),
    cambios_derivados = pmax(0L, n_dist - 1L) + as.integer(rel),
    transicion_registrada = tr_reg,
    bandera_serie_guerra = .int(o$war_conflict),
    crisis_politica = .int(o$political_crisis),
    militar_o_de_facto = .int(o$military_or_de_facto_year),
    notas = o$event_notes
  )
}

panel_conflictos_anual <- function(anios = CFG$anio_ini:CFG$anio_fin, conflictos = NULL, serie = NULL) {
  if (is.null(conflictos)) {
    cv <- cargar_conflictos()
    if (is.null(cv)) stop("Falta data_raw/08_conflictos_belicos.csv")
    conflictos <- cv$conflictos
  }
  if (is.null(conflictos) || !nrow(conflictos)) stop("No hay conflictos válidos para construir el panel.")
  ext <- conflictos$tipo_conflicto %in% TIPOS_EXTERNOS
  res <- purrr::map_dfr(anios, function(y) {
    act <- which(conflictos$anio_inicio <= y & y <= conflictos$anio_fin)
    fin_prev <- conflictos$anio_fin[conflictos$anio_fin < y]
    d <- if (length(fin_prev)) as.integer(y - max(fin_prev)) else NA_integer_
    ex <- any(ext[act], na.rm = TRUE)
    inn <- any(!ext[act], na.rm = TRUE)
    flag <- if (!is.null(serie) && nrow(serie)) {
      j <- match(y, serie$anio)
      if (!is.na(j)) .int(serie$bandera_serie_guerra[j]) else NA_integer_
    } else NA_integer_
    perdida <- conflictos$perdida_territorial_km2[conflictos$anio_fin <= y]
    perdida_acum <- if (length(perdida) && any(!is.na(perdida))) sum(perdida, na.rm = TRUE) else NA_real_
    categoria <- dplyr::case_when(
      ex ~ "guerra_externa",
      inn ~ "guerra_interna",
      !length(act) && !is.na(flag) && flag == 1L ~ "guerra_sin_conflicto_curado",
      !length(act) && !is.na(d) && d >= 1L && d <= 3L ~ "posguerra_1_3",
      !length(act) && !is.na(d) && d >= 4L && d <= 10L ~ "posguerra_4_10",
      !length(act) && !is.na(flag) && flag == 0L ~ "paz",
      TRUE ~ "sin_informacion"
    )
    tibble::tibble(
      anio = as.integer(y),
      conflictos_activos = length(act),
      conflicto_ids = if (length(act)) paste(conflictos$conflicto_id[act], collapse = ";") else NA_character_,
      en_guerra_externa = ex,
      en_guerra_interna = inn,
      anios_desde_fin_conflicto = d,
      ventana_posguerra_1_3 = categoria == "posguerra_1_3",
      ventana_posguerra_4_10 = categoria == "posguerra_4_10",
      derrota_ultimos_5 = any(conflictos$resultado %in% "derrota" & conflictos$anio_fin <= y & conflictos$anio_fin >= y - 5L),
      perdida_territorial_acum_km2 = perdida_acum,
      bandera_serie_guerra = flag,
      categoria_ventana_belica = categoria
    )
  })
  if (!is.null(serie) && nrow(serie)) {
    res <- res |>
      dplyr::mutate(discrepancia_bandera = dplyr::case_when(
        is.na(bandera_serie_guerra) ~ NA_character_,
        conflictos_activos > 0 & bandera_serie_guerra == 0L ~ "curado_sin_bandera_en_serie",
        conflictos_activos == 0 & bandera_serie_guerra == 1L ~ "bandera_en_serie_sin_conflicto_curado",
        TRUE ~ "coherente"
      ))
  }
  res
}

panel_conflictos_para_serie <- function(anios) {
  cv <- cargar_conflictos()
  if (is.null(cv)) {
    log_msg("Sin data_raw/08_conflictos_belicos.csv el panel anual no incluye conflictos bélicos.", level = "WARN")
    return(NULL)
  }
  ser <- leer_serie_anual()
  pc <- panel_conflictos_anual(anios, cv$conflictos, ser)
  pc <- dplyr::select(
    pc, anio, conflictos_activos, en_guerra_externa, en_guerra_interna,
    categoria_ventana_belica, anios_desde_fin_conflicto, perdida_territorial_acum_km2
  )
  if (!is.null(ser)) pc <- dplyr::left_join(pc, dplyr::transmute(ser, anio, cambios_autoridad_derivados = cambios_derivados), by = "anio")
  pc
}

efecto_conflictos_gobiernos <- function(conflictos, vinculos, serie, panel) {
  d <- dplyr::inner_join(serie, dplyr::select(panel, anio, categoria_ventana_belica), by = "anio") |>
    dplyr::mutate(periodo = periodo_de(anio))
  paz <- d[d$categoria_ventana_belica == "paz", ]
  tasa_global <- if (nrow(paz) && any(!is.na(paz$cambios_derivados))) mean(paz$cambios_derivados, na.rm = TRUE) else NA_real_
  tasa_periodo <- paz |>
    dplyr::group_by(periodo) |>
    dplyr::summarise(n = sum(!is.na(cambios_derivados)), tasa = if (all(is.na(cambios_derivados))) NA_real_ else mean(cambios_derivados, na.rm = TRUE), .groups = "drop")

  amin <- min(serie$anio)
  amax <- max(serie$anio)
  resumen <- function(a, b) {
    a <- max(a, amin)
    b <- min(b, amax)
    if (a > b) {
      return(list(
        n = 0L, cambios = NA_real_, anios_con = NA_integer_, trans = NA_real_,
        crisis = NA_real_, nombres = NA_character_, nombres_n = NA_integer_
      ))
    }
    w <- serie[serie$anio >= a & serie$anio <= b, ]
    nm <- unique(unlist(lapply(w$autoridades, .split_aut)))
    list(
      n = nrow(w),
      cambios = sum(w$cambios_derivados, na.rm = TRUE),
      anios_con = sum(w$cambios_derivados > 0, na.rm = TRUE),
      trans = .suma_na(w$transicion_registrada),
      crisis = .suma_na(w$crisis_politica),
      nombres = if (length(nm)) paste(nm, collapse = "; ") else NA_character_,
      nombres_n = length(nm)
    )
  }

  purrr::map_dfr(seq_len(nrow(conflictos)), function(i) {
    ci <- conflictos[i, ]
    ai <- ci$anio_inicio
    af <- ci$anio_fin
    pre <- resumen(ai - 5L, ai - 1L)
    dur <- resumen(ai, af)
    post <- resumen(af + 1L, af + 5L)

    per <- periodo_de(max(ai, amin))
    idx_p <- match(per, tasa_periodo$periodo)
    bp <- tasa_periodo$tasa[idx_p]
    base <- if (length(bp) && !is.na(bp) && tasa_periodo$n[idx_p] >= 5L) bp else tasa_global

    cur <- vinculos[vinculos$conflicto_id == ci$conflicto_id & grepl("^derrocado", vinculos$rol_en_conflicto), ]
    tasa_dur <- if (dur$n) dur$cambios / dur$n else NA_real_
    tasa_post <- if (post$n) post$cambios / post$n else NA_real_

    tibble::tibble(
      conflicto_id = ci$conflicto_id,
      conflicto = ci$nombre,
      tipo_conflicto = ci$tipo_conflicto,
      anio_inicio = ai,
      anio_fin = af,
      resultado = ci$resultado,
      n_anios_previos = pre$n,
      tasa_cambio_previa = if (pre$n) pre$cambios / pre$n else NA_real_,
      n_anios_durante = dur$n,
      tasa_cambio_durante = tasa_dur,
      cambios_durante = dur$cambios,
      transiciones_registradas_durante = dur$trans,
      crisis_politicas_durante = dur$crisis,
      n_anios_posteriores = post$n,
      tasa_cambio_posterior = tasa_post,
      cambios_posteriores = post$cambios,
      tasa_base_paz = base,
      tasa_base_paz_global = tasa_global,
      exceso_durante = if (!is.na(tasa_dur)) tasa_dur - base else NA_real_,
      exceso_posterior = if (!is.na(tasa_post)) tasa_post - base else NA_real_,
      autoridades_durante = dur$nombres,
      n_autoridades_durante = dur$nombres_n,
      autoridades_posteriores = post$nombres,
      n_autoridades_posteriores = post$nombres_n,
      presidentes_derrocados_curados = nrow(cur),
      cobertura_serie = dplyr::case_when(
        ai - 5L < amin ~ "ventana previa incompleta",
        af + 5L > amax ~ "ventana posterior incompleta",
        TRUE ~ "completa"
      )
    )
  })
}

riesgo_cambio_por_ventana <- function(panel, serie) {
  d <- dplyr::inner_join(dplyr::select(panel, anio, categoria_ventana_belica), serie, by = "anio") |>
    dplyr::mutate(cambio = as.integer(cambios_derivados > 0), periodo = periodo_de(anio))
  d$guerra_total <- d$categoria_ventana_belica %in% c("guerra_externa", "guerra_interna", "guerra_sin_conflicto_curado")

  tab_de <- function(x, etiqueta) {
    tibble::tibble(
      ventana = etiqueta,
      n_anios = sum(!is.na(x$cambio)),
      anios_con_cambio = sum(x$cambio, na.rm = TRUE),
      tasa = if (any(!is.na(x$cambio))) mean(x$cambio, na.rm = TRUE) else NA_real_,
      cambios_por_anio = if (nrow(x) && any(!is.na(x$cambios_derivados))) mean(x$cambios_derivados, na.rm = TRUE) else NA_real_,
      transiciones_registradas = .suma_na(x$transicion_registrada)
    )
  }

  grupos <- split(d, d$categoria_ventana_belica)
  tab <- dplyr::bind_rows(
    lapply(names(grupos), function(k) tab_de(grupos[[k]], k)),
    tab_de(d[d$guerra_total, ], "guerra_total")
  )
  paz <- d[d$categoria_ventana_belica == "paz", ]
  tasa_paz <- if (nrow(paz)) mean(paz$cambio, na.rm = TRUE) else NA_real_
  ic <- function(x, n) if (n > 0) stats::binom.test(x, n)$conf.int else c(NA_real_, NA_real_)

  tab$tasa_ic95_inf <- vapply(seq_len(nrow(tab)), function(i) ic(tab$anios_con_cambio[i], tab$n_anios[i])[1], numeric(1))
  tab$tasa_ic95_sup <- vapply(seq_len(nrow(tab)), function(i) ic(tab$anios_con_cambio[i], tab$n_anios[i])[2], numeric(1))
  tab$razon_tasa_vs_paz <- if (is.finite(tasa_paz) && tasa_paz > 0) tab$tasa / tasa_paz else NA_real_
  tab$p_fisher_vs_paz <- vapply(seq_len(nrow(tab)), function(i) {
    if (tab$ventana[i] == "paz" || nrow(paz) == 0 || tab$n_anios[i] == 0) return(NA_real_)
    m <- matrix(c(
      tab$anios_con_cambio[i], tab$n_anios[i] - tab$anios_con_cambio[i],
      sum(paz$cambio, na.rm = TRUE), sum(!is.na(paz$cambio)) - sum(paz$cambio, na.rm = TRUE)
    ), nrow = 2)
    tryCatch(stats::fisher.test(m)$p.value, error = function(e) NA_real_)
  }, numeric(1))
  tab$nota <- "Descriptivo/asociativo: años consecutivos no son independientes; el cambio incluye relevos ordinarios y extraordinarios."

  dplyr::arrange(tab, factor(ventana, levels = c("guerra_externa", "guerra_interna", "guerra_total", "posguerra_1_3", "posguerra_4_10", "paz")))
}

modelo_guerra_cambio_gobierno <- function(panel, serie) {
  d <- dplyr::inner_join(dplyr::select(panel, anio, categoria_ventana_belica), serie, by = "anio") |>
    dplyr::mutate(
      cambio = as.integer(cambios_derivados > 0),
      periodo = factor(periodo_de(anio)),
      guerra_externa = as.integer(categoria_ventana_belica == "guerra_externa"),
      guerra_interna = as.integer(categoria_ventana_belica == "guerra_interna"),
      posguerra_1_3 = as.integer(categoria_ventana_belica == "posguerra_1_3"),
      posguerra_4_10 = as.integer(categoria_ventana_belica == "posguerra_4_10")
    )
  vacio <- tibble::tibble(variable = character(), coef = double(), ee = double(), z = double(), p = double(), odds_ratio = double(), n = integer())
  d <- d[stats::complete.cases(d[, c("cambio", "guerra_externa", "guerra_interna",
                                     "posguerra_1_3", "posguerra_4_10", "periodo")]), , drop = FALSE]
  if (nrow(d) < 40 || sum(d$cambio, na.rm = TRUE) < 5 || sum(d$cambio, na.rm = TRUE) == nrow(d)) return(vacio)

  m <- tryCatch(
    suppressWarnings(stats::glm(cambio ~ guerra_externa + guerra_interna + posguerra_1_3 + posguerra_4_10 + periodo, data = d, family = stats::binomial())),
    error = function(e) NULL
  )
  if (is.null(m)) return(vacio)

  cf <- as.data.frame(summary(m)$coefficients)
  cf$variable <- rownames(cf)
  names(cf)[1:4] <- c("coef", "ee", "z", "p")
  cf$odds_ratio <- exp(cf$coef)
  cf$n <- nrow(d)
  tibble::as_tibble(cf[, c("variable", "coef", "ee", "z", "p", "odds_ratio", "n")])
}

gestiones_presidenciales <- function(serie) {
  if (is.null(serie) || !nrow(serie) || !"autoridades" %in% names(serie) || !"anio" %in% names(serie)) {
    return(tibble::tibble(clave_mandato = character(), autoridad = character(),
                          clave_persona = character(), anio_inicio = integer(), anio_fin = integer(),
                          n_anios_con_registro = integer(), duracion_anios = integer(), discontinua = logical()))
  }
  f <- purrr::map_dfr(seq_len(nrow(serie)), function(i) {
    nm <- .split_aut(serie$autoridades[i])
    if (!length(nm)) return(NULL)
    tibble::tibble(
      anio = serie$anio[i],
      autoridad = nm,
      clave_mandato = .clave_mandato(nm),
      clave_persona = .clave_persona(nm)
    )
  })
  f |>
    dplyr::group_by(clave_mandato) |>
    dplyr::summarise(
      autoridad = dplyr::first(autoridad),
      clave_persona = dplyr::first(clave_persona),
      anio_inicio = min(anio),
      anio_fin = max(anio),
      n_anios_con_registro = dplyr::n_distinct(anio),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      duracion_anios = anio_fin - anio_inicio + 1L,
      discontinua = duracion_anios > n_anios_con_registro
    ) |>
    dplyr::arrange(anio_inicio)
}

exposicion_conflicto_gestion <- function(conflictos, vinculos, serie, panel) {
  g <- gestiones_presidenciales(serie)
  cat_de <- function(y) panel$categoria_ventana_belica[match(y, panel$anio)]
  g$categoria_al_asumir <- cat_de(g$anio_inicio)
  g$categoria_al_salir <- cat_de(g$anio_fin)
  g$anios_en_guerra <- vapply(seq_len(nrow(g)), function(i) {
    sum(panel$categoria_ventana_belica[panel$anio >= g$anio_inicio[i] & panel$anio <= g$anio_fin[i]] %in% c("guerra_externa", "guerra_interna", "guerra_sin_conflicto_curado"))
  }, integer(1))
  g$proporcion_en_guerra <- g$anios_en_guerra / g$duracion_anios
  g$conflictos_durante_gestion <- vapply(seq_len(nrow(g)), function(i) {
    k <- conflictos$conflicto_id[conflictos$anio_inicio <= g$anio_fin[i] & conflictos$anio_fin >= g$anio_inicio[i]]
    if (length(k)) paste(k, collapse = ";") else NA_character_
  }, character(1))
  g$asumio_en_guerra <- g$categoria_al_asumir %in% c("guerra_externa", "guerra_interna", "guerra_sin_conflicto_curado")
  g$salio_en_guerra <- g$categoria_al_salir %in% c("guerra_externa", "guerra_interna", "guerra_sin_conflicto_curado")
  g$salio_en_posguerra_1_3 <- g$categoria_al_salir == "posguerra_1_3"
  g$en_ejercicio <- g$anio_fin == max(serie$anio)
  g$exposicion <- dplyr::case_when(
    g$asumio_en_guerra ~ "asumio_en_guerra",
    g$categoria_al_asumir == "posguerra_1_3" ~ "asumio_en_posguerra_1_3",
    g$anios_en_guerra > 0 ~ "guerra_sobrevenida_en_mandato",
    g$categoria_al_asumir == "paz" ~ "sin_guerra",
    TRUE ~ "sin_informacion"
  )

  cur <- vinculos |>
    dplyr::mutate(clave_persona = .clave_persona(presidente)) |>
    dplyr::group_by(clave_persona) |>
    dplyr::summarise(
      roles_curados = paste(unique(paste0(conflicto_id, ":", rol_en_conflicto)), collapse = "; "),
      mecanismo_salida_curado = dplyr::first(stats::na.omit(mecanismo_salida[mecanismo_salida != "n_a"]), default = NA_character_),
      .groups = "drop"
    )

  g <- dplyr::left_join(g, cur, by = "clave_persona")
  g$origen_cronologia <- "serie_anual (derivado; granularidad anual)"
  dplyr::select(
    g, clave_mandato, autoridad, anio_inicio, anio_fin, duracion_anios, discontinua, en_ejercicio,
    exposicion, categoria_al_asumir, categoria_al_salir, anios_en_guerra, proporcion_en_guerra,
    asumio_en_guerra, salio_en_guerra, salio_en_posguerra_1_3, conflictos_durante_gestion,
    roles_curados, mecanismo_salida_curado, origen_cronologia
  )
}

duracion_gestion_por_exposicion <- function(g) {
  h <- g[!g$en_ejercicio & !g$discontinua, ]
  r <- h |>
    dplyr::group_by(exposicion) |>
    dplyr::summarise(
      n_gestiones = dplyr::n(),
      duracion_mediana = stats::median(duracion_anios),
      duracion_media = mean(duracion_anios),
      prop_hasta_1_anio = mean(duracion_anios <= 1),
      .groups = "drop"
    )
  a <- h$duracion_anios[h$exposicion %in% c("asumio_en_guerra", "guerra_sobrevenida_en_mandato")]
  b <- h$duracion_anios[h$exposicion == "sin_guerra"]
  p <- if (length(a) >= 3 && length(b) >= 3) {
    tryCatch(suppressWarnings(stats::wilcox.test(a, b)$p.value), error = function(e) NA_real_)
  } else {
    NA_real_
  }
  r$p_wilcoxon_con_guerra_vs_sin <- p
  r
}
