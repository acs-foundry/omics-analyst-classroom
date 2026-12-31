OA_SAMPLE_MAP_REQUIRED <- c("unit_id", "biospecimen_id", "assay_sample_id", "assay", "source_file", "group", "batch")

#' V de Cramér entre dos variables categóricas
#' @param x,y Vectores de la misma longitud.
#' @return Número entre 0 y 1 (`NA` si alguna variable tiene un solo nivel).
#' @keywords internal
cramer_v <- function(x, y) {
  tab <- table(x, y)
  k <- min(dim(tab))
  if (k < 2L) return(NA_real_)
  n <- sum(tab)
  expected <- outer(rowSums(tab), colSums(tab)) / n
  chi2 <- sum((tab - expected)^2 / expected)
  sqrt(chi2 / (n * (k - 1L)))
}

#' Audita un mapa de muestras (reimplementación de `audit_sample_map.py` del FW)
#'
#' @param sm data.frame del mapa de muestras.
#' @return Lista con `valid`, `issues` y `warnings` (listas de entradas con `type`).
#' @export
oa_audit_sample_map <- function(sm) {
  issues <- list()
  warnings <- list()
  missing <- setdiff(OA_SAMPLE_MAP_REQUIRED, names(sm))
  if (length(missing)) {
    return(list(valid = FALSE, issues = list(list(type = "missing_columns", columns = missing)), warnings = list()))
  }
  clean <- function(v) trimws(ifelse(is.na(v), "", as.character(v)))
  for (col in OA_SAMPLE_MAP_REQUIRED) {
    blank <- which(clean(sm[[col]]) == "")
    for (i in blank) issues[[length(issues) + 1L]] <- list(type = "blank_required", row = i + 1L, column = col)
  }
  ids <- clean(sm$assay_sample_id)
  dup <- which(duplicated(ids) & ids != "")
  for (i in dup) {
    issues[[length(issues) + 1L]] <- list(type = "duplicate_assay_sample_id", row = i + 1L,
                                          first_row = match(ids[[i]], ids) + 1L, value = ids[[i]])
  }
  assay <- clean(sm$assay)
  group <- clean(sm$group)
  batch <- clean(sm$batch)
  ok <- assay != "" & group != "" & batch != ""
  for (key in unique(paste(assay[ok], batch[ok], sep = "\r"))) {
    sel <- ok & paste(assay, batch, sep = "\r") == key
    g <- unique(group[sel])
    if (length(g) == 1L) {
      warnings[[length(warnings) + 1L]] <- list(type = "single_group_in_batch", assay = assay[sel][[1]],
                                                batch = batch[sel][[1]], group = g)
    }
  }
  counts <- table(assay[assay != ""])
  for (a in names(counts)[counts < 2L]) {
    warnings[[length(warnings) + 1L]] <- list(type = "assay_has_fewer_than_two_rows", assay = a, rows = counts[[a]])
  }
  list(valid = length(issues) == 0L, issues = issues, warnings = warnings)
}

#' Valida un proyecto antes de ejecutar
#'
#' Comprueba que los roles y el estado previo de cada bloque estén confirmados, audita el mapa de muestras y busca
#' confusión entre grupo y lote: V de Cramér = 1 bloquea; V ≥ 0,5 avisa (regla 5 de la SPEC).
#'
#' @param project Carpeta del proyecto.
#' @return Lista con `valid`, `issues` y `warnings`.
#' @export
oa_validate <- function(project) {
  proj <- oa_read_project(project)
  domain <- proj$domain %||% "oa"
  issues <- list()
  warnings <- list()
  if (identical(proj$kind, "synthesis")) {
    sv <- synth_validate(project)
    issues <- c(issues, sv$issues)
    warnings <- c(warnings, sv$warnings)
  } else if (!length(proj$blocks)) {
    if (domain %in% c("la", "ma")) {
      warnings[[length(warnings) + 1L]] <- list(
        type = "design_or_table_only",
        message = "Proyecto de diseno o tabla clinica/bioensayo sin bloque omico matricial."
      )
    } else {
      issues[[length(issues) + 1L]] <- list(type = "no_blocks",
                                            message = "El proyecto no tiene bloques \u00f3micos importados.")
    }
  }
  pending_cols <- unlist(lapply(proj$tables, function(t) {
    if (isTRUE(t$confirmed)) return(NULL)
    r <- roles_from_yaml(t$roles)
    names(r)[!startsWith(r, "assay:")]
  }))
  pending_assay <- sum(vapply(proj$tables, function(t) {
    if (isTRUE(t$confirmed)) return(0L)
    sum(startsWith(roles_from_yaml(t$roles), "assay:"))
  }, integer(1)))
  if (length(pending_cols) || pending_assay > 0L) {
    issues[[length(issues) + 1L]] <- list(
      type = "roles_unconfirmed", columns = pending_cols, n_assay_columns = pending_assay,
      message = "Hay roles propuestos sin confirmar (oa roles --confirmar o roles.yaml).")
  }
  unconfirmed <- names(Filter(function(b) !isTRUE(b$prior_state$confirmed), proj$blocks))
  if (length(unconfirmed)) {
    issues[[length(issues) + 1L]] <- list(type = "prior_state_unconfirmed", blocks = unconfirmed,
              message = "Falta confirmar el estado previo (raw, log o normalized) de alg\u00fan bloque.")
  }
  sm <- build_sample_map(project, proj)
  audit <- oa_audit_sample_map(sm)
  blank_group <- vapply(audit$issues, function(i) identical(i$type, "blank_required") && identical(i$column, "group"),
                        logical(1))
  if (any(blank_group) && !all(!nzchar(sm$group))) {
    warnings[[length(warnings) + 1L]] <- list(
      type = "unlabeled_samples", n = sum(blank_group),
      message = "Hay muestras sin grupo: solo las usa el ROC Tester para predecir."
    )
    audit$issues <- audit$issues[!blank_group]
  }
  issues <- c(issues, audit$issues)
  warnings <- c(warnings, audit$warnings)
  for (a in unique(sm$assay)) {
    s <- sm[sm$assay == a & sm$batch != "unknown" & sm$group != "", ]
    if (!nrow(s)) next
    v <- cramer_v(s$group, s$batch)
    if (is.na(v)) next
    if (v >= 1 - 1e-12) {
      issues[[length(issues) + 1L]] <- list(type = "design_batch_confounded", assay = a, cramer_v = round(v, 3),
                message = paste("Grupo y lote est\u00e1n totalmente confundidos:",
                                "el efecto de grupo no se puede separar del lote."))
    } else if (v >= 0.5) {
      warnings[[length(warnings) + 1L]] <- list(type = "design_batch_association", assay = a, cramer_v = round(v, 3),
                                                message = paste("Grupo y lote est\u00e1n muy asociados;",
                                                                "incl\u00fayelo en el dise\u00f1o."))
    }
  }
  un <- oa_union_check(project, proj)
  issues <- c(issues, un$issues)
  warnings <- c(warnings, un$warnings)
  list(valid = length(issues) == 0L, issues = issues, warnings = warnings)
}

# Forma normalizada de un identificador: minúsculas, sin signos y sin ceros a la izquierda en los números.
oa_id_norm <- function(x) {
  x <- gsub("[^a-z0-9]", "", tolower(x))
  gsub("(^|[^0-9])0+([0-9])", "\\1\\2", x)
}

#' ¿Parecen el mismo identificador escrito de otra forma?
#'
#' Sí si coinciden sin mayúsculas, signos ni ceros a la izquierda (`p-01` y `P1`), o si uno es el otro seguido de
#' un separador y algo más (`P01` y `P01_plasma`).
#' @param a Un identificador.
#' @param b Vector de identificadores.
#' @return Vector lógico de la longitud de `b`.
#' @keywords internal
oa_ids_look_alike <- function(a, b) {
  same <- oa_id_norm(a) == oa_id_norm(b)
  pre <- function(x, y) {
    startsWith(tolower(y), tolower(x)) & grepl("^[_. -]", substring(y, nchar(x) + 1L))
  }
  same | pre(a, b) | pre(b, a)
}

# Lo que no casa entre cada tabla con diseño o clínica y las muestras de los bloques (T48). Bloquea si hay
# identificadores que parecen los mismos escritos de otra forma, si una tabla no casa con ninguna muestra o si una
# tabla por paciente repite pacientes sin momento; avisa del resto. Ejemplos solo en proyectos internos.
oa_union_check <- function(project, proj = oa_read_project(project)) {
  issues <- list()
  warnings <- list()
  samples <- block_sample_ids(project, proj)
  if (!length(samples)) return(list(issues = issues, warnings = warnings))
  design <- read_side(project, "design")
  su <- sample_units(samples, design)
  show <- identical(proj$sensitivity, "internal")
  for (t in proj$tables) {
    role <- roles_from_yaml(t$roles)
    if (!any(startsWith(role, "clinical:") | startsWith(role, "design:"))) next
    df <- read_mixed_table(file.path(project, t$source), t$orientation %||% "samples_rows", t$sheet)
    name <- basename(t$source)
    if ("unit_id" %in% role) {
      k <- unit_table_keys(df, role)
      if (anyDuplicated(k$key)) {
        issues[[length(issues) + 1L]] <- list(
          type = "unit_rows_repeated", table = name, n = sum(duplicated(k$key)),
          message = sprintf(paste("%s tiene varias filas para el mismo paciente: a\u00f1ade la columna del momento",
                                  "(visita, semana) con rol design:time, o deja una fila por paciente."), name))
        next
      }
      keys <- k$key
      skeys <- if (k$timed) paste(su$unit, su$time, sep = "\r") else su$unit
      rows_unmatched <- unique(k$unit[!keys %in% skeys])
      pool <- unique(su$unit[!skeys %in% keys])
    } else {
      keys <- as.character(df[[names(role)[role == "sample_id"][1]]])
      skeys <- samples
      rows_unmatched <- keys[!keys %in% samples]
      pool <- samples[!samples %in% keys]
    }
    n_rows_out <- sum(!keys %in% skeys)
    n_samples_out <- sum(!skeys %in% keys)
    alike <- character(0)
    for (a in rows_unmatched) {
      hit <- pool[oa_ids_look_alike(a, pool)]
      if (length(hit)) alike <- c(alike, paste(a, "=", hit[1]))
    }
    if (length(alike)) {
      ex <- if (show) utils::head(alike, 5) else NULL
      issues[[length(issues) + 1L]] <- list(
        type = "ids_look_alike", table = name, n = length(alike), examples = ex,
        message = sprintf(paste("%s: %d identificadores parecen los de las muestras escritos de otra forma%s.",
                                "Corr\u00edgelos en la tabla, o une por paciente (rol unit_id y design:pairing)."),
                          name, length(alike), if (show) paste0(" (", paste(ex, collapse = "; "), ")") else ""))
    } else if (!any(keys %in% skeys)) {
      issues[[length(issues) + 1L]] <- list(
        type = "table_matches_no_sample", table = name,
        message = sprintf("%s no casa con ninguna muestra de los bloques: revisa la columna de identificador.", name))
    } else if (n_rows_out > 0L || n_samples_out > 0L) {
      warnings[[length(warnings) + 1L]] <- list(
        type = "ids_unmatched", table = name, samples_without_row = n_samples_out, rows_without_sample = n_rows_out,
        message = sprintf(paste("%s: %d muestras de los bloques no tienen fila (no tendr\u00e1n sus variables) y",
                                "%d filas no corresponden a ninguna muestra."), name, n_samples_out, n_rows_out))
    }
  }
  list(issues = issues, warnings = warnings)
}

# Mapa de muestras canónico a partir de los bloques y del diseño importado.
build_sample_map <- function(project, proj = oa_read_project(project)) {
  design <- read_side(project, "design")
  rows <- list()
  multi <- length(proj$blocks) > 1L
  for (b in names(proj$blocks)) {
    samples <- as.data.frame(nanoparquet::read_parquet(file.path(project, "data", b, "samples.parquet")))
    ids <- samples$sample_id
    d <- if (is.null(design)) data.frame(sample_id = ids) else design[match(ids, design$sample_id), , drop = FALSE]
    get <- function(col, default) if (!is.null(d[[col]])) ifelse(is.na(d[[col]]), default, d[[col]]) else default
    rows[[b]] <- data.frame(
      unit_id = get("pairing", ids), biospecimen_id = ids,
      assay_sample_id = if (multi) paste0(b, ":", ids) else ids,
      assay = b, source_file = proj$blocks[[b]]$source, group = get("group", ""), batch = get("batch", "unknown"),
      timepoint = get("time", ""), stringsAsFactors = FALSE
    )
  }
  if (!length(rows)) {
    return(as.data.frame(stats::setNames(replicate(8, character(0), simplify = FALSE),
                                         c(OA_SAMPLE_MAP_REQUIRED, "timepoint"))))
  }
  do.call(rbind, unname(rows))
}

write_sample_map <- function(project) {
  sm <- build_sample_map(project)
  utils::write.csv(sm, file.path(project, "metadata", "sample_map.csv"), row.names = FALSE)
  invisible(sm)
}

#' Construye el MultiAssayExperiment de un proyecto válido
#'
#' Un `SummarizedExperiment` por bloque ómico; el diseño y la clínica van a `colData`, sin transformar. Con más de un
#' bloque, los features llevan prefijo de capa (`prot:`, `met:`, `rna:`, `mb:`).
#'
#' @param project Carpeta del proyecto.
#' @return Un `MultiAssayExperiment`.
#' @export
oa_build_mae <- function(project) {
  v <- oa_validate(project)
  if (!v$valid) {
    stop("El proyecto no es v\u00e1lido; ejecuta oa validate y resuelve: ",
         paste(unique(vapply(v$issues, `[[`, "", "type")), collapse = ", "), call. = FALSE)
  }
  proj <- oa_read_project(project)
  multi <- length(proj$blocks) > 1L
  experiments <- list()
  maps <- list()
  for (b in names(proj$blocks)) {
    df <- as.data.frame(nanoparquet::read_parquet(file.path(project, "data", b, "assay.parquet")))
    m <- as.matrix(df[-1])
    prefix <- OA_LAYER_PREFIX[[proj$blocks[[b]]$layer]]
    rownames(m) <- if (multi) paste0(prefix, ":", df$feature_id) else df$feature_id
    fm <- as.data.frame(nanoparquet::read_parquet(file.path(project, "data", b, "features.parquet")))
    rownames(fm) <- rownames(m)
    experiments[[b]] <- SummarizedExperiment::SummarizedExperiment(assays = list(values = m), rowData = fm)
    maps[[b]] <- data.frame(assay = b, primary = colnames(m), colname = colnames(m), stringsAsFactors = FALSE)
  }
  smap <- do.call(rbind, unname(maps))
  smap$assay <- factor(smap$assay, levels = names(experiments))
  primary <- unique(smap$primary)
  cd <- data.frame(row.names = primary)
  for (side in c("design", "clinical")) {
    d <- read_side(project, side)
    if (!is.null(d)) {
      d <- d[match(primary, d$sample_id), setdiff(names(d), "sample_id"), drop = FALSE]
      cd <- cbind(cd, d)
    }
  }
  rownames(cd) <- primary
  MultiAssayExperiment::MultiAssayExperiment(
    experiments = MultiAssayExperiment::ExperimentList(experiments),
    colData = S4Vectors::DataFrame(cd, check.names = FALSE),
    sampleMap = S4Vectors::DataFrame(smap)
  )
}
