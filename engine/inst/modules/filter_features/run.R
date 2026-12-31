run <- function(ds, params, ctx) {
  b <- oa_get_block(ds, params$block)
  m <- b$assay
  ids <- colnames(m)
  g <- if (!is.null(ds$design$group)) ds$design$group[match(ids, ds$design$sample_id)] else rep(NA, length(ids))
  is_qc <- !is.na(g) & g == params$qc_group
  removed_by <- rep("", nrow(m))
  if (params$min_peptides > 0) {
    np <- b$features$n_peptides
    if (is.null(np)) stop("El bloque no tiene n_peptides: pon min_peptides = 0.", call. = FALSE)
    np <- np[match(rownames(m), b$features$feature_id)]
    removed_by[is.na(np) | np < params$min_peptides] <- "min_peptides"
  }
  qc_rsd <- rep(NA_real_, nrow(m))
  if (sum(is_qc) >= 2 && params$qc_rsd < 100) {
    q <- m[, is_qc, drop = FALSE]
    qc_rsd <- 100 * apply(q, 1, stats::sd, na.rm = TRUE) / rowMeans(q, na.rm = TRUE)
    removed_by[removed_by == "" & !is.na(qc_rsd) & qc_rsd > params$qc_rsd] <- "qc_rsd"
  } else if (params$qc_rsd < 100) {
    ctx$warn("No hay al menos 2 muestras QC: no se aplica el filtro RSD-QC.")
  }
  bio <- m[, !is_qc & !(g %in% "BLANK"), drop = FALSE]
  score <- switch(params$filter_by,
    none = rep(NA_real_, nrow(m)),
    iqr = apply(bio, 1, stats::IQR, na.rm = TRUE),
    sd = apply(bio, 1, stats::sd, na.rm = TRUE),
    mad = apply(bio, 1, stats::mad, na.rm = TRUE),
    rsd = apply(bio, 1, stats::sd, na.rm = TRUE) / abs(rowMeans(bio, na.rm = TRUE)),
    nrsd = apply(bio, 1, stats::mad, na.rm = TRUE) / abs(apply(bio, 1, stats::median, na.rm = TRUE)),
    mean = rowMeans(bio, na.rm = TRUE),
    median = apply(bio, 1, stats::median, na.rm = TRUE)
  )
  if (params$filter_by != "none") {
    alive <- removed_by == ""
    n <- sum(alive)
    pct <- params$filter_pct
    if (pct < 0) pct <- if (n < 250) 5 else if (n < 500) 10 else if (n < 1000) 25 else 40 # reglas de MetaboAnalyst
    k <- floor(n * pct / 100)
    if (k > 0) {
      ord <- order(score[alive], na.last = FALSE)
      drop <- which(alive)[ord[seq_len(k)]]
      removed_by[drop] <- params$filter_by
    }
  }
  keep <- removed_by == ""
  if (!any(keep)) stop("El filtrado elimina todas las features.", call. = FALSE)
  report <- data.frame(feature_id = rownames(m), qc_rsd = qc_rsd, score = score, removed_by = removed_by)
  b$assay <- m[keep, , drop = FALSE]
  b$features <- b$features[match(rownames(b$assay), b$features$feature_id), , drop = FALSE]
  ds$blocks[[params$block]] <- oa_sync_counts(b)
  list(ds = ds, results = list(filter = report))
}
