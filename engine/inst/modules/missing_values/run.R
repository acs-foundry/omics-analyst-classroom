run <- function(ds, params, ctx) {
  b <- oa_get_block(ds, params$block)
  if (oa_is_log(b$prior_state)) {
    stop("Missing value se aplica antes de transformar (datos lineales), como en MetaboAnalyst.", call. = FALSE)
  }
  m <- b$assay
  if (isTRUE(params$zeros_as_missing)) m[!is.na(m) & m <= 0] <- NA
  n_miss <- rowSums(is.na(m))
  pct <- 100 * n_miss / ncol(m)
  removed <- pct > params$remove_pct
  if (params$method == "exclude") removed <- removed | n_miss > 0
  if (params$group_min_fraction > 0) {
    g <- oa_sample_groups(ds, params$block)
    for (lv in setdiff(unique(g), c("", "QC", "BLANK"))) {
      j <- g == lv
      removed <- removed | rowSums(!is.na(m[, j, drop = FALSE])) < ceiling(params$group_min_fraction * sum(j) - 1e-6)
    }
  }
  if (all(removed)) stop("Quitar las features con faltantes las elimina todas.", call. = FALSE)
  report <- data.frame(feature_id = rownames(m), n_missing = n_miss, pct_missing = round(pct, 2), removed = removed)
  m <- m[!removed, , drop = FALSE]
  if (anyNA(m) && !params$method %in% c("exclude", "none")) {
    pos_min <- function(v) if (all(is.na(v))) NA_real_ else min(v, na.rm = TRUE)
    fill_rows <- function(m, f) {
      for (i in which(rowSums(is.na(m)) > 0)) m[i, is.na(m[i, ])] <- f(m[i, ])
      m
    }
    m <- switch(params$method,
      lod = fill_rows(m, function(v) pos_min(v) / 5),
      min = fill_rows(m, pos_min),
      mean = fill_rows(m, function(v) mean(v, na.rm = TRUE)),
      median = fill_rows(m, function(v) stats::median(v, na.rm = TRUE)),
      knn_feature = impute::impute.knn(m, k = min(10, nrow(m) - 1), rowmax = 1, colmax = 1)$data,
      knn_sample = t(impute::impute.knn(t(m), k = min(10, ncol(m) - 1), rowmax = 1, colmax = 1)$data),
      ppca = t(pcaMethods::completeObs(pcaMethods::pca(t(m), method = "ppca", nPcs = min(5, ncol(m) - 1), seed = ctx$seed))),
      bpca = t(pcaMethods::completeObs(pcaMethods::pca(t(m), method = "bpca", nPcs = min(5, ncol(m) - 1)))),
      svd = t(pcaMethods::completeObs(pcaMethods::pca(t(m), method = "svdImpute", nPcs = min(5, ncol(m) - 1)))),
      qrilc = {
        utils::capture.output(q <- imputeLCMD::impute.QRILC(log2(m))[[1]]) # la función imprime por pantalla
        2^q
      },
      minprob = {
        utils::capture.output(q <- imputeLCMD::impute.MinProb(log2(m))) # imprime la sd usada
        2^q
      }
    )
    m[m <= 0] <- NA # PPCA/BPCA/SVD pueden dar negativos: se vuelven a marcar y se rellenan con LoD
    if (anyNA(m)) m <- fill_rows(m, function(v) pos_min(v) / 5)
  }
  dimnames(m) <- dimnames(b$assay[!removed, , drop = FALSE])
  b$assay <- m
  b$features <- b$features[match(rownames(m), b$features$feature_id), , drop = FALSE]
  if (!params$method %in% c("none", "exclude") && sum(report$n_missing[!report$removed]) > 0) {
    b <- oa_note_learned(b, paste0("imputaci\u00f3n ", params$method))
  }
  ds$blocks[[params$block]] <- oa_sync_counts(b)
  list(ds = ds, results = list(missing = report))
}
