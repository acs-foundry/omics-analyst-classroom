run <- function(ds, params, ctx) {
  d <- oa_binary_data(ds, params$block, params$group_a, params$group_b, ctx)
  sizes <- sort(unique(pmin(unlist(params$sizes), ncol(d$x))))
  n <- nrow(d$x)
  aucs <- matrix(NA_real_, params$runs, length(sizes))
  grid <- seq(0, 1, by = 0.02)
  tprs <- array(NA_real_, c(params$runs, length(sizes), length(grid)))
  freq <- stats::setNames(numeric(ncol(d$x)), colnames(d$x))
  for (r in seq_len(params$runs)) {
    te <- unlist(lapply(c(0, 1), function(k) {
      idx <- which(d$y == k)
      sample(idx, max(1, round(length(idx) * params$test_fraction)))
    }))
    tr <- setdiff(seq_len(n), te)
    ord <- oa_rank_features(d$x[tr, , drop = FALSE], d$y[tr]) # ranking solo con entrenamiento
    freq[ord[seq_len(max(sizes))]] <- freq[ord[seq_len(max(sizes))]] + 1
    for (k in seq_along(sizes)) {
      f <- ord[seq_len(sizes[k])]
      sc <- tryCatch(oa_binary_fit_predict(d$x[tr, f, drop = FALSE], d$y[tr], d$x[te, f, drop = FALSE], params$classifier),
                     error = function(e) rep(NA_real_, length(te)))
      if (anyNA(sc) || length(unique(d$y[te])) < 2) next
      aucs[r, k] <- as.numeric(pROC::auc(d$y[te], sc, levels = c(0, 1), direction = "<", quiet = TRUE))
      tprs[r, k, ] <- oa_roc_on_grid(sc, d$y[te], grid)
    }
  }
  if (all(is.na(aucs))) stop("Ninguna partici\u00f3n produjo un modelo v\u00e1lido.", call. = FALSE)
  models <- data.frame(model = sprintf("Var%d", seq_along(sizes)), n_features = sizes,
                       auc = colMeans(aucs, na.rm = TRUE),
                       ci_lo = apply(aucs, 2, stats::quantile, 0.025, na.rm = TRUE),
                       ci_hi = apply(aucs, 2, stats::quantile, 0.975, na.rm = TRUE))
  curves <- do.call(rbind, lapply(seq_along(sizes), function(k) {
    data.frame(model = sprintf("Var%d", k), fpr = grid, tpr = colMeans(tprs[, k, , drop = TRUE], na.rm = TRUE))
  }))
  ord <- order(-freq)
  selection <- data.frame(feature_id = names(freq)[ord], frequency = unname(freq[ord]) / params$runs, rank = seq_along(ord))
  list(ds = ds, results = list(models = models, curves = curves, selection = selection))
}
