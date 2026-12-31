run <- function(ds, params, ctx) {
  d <- oa_binary_data(ds, params$block, params$group_a, params$group_b, ctx)
  b <- ds$blocks[[params$block]]
  is_log <- oa_is_log(b$prior_state)
  base <- oa_log_base(b)
  rows <- list()
  curves <- list()
  for (j in seq_len(ncol(d$x))) {
    v <- d$x[, j]
    r <- pROC::roc(d$y, v, levels = c(0, 1), direction = "auto", quiet = TRUE)
    ci <- suppressWarnings(if (params$ci_method == "delong") pROC::ci.auc(r, method = "delong") else
      pROC::ci.auc(r, method = "bootstrap", boot.n = params$boot_n, progress = "none"))
    best <- pROC::coords(r, "best", best.method = "youden", ret = c("threshold", "sensitivity", "specificity"),
                         transpose = FALSE)[1, ]
    a <- v[d$y == 0]
    bb <- v[d$y == 1]
    l2 <- if (is_log) (mean(bb) - mean(a)) * log2(base) else log2(mean(bb) / mean(a))
    rows[[j]] <- data.frame(feature_id = colnames(d$x)[j], auc = as.numeric(r$auc), ci_lo = ci[1], ci_hi = ci[3],
                            direction = r$direction, cutoff = best$threshold,
                            cutoff_original = if (is_log) base^best$threshold else best$threshold,
                            sensitivity = best$sensitivity, specificity = best$specificity,
                            p.value = tryCatch(stats::t.test(bb, a)$p.value, error = function(e) NA_real_), log2fc = l2)
    curves[[j]] <- data.frame(feature_id = colnames(d$x)[j], fpr = 1 - r$specificities, tpr = r$sensitivities)
  }
  roc <- do.call(rbind, rows)
  if (any(roc$auc == 1)) {
    ctx$warn(sprintf("%d features separan los grupos a la perfecci\u00f3n (AUC = 1): su IC no es informativo.",
                     sum(roc$auc == 1)))
  }
  list(ds = ds, results = list(roc = roc, curves = do.call(rbind, curves)))
}
