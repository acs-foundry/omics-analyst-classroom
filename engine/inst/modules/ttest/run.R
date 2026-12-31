run <- function(ds, params, ctx) {
  x <- oa_two_groups(ds, params$block, params$group_a, params$group_b, params$group_column)
  one <- function(v) {
    a <- v[x$a]
    b <- v[x$b]
    if (sum(!is.na(a)) < 2 || sum(!is.na(b)) < 2) return(c(NA_real_, NA_real_))
    r <- tryCatch(switch(params$method,
      welch = stats::t.test(b, a, var.equal = FALSE),
      student = stats::t.test(b, a, var.equal = TRUE),
      wilcoxon = suppressWarnings(stats::wilcox.test(b, a, exact = FALSE))
    ), error = function(e) NULL)
    if (is.null(r)) c(NA_real_, NA_real_) else c(unname(r$statistic), r$p.value)
  }
  res <- t(apply(x$m, 1, one))
  p <- res[, 2]
  fdr <- stats::p.adjust(p, "BH")
  crit <- if (isTRUE(params$use_fdr)) fdr else p
  out <- data.frame(feature_id = rownames(x$m), statistic = res[, 1], p.value = p, fdr = fdr, log10p = -log10(p),
                    significant = !is.na(crit) & crit < params$threshold)
  list(ds = ds, results = list(ttest = out))
}
