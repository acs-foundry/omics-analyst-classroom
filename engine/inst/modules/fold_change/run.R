run <- function(ds, params, ctx) {
  x <- oa_two_groups(ds, params$block, params$group_a, params$group_b, params$group_column)
  b <- ds$blocks[[params$block]]
  if (oa_is_log(b$prior_state)) {
    l2 <- (rowMeans(x$m[, x$b, drop = FALSE], na.rm = TRUE) - rowMeans(x$m[, x$a, drop = FALSE], na.rm = TRUE)) *
      log2(oa_log_base(b))
  } else {
    l2 <- log2(rowMeans(x$m[, x$b, drop = FALSE], na.rm = TRUE) / rowMeans(x$m[, x$a, drop = FALSE], na.rm = TRUE))
  }
  out <- data.frame(feature_id = rownames(x$m), fc = 2^l2, log2fc = l2,
                    significant = !is.na(l2) & abs(l2) >= log2(params$threshold))
  list(ds = ds, results = list(fc = out))
}
