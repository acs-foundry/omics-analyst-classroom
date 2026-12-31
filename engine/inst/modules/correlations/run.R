run <- function(ds, params, ctx) {
  ds2 <- oa_drop_groups(ds, params$block, unlist(params$exclude_groups))
  m <- ds2$blocks[[params$block]]$assay
  iqr <- apply(m, 1, stats::IQR, na.rm = TRUE)
  keep <- order(iqr, decreasing = TRUE)[seq_len(min(params$top_n, nrow(m)))]
  m <- m[keep, , drop = FALSE]
  x <- if (params$target == "features") t(m) else m
  r <- stats::cor(x, method = params$method, use = "pairwise.complete.obs")
  hc <- stats::hclust(stats::as.dist(1 - r), method = "average")
  ord <- match(colnames(r), colnames(r)[hc$order])
  long <- expand.grid(i = seq_len(ncol(r)), j = seq_len(ncol(r)))
  out <- data.frame(feature_id = colnames(r)[long$i], other = colnames(r)[long$j], r = r[cbind(long$i, long$j)],
                    order_i = ord[long$i], order_j = ord[long$j], stringsAsFactors = FALSE)
  list(ds = ds, results = list(correlation = out))
}
