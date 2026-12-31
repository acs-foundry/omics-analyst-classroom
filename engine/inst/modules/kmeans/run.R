run <- function(ds, params, ctx) {
  d <- oa_complete_matrix(ds, params$block, ctx, unlist(params$exclude_groups))
  ord <- order(d$group)
  m <- scale(d$x[ord, , drop = FALSE]) # perfiles estandarizados, muestras ordenadas por grupo
  m[!is.finite(m)] <- 0
  km <- stats::kmeans(t(m), centers = min(params$k, ncol(m) - 1), nstart = 25)
  clusters <- data.frame(feature_id = colnames(m), cluster = km$cluster)
  oa_cluster_profiles(ds, clusters, m, d$group[ord])
}
