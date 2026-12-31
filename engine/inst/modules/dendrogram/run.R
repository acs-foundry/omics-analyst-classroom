run <- function(ds, params, ctx) {
  d <- oa_complete_matrix(ds, params$block, ctx, unlist(params$exclude_groups))
  hc <- stats::hclust(oa_dist(d$x, params$distance), method = params$method)
  tree <- data.frame(sample_id = rownames(d$x), group = d$group, order = match(seq_along(hc$order), hc$order))
  merges <- data.frame(left = hc$merge[, 1], right = hc$merge[, 2], height = hc$height)
  list(ds = ds, results = list(tree = tree, merges = merges))
}
