run <- function(ds, params, ctx) {
  b <- oa_get_block(ds, params$block)
  g <- oa_sample_groups(ds, params$block, params$group_column)
  ids <- rownames(b$assay)
  ok <- vapply(setdiff(unique(g), ""), function(lv) {
    j <- g == lv
    rowSums(!is.na(b$assay[, j, drop = FALSE])) >= ceiling(params$min_fraction * sum(j) - 1e-6)
  }, logical(length(ids)))
  ok <- matrix(ok, nrow = length(ids))
  keep <- if (params$mode == "all_groups") rowSums(ok) == ncol(ok) else rowSums(ok) > 0
  if (!any(keep)) stop("El filtro elimina todas las features.", call. = FALSE)
  b$assay <- b$assay[keep, , drop = FALSE]
  b$features <- b$features[match(rownames(b$assay), b$features$feature_id), , drop = FALSE]
  ds$blocks[[params$block]] <- oa_sync_counts(b)
  list(ds = ds, results = list(kept = data.frame(feature_id = ids, kept = keep)))
}
