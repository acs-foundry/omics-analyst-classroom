run <- function(ds, params, ctx) {
  groups <- unlist(params$exclude_groups)
  by_group <- if (length(groups) && !is.null(ds$design$group)) ds$design$sample_id[ds$design$group %in% groups] else NULL
  drop_s <- unique(c(unlist(params$exclude_samples), by_group))
  drop_f <- unique(unlist(params$exclude_features))
  for (b in names(ds$blocks)) {
    blk <- ds$blocks[[b]]
    ks <- !colnames(blk$assay) %in% drop_s
    kf <- !rownames(blk$assay) %in% drop_f
    if (sum(ks) < 2) stop("La edición deja menos de 2 muestras en el bloque ", b, ".", call. = FALSE)
    blk$assay <- blk$assay[kf, ks, drop = FALSE]
    blk$samples <- blk$samples[ks, , drop = FALSE]
    blk$features <- blk$features[match(rownames(blk$assay), blk$features$feature_id), , drop = FALSE]
    ds$blocks[[b]] <- oa_sync_counts(blk)
  }
  for (side in c("design", "clinical")) {
    if (!is.null(ds[[side]])) ds[[side]] <- ds[[side]][!ds[[side]]$sample_id %in% drop_s, , drop = FALSE]
  }
  excluded <- data.frame(kind = c(rep("sample", length(drop_s)), rep("feature", length(drop_f))),
                         id = c(drop_s, drop_f), stringsAsFactors = FALSE)
  list(ds = ds, results = list(excluded = excluded))
}
