plot <- function(results, params, style) {
  d <- results$heatmap
  rows <- unique(d$feature_id[order(d$row_order)])
  cols <- unique(d$sample_id[order(d$col_order)])
  m <- matrix(NA_real_, length(rows), length(cols), dimnames = list(rows, cols))
  m[cbind(match(d$feature_id, rows), match(d$sample_id, cols))] <- d$value
  m[!is.finite(m)] <- 0

  grp <- d$group[match(cols, d$sample_id)]
  pal_grp <- oa_group_palette(unique(grp), style)
  ann_df <- data.frame(Group = grp, stringsAsFactors = FALSE)
  ann_cols_col <- list(Group = pal_grp)

  extra_ann <- grep("^ann_", names(d), value = TRUE)
  extra_pal_base <- c("#1B9E77", "#D95F02", "#7570B3", "#E7298A", "#66A61E", "#E6AB02", "#A6761D", "#666666")
  for (ea in extra_ann) {
    nm <- sub("^ann_", "", ea)
    vals <- as.character(d[[ea]][match(cols, d$sample_id)])
    vals[is.na(vals) | !nzchar(vals)] <- "NA"
    ann_df[[nm]] <- vals
    u <- unique(vals)
    ann_cols_col[[nm]] <- stats::setNames(rep(extra_pal_base, length.out = length(u)), u)
  }

  dist_fn <- function(mat, dist_name) {
    if (identical(dist_name, "euclidean")) return(stats::dist(mat))
    co_m <- stats::cor(t(mat), method = dist_name, use = "pairwise.complete.obs")
    co_m[!is.finite(co_m)] <- 0
    stats::as.dist(1 - co_m)
  }

  do_rows <- isTRUE(params$cluster_rows %||% TRUE) && nrow(m) >= 2L
  do_cols <- isTRUE(params$cluster_samples %||% TRUE) && ncol(m) >= 2L
  show_dend <- isTRUE(params$show_dendrograms %||% TRUE)
  dist_m <- params$distance %||% "euclidean"
  clust_m <- params$method %||% "ward.D2"

  row_cl <- if (do_rows) {
    stats::as.dendrogram(stats::hclust(dist_fn(m, dist_m), method = clust_m))
  } else {
    FALSE
  }
  col_cl <- if (do_cols) {
    stats::as.dendrogram(stats::hclust(dist_fn(t(m), dist_m), method = clust_m))
  } else {
    FALSE
  }

  lim <- max(abs(m), na.rm = TRUE)
  if (!is.finite(lim) || lim == 0) lim <- 1
  pal_name <- params$palette %||% "rdbu"
  col_fun <- switch(
    pal_name,
    bwm = circlize::colorRamp2(c(-lim, 0, lim), c("#0000FF", "#FFFFFF", "#FF0000")),
    bluered = circlize::colorRamp2(c(-lim, 0, lim), c("#0571B0", "#F7F7F7", "#CA0020")),
    viridis = circlize::colorRamp2(
      seq(-lim, lim, length.out = 5),
      c("#440154", "#3B528B", "#21918C", "#5EC962", "#FDE725")
    ),
    cividis = circlize::colorRamp2(
      seq(-lim, lim, length.out = 5),
      c("#00204C", "#414D6B", "#7C7B78", "#BCAF6F", "#FFEA46")
    ),
    circlize::colorRamp2(c(-lim, 0, lim), c("#2166AC", "#F7F7F7", "#B2182B"))
  )

  top <- ComplexHeatmap::HeatmapAnnotation(
    df = ann_df,
    col = ann_cols_col,
    show_annotation_name = length(extra_ann) > 0L,
    annotation_name_gp = grid::gpar(fontsize = 6)
  )

  row_fs <- if (length(rows) > 80L) 3.5 else if (length(rows) > 45L) 4.8 else 6.2
  col_fs <- if (length(cols) > 40L) 4.5 else 6.5
  rk_lbl <- params$rank_by %||% "anova"
  avg_lbl <- if (isTRUE(params$group_averages)) " · group averages" else ""
  ttl <- sprintf("Top %d features (%s · %s, %s%s)", length(rows), rk_lbl, dist_m, clust_m, avg_lbl)

  hm <- ComplexHeatmap::Heatmap(
    m,
    name = if (isTRUE(params$scale_rows)) "z-score" else "value",
    col = col_fun,
    top_annotation = top,
    cluster_rows = row_cl,
    cluster_columns = col_cl,
    show_row_dend = do_rows && show_dend,
    show_column_dend = do_cols && show_dend,
    row_dend_width = grid::unit(14, "mm"),
    column_dend_height = grid::unit(12, "mm"),
    row_names_gp = grid::gpar(fontsize = row_fs),
    column_names_gp = grid::gpar(fontsize = col_fs),
    show_column_names = isTRUE(params$group_averages) || !isTRUE(style$clinical),
    column_title = ttl,
    column_title_gp = grid::gpar(fontsize = 8, fontface = "bold"),
    border = TRUE
  )

  hr <- min(1.85, max(0.85, 0.45 + length(rows) * 0.018))
  list(heatmap = list(
    plot = hm,
    height_ratio = hr,
    spec = list(type = "heatmap", data = "results/heatmap.parquet")
  ))
}
