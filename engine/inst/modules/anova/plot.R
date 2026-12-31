plot <- function(results, params, style) {
  d <- results$anova
  d$index <- seq_len(nrow(d))
  p <- ggplot2::ggplot(d, ggplot2::aes(x = .data$index, y = .data$log10p, colour = .data$significant)) +
    ggplot2::geom_point(size = style$point_size) +
    ggplot2::scale_colour_manual(
      values = c(`TRUE` = unname(style$colors["up"]), `FALSE` = unname(style$colors["ns"])),
      guide = "none"
    ) +
    ggplot2::labs(
      x = "Features", y = "-log10(p)",
      title = if (params$method == "anova") "One-way ANOVA" else "Kruskal-Wallis"
    ) +
    style$theme
  figs <- list(anova = list(plot = p, spec = list(type = "index", y = "log10p", data = "results/anova.parquet")))
  pd <- results$posthoc_data
  if (!is.null(pd) && nrow(pd) > 0L) {
    uniq <- unique(pd$feature_id)
    lab_map <- stats::setNames(vapply(uniq, function(fid) {
      sub_r <- pd[pd$feature_id == fid, , drop = FALSE][1, ]
      ph <- if (nzchar(sub_r$posthoc)) paste0("\n", substr(sub_r$posthoc, 1, 34)) else ""
      sprintf("%s (FDR=%.2g)%s", fid, sub_r$fdr, ph)
    }, ""), uniq)
    pd$facet_label <- factor(lab_map[pd$feature_id], levels = unname(lab_map))
    p_box <- ggplot2::ggplot(pd, ggplot2::aes(x = .data$group, y = .data$value, fill = .data$group)) +
      ggplot2::geom_boxplot(alpha = 0.7, outlier.shape = NA, width = 0.58) +
      ggplot2::geom_jitter(width = 0.14, size = 1.6, alpha = 0.85, colour = "#222222") +
      ggplot2::facet_wrap(~facet_label, scales = "free_y", ncol = min(3L, length(uniq))) +
      ggplot2::scale_fill_manual(values = style$palette_fn(length(unique(pd$group))), guide = "none") +
      ggplot2::labs(
        x = NULL, y = "Intensity / Abundance",
        title = "Top features - Post-hoc group comparison"
      ) +
      style$theme +
      ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 30, hjust = 1))
    figs$posthoc_boxplots <- list(
      plot = p_box,
      height_ratio = max(0.75, 0.45 * ceiling(length(uniq) / 3)),
      spec = list(type = "boxplot", data = "results/posthoc_data.parquet")
    )
  }
  figs
}
