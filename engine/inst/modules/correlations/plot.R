plot <- function(results, params, style) {
  d <- results$correlation
  lv <- unique(d$feature_id[order(d$order_i)])
  d$feature_id <- factor(d$feature_id, levels = lv)
  d$other <- factor(d$other, levels = lv)
  p <- ggplot2::ggplot(d, ggplot2::aes(x = .data$feature_id, y = .data$other, fill = .data$r)) +
    ggplot2::geom_tile() +
    ggplot2::scale_fill_gradient2(low = "#2166AC", mid = "#F7F7F7", high = "#B2182B", limits = c(-1, 1)) +
    ggplot2::labs(x = NULL, y = NULL, title = sprintf("Correlation (%s)", params$method)) + style$theme +
    ggplot2::theme(axis.text = ggplot2::element_blank(), axis.ticks = ggplot2::element_blank())
  list(correlation = list(plot = p, spec = list(type = "heatmap", data = "results/correlation.parquet")))
}
