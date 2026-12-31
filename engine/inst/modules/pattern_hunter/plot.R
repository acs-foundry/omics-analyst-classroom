plot <- function(results, params, style) {
  d <- results$pattern[!is.na(results$pattern$r), ]
  d <- d[order(-abs(d$r)), ][seq_len(min(params$top_n, nrow(d))), ]
  d$feature_id <- factor(d$feature_id, levels = d$feature_id[order(d$r)])
  p <- ggplot2::ggplot(d, ggplot2::aes(x = .data$r, y = .data$feature_id, fill = .data$r > 0)) +
    ggplot2::geom_col(width = 0.8) +
    ggplot2::scale_fill_manual(values = c(`TRUE` = "#F4A6B7", `FALSE` = "#8EC1E8"), guide = "none") +
    ggplot2::labs(x = "Correlation coefficients", y = NULL,
                  title = sprintf("Top %d features correlated with %s", nrow(d),
                                  if (nzchar(params$feature)) params$feature else "the pattern")) + style$theme
  list(pattern = list(plot = p, spec = list(type = "bars", data = "results/pattern.parquet")))
}
