plot <- function(results, params, style) {
  d <- results$ttest
  d$index <- seq_len(nrow(d))
  p <- ggplot2::ggplot(d, ggplot2::aes(x = .data$index, y = .data$log10p, colour = .data$significant)) +
    ggplot2::geom_point(size = style$point_size) +
    ggplot2::scale_colour_manual(values = c(`TRUE` = unname(style$colors["up"]), `FALSE` = unname(style$colors["ns"])),
                                 guide = "none") +
    ggplot2::labs(x = "Features", y = "-log10(p)", title = "T-tests") + style$theme
  list(ttest = list(plot = p, spec = list(type = "index", y = "log10p", data = "results/ttest.parquet")))
}
