plot <- function(results, params, style) {
  d <- results$fc
  d$index <- seq_len(nrow(d))
  d$class <- ifelse(d$significant & d$log2fc > 0, "up", ifelse(d$significant, "down", "ns"))
  p <- ggplot2::ggplot(d, ggplot2::aes(x = .data$index, y = .data$log2fc, colour = .data$class)) +
    ggplot2::geom_hline(yintercept = c(-1, 1) * log2(params$threshold), linetype = 2, linewidth = 0.3) +
    ggplot2::geom_point(size = style$point_size) +
    ggplot2::scale_colour_manual(values = c(up = unname(style$colors["up"]), down = unname(style$colors["down"]),
                                            ns = unname(style$colors["ns"])), guide = "none") +
    ggplot2::labs(x = "Features", y = "log2(FC)", title = sprintf("%s / %s", params$group_b, params$group_a)) +
    style$theme
  list(fold_change = list(plot = p, spec = list(type = "index", y = "log2fc", data = "results/fc.parquet")))
}
