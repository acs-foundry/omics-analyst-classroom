plot <- function(results, params, style) {
  n <- results$nodes
  e <- results$edges
  e$x <- n$x[match(e$source, n$symbol)]
  e$y <- n$y[match(e$source, n$symbol)]
  e$xend <- n$x[match(e$target, n$symbol)]
  e$yend <- n$y[match(e$target, n$symbol)]
  lim <- max(abs(n$logFC), na.rm = TRUE)
  if (!is.finite(lim) || lim == 0) lim <- 1
  p <- ggplot2::ggplot() +
    ggplot2::geom_segment(data = e, ggplot2::aes(x = .data$x, y = .data$y, xend = .data$xend, yend = .data$yend),
                          colour = "grey70", linewidth = 0.3) +
    ggplot2::geom_point(data = n, ggplot2::aes(x = .data$x, y = .data$y, fill = .data$logFC,
                                               size = .data$degree, shape = .data$seed), colour = "grey20") +
    ggplot2::geom_text(data = n, ggplot2::aes(x = .data$x, y = .data$y, label = .data$symbol), size = 2.2, vjust = -1) +
    ggplot2::scale_fill_gradient2(low = "#3C5488", mid = "white", high = "#E64B35", limits = c(-lim, lim),
                                  na.value = "grey85") +
    ggplot2::scale_shape_manual(values = c(`TRUE` = 21, `FALSE` = 22), name = "Significant") +
    ggplot2::scale_size_continuous(range = c(2, 6), name = "Degree") +
    ggplot2::labs(title = "Interaction subnetwork", x = NULL, y = NULL) + style$theme +
    ggplot2::theme(axis.text = ggplot2::element_blank(), axis.ticks = ggplot2::element_blank(),
                   panel.grid = ggplot2::element_blank())
  list(network = list(plot = p, spec = list(type = "network", data = "results/nodes.parquet")))
}
