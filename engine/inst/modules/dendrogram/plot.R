plot <- function(results, params, style) {
  t <- results$tree
  m <- results$merges
  hc <- list(merge = as.matrix(m[, c("left", "right")]), height = m$height, order = order(t$order))
  seg <- oa_dendro_segments(hc)
  pal <- oa_group_palette(unique(t$group), style)
  lab <- t[order(t$order), ]
  lab$x <- seq_len(nrow(lab))
  p <- ggplot2::ggplot() +
    ggplot2::geom_segment(data = seg, ggplot2::aes(x = .data$x, y = .data$y, xend = .data$xend, yend = .data$yend),
                          linewidth = 0.3) +
    ggplot2::geom_text(data = lab, ggplot2::aes(x = .data$x, y = 0, label = if (isTRUE(style$clinical)) "" else .data$sample_id,
                                                colour = .data$group),
                       angle = 90, hjust = 1.1, size = 2.4) +
    ggplot2::scale_colour_manual(values = pal) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0.25, 0.05))) +
    ggplot2::labs(x = NULL, y = "Height", colour = NULL,
                  title = sprintf("Dendrogram (%s, %s)", params$distance, params$method)) +
    style$theme + ggplot2::theme(axis.text.x = ggplot2::element_blank(), axis.ticks.x = ggplot2::element_blank())
  list(dendrogram = list(plot = p, spec = list(type = "dendrogram", data = "results/tree.parquet")))
}
