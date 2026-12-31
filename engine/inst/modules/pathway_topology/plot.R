plot <- function(results, params, style) {
  t <- results$topology
  t$lab <- ifelse(rank(t$p, ties.method = "first") <= params$top_n & t$overlap > 0, substr(t$name, 1, 35), "")
  p <- ggplot2::ggplot(t, ggplot2::aes(x = .data$impact, y = -log10(.data$p))) +
    ggplot2::geom_point(ggplot2::aes(size = .data$overlap, fill = -log10(.data$p)), shape = 21, colour = "grey30") +
    ggplot2::geom_text(ggplot2::aes(label = .data$lab), size = 2.4, vjust = -1.1, check_overlap = TRUE) +
    ggplot2::scale_fill_gradient(low = "#FFF5D6", high = "#E64B35", guide = "none") +
    ggplot2::scale_size_area(max_size = 9, name = "Hits") +
    ggplot2::labs(x = "Pathway impact", y = expression(-log[10] ~ italic(P)), title = "Pathway analysis (topology)") +
    style$theme
  list(impact = list(plot = p, spec = list(type = "pathway_impact", data = "results/topology.parquet")))
}
