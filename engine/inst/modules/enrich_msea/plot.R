plot <- function(results, params, style) {
  e <- results$enrichment
  if (!nrow(e)) return(list())
  out <- list()
  for (dname in unique(e$direction)) {
    d <- e[e$direction == dname, ]
    d <- d[order(d$p), ][seq_len(min(params$top_n, nrow(d))), ]
    d$label <- factor(paste0(substr(d$name, 1, 60), " (", d$source_db, ")"), levels = rev(unique(paste0(substr(d$name, 1, 60), " (", d$source_db, ")"))))
    p <- ggplot2::ggplot(d, ggplot2::aes(x = .data$ratio, y = .data$label, size = .data$overlap, colour = -log10(.data$q))) +
      ggplot2::geom_point() +
      ggplot2::scale_colour_gradient(low = "#4DBBD5", high = "#E64B35", name = expression(-log[10] ~ FDR)) +
      ggplot2::scale_size_area(max_size = 7, name = "Hits") +
      ggplot2::labs(x = "Enrichment ratio (observed / expected)", y = NULL, title = paste("ORA:", dname)) + style$theme
    out[[paste0("dotplot_", dname)]] <- list(plot = p, spec = list(type = "enrichment_dotplot", direction = dname,
                                                                  data = "results/enrichment.parquet"))
  }
  out
}
