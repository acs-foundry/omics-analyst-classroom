plot <- function(results, params, style) {
  de <- results$de
  out <- list()
  for (co in unique(de$contrast)) {
    d <- de[de$contrast == co, ]
    d$class <- ifelse(d$adj.P.Val < params$fdr & d$logFC > 0, "Sube",
                      ifelse(d$adj.P.Val < params$fdr & d$logFC < 0, "Baja", "NS"))
    d$class <- factor(d$class, levels = c("Baja", "NS", "Sube"))
    p <- ggplot2::ggplot(d, ggplot2::aes(x = .data$logFC, y = -log10(.data$P.Value), colour = .data$class)) +
      ggplot2::geom_point(size = style$point_size, alpha = 0.8, stroke = 0) +
      ggplot2::scale_colour_manual(values = stats::setNames(unname(style$colors[c("down", "ns", "up")]),
                                                            c("Baja", "NS", "Sube")), drop = FALSE, name = NULL) +
      ggplot2::labs(x = expression(log[2] ~ "fold change"), y = expression(-log[10] ~ italic(P)), title = co) +
      style$theme
    out[[paste0("volcano_", co)]] <- list(plot = p, spec = list(type = "volcano", contrast = co, x = "logFC",
                                                                 y = "-log10(P.Value)", fdr = params$fdr,
                                                                 data = "results/de.parquet"))
  }
  out
}
