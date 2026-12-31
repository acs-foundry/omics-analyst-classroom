plot <- function(results, params, style) {
  top <- results$roc[order(-results$roc$auc), ][seq_len(min(4, nrow(results$roc))), ]
  cv <- results$curves[results$curves$feature_id %in% top$feature_id, ]
  cv$label <- sprintf("%s (AUC %.3f)", cv$feature_id, top$auc[match(cv$feature_id, top$feature_id)])
  p <- ggplot2::ggplot(cv, ggplot2::aes(x = .data$fpr, y = .data$tpr)) +
    ggplot2::geom_abline(linetype = 2, colour = "grey60") +
    ggplot2::geom_area(fill = "#4B6FD1", alpha = 0.18) + ggplot2::geom_step(colour = "#2B4FB0", direction = "vh") +
    ggplot2::facet_wrap(~label) + ggplot2::coord_equal() +
    ggplot2::labs(x = "False positive rate (1 - specificity)", y = "True positive rate (sensitivity)",
                  title = sprintf("Top features: %s vs %s", params$group_b, params$group_a)) + style$theme
  list(roc_top = list(plot = p, spec = list(type = "roc", data = "results/curves.parquet")))
}
