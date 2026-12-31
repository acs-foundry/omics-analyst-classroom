plot <- function(results, params, style) {
  m <- results$models
  cv <- results$curves
  cv$label <- factor(sprintf("%d features (AUC %.3f)", m$n_features[match(cv$model, m$model)],
                             m$auc[match(cv$model, m$model)]))
  p <- ggplot2::ggplot(cv, ggplot2::aes(x = .data$fpr, y = .data$tpr, colour = .data$label)) +
    ggplot2::geom_abline(linetype = 2, colour = "grey60") + ggplot2::geom_line(linewidth = 0.5) +
    ggplot2::coord_equal() +
    ggplot2::labs(x = "False positive rate", y = "True positive rate", colour = NULL,
                  title = sprintf("Multivariate ROC (%s, %d MCCV runs)", params$classifier, params$runs)) +
    style$theme + ggplot2::theme(legend.position = "right")
  list(roc_multi = list(plot = p, spec = list(type = "roc", data = "results/curves.parquet")))
}
