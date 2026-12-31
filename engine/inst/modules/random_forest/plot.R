plot <- function(results, params, style) {
  o <- results$oob
  curve <- ggplot2::ggplot(o, ggplot2::aes(x = .data$trees, y = .data$error, colour = .data$class)) +
    ggplot2::geom_line(linewidth = 0.4) +
    ggplot2::scale_colour_manual(values = c(OOB = "black", oa_group_palette(setdiff(unique(o$class), "OOB"), style))) +
    ggplot2::labs(x = "Trees", y = "Error", colour = NULL,
                  title = sprintf("Random Forest classification (OOB error %.3f)", results$summary$oob_error)) +
    style$theme
  imp <- oa_importance_plot(results$importance, "MeanDecreaseAccuracy", "MeanDecreaseAccuracy",
                            "Important features", style)
  list(rf_oob = list(plot = curve, spec = list(type = "oob", data = "results/oob.parquet")),
       rf_importance = list(plot = imp, spec = list(type = "importance", data = "results/importance.parquet")))
}
