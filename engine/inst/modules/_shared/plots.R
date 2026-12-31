# Gráficos compartidos por los módulos multivariantes (se cargan antes de cada plot.R).
oa_group_palette <- function(groups, style) {
  base <- c("#E64B35", "#4DBBD5", "#00A087", "#3C5488", "#F39B7F", "#8491B4", "#91D1C2", "#DC0000", "#7E6148")
  if (!is.null(style$colors["g1"]) && !is.na(style$colors["g1"])) base <- c(style$colors[["g1"]], style$colors[["g2"]], base)
  stats::setNames(rep(base, length.out = length(groups)), groups)
}

oa_scores_plot <- function(d, x, y, xlab, ylab, title, style, show_ellipses = TRUE, show_labels = FALSE) {
  pal <- oa_group_palette(unique(d$group), style)
  p <- ggplot2::ggplot(d, ggplot2::aes(x = .data[[x]], y = .data[[y]], colour = .data$group, fill = .data$group))
  if (isTRUE(show_ellipses)) {
    p <- p + ggplot2::stat_ellipse(type = "norm", level = 0.95, geom = "polygon", alpha = 0.18, colour = NA)
  }
  p <- p +
    ggplot2::geom_point(size = style$point_size * 1.8, shape = 21, colour = "black", stroke = 0.3) +
    ggplot2::scale_colour_manual(values = pal) + ggplot2::scale_fill_manual(values = pal) +
    ggplot2::labs(x = xlab, y = ylab, title = title, colour = NULL, fill = NULL) + style$theme
  if (isTRUE(show_labels) && !isTRUE(style$clinical) && "sample_id" %in% names(d)) {
    p <- p + ggrepel::geom_text_repel(
      ggplot2::aes(label = .data$sample_id), size = 2.2, max.overlaps = 20, show.legend = FALSE
    )
  }
  p
}

oa_importance_plot <- function(imp, score_col, xlab, title, style, top = 15, threshold = NULL) {
  top <- min(as.integer(top), nrow(imp))
  imp <- imp[order(-abs(imp[[score_col]])), , drop = FALSE][seq_len(top), , drop = FALSE]
  imp$feature_id <- factor(imp$feature_id, levels = rev(imp$feature_id))
  means <- imp[, grep("^mean_", names(imp)), drop = FALSE]
  z <- t(scale(t(as.matrix(means))))
  z[!is.finite(z)] <- 0
  long <- data.frame(
    feature_id = rep(imp$feature_id, ncol(z)),
    group = rep(sub("^mean_", "", colnames(z)), each = nrow(z)),
    z = as.vector(z)
  )
  dots <- ggplot2::ggplot(imp, ggplot2::aes(x = .data[[score_col]], y = .data$feature_id)) +
    ggplot2::geom_segment(
      ggplot2::aes(x = 0, xend = .data[[score_col]], y = .data$feature_id, yend = .data$feature_id),
      linetype = "dotted", colour = "#CCCCCC", linewidth = 0.35
    )
  if (!is.null(threshold) && is.finite(threshold)) {
    dots <- dots + ggplot2::geom_vline(xintercept = threshold, linetype = "dashed", colour = "#B2182B", linewidth = 0.4)
  }
  dots <- dots +
    ggplot2::geom_point(size = style$point_size * 2.1, shape = 21, fill = "#3C5488", colour = "#1A1A1A", stroke = 0.3) +
    ggplot2::labs(x = xlab, y = NULL, title = title) + style$theme
  strip <- ggplot2::ggplot(long, ggplot2::aes(x = .data$group, y = .data$feature_id, fill = .data$z)) +
    ggplot2::geom_tile(colour = "white", linewidth = 0.4) +
    ggplot2::scale_fill_gradient2(
      low = "#2166AC", mid = "#F7F7F7", high = "#B2182B", name = NULL,
      breaks = c(-1, 1), labels = c("Low", "High")
    ) +
    ggplot2::labs(x = NULL, y = NULL) + style$theme +
    ggplot2::theme(
      axis.text.y = ggplot2::element_blank(),
      axis.ticks.y = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_text(angle = 45, hjust = 1, size = 7),
      legend.position = "right"
    )
  patchwork::wrap_plots(dots, strip, widths = c(3.8, 1.2))
}

oa_permutation_plot <- function(pm, sm, style) {
  obs <- pm[pm$sim == 1 | seq_len(nrow(pm)) == 1L, , drop = FALSE][1L, , drop = FALSE]
  perm_only <- pm[pm$sim < 1, , drop = FALSE]
  if (!nrow(perm_only)) perm_only <- pm[-1L, , drop = FALSE]
  scat <- ggplot2::ggplot(pm, ggplot2::aes(x = .data$sim)) +
    ggplot2::geom_hline(yintercept = obs$R2Y, linetype = "dashed", colour = "#3C5488", linewidth = 0.35) +
    ggplot2::geom_hline(yintercept = obs$Q2, linetype = "dashed", colour = "#B2182B", linewidth = 0.35) +
    ggplot2::geom_point(ggplot2::aes(y = .data$R2Y, colour = "R2Y"), size = 1.4, alpha = 0.7) +
    ggplot2::geom_point(ggplot2::aes(y = .data$Q2, colour = "Q2"), size = 1.4, alpha = 0.7) +
    ggplot2::scale_colour_manual(values = c("R2Y" = "#3C5488", "Q2" = "#B2182B")) +
    ggplot2::labs(
      x = "Similarity to original Y", y = "Metric value", colour = NULL,
      title = sprintf("Permutations (pR2Y = %.3g, pQ2 = %.3g)", sm$pR2Y, sm$pQ2)
    ) + style$theme
  hist_q2 <- ggplot2::ggplot(perm_only, ggplot2::aes(x = .data$Q2)) +
    ggplot2::geom_histogram(bins = 25, fill = "#9AA3B8", colour = "white", linewidth = 0.2) +
    ggplot2::geom_vline(xintercept = obs$Q2, colour = "#B2182B", linewidth = 0.7) +
    ggplot2::labs(x = "Permuted Q2", y = "Frequency", title = sprintf("Observed Q2 = %.2f", obs$Q2)) +
    style$theme
  patchwork::wrap_plots(scat, hist_q2, widths = c(1.3, 1))
}

# Segmentos de un dendrograma (hclust) para dibujarlo con ggplot.
oa_dendro_segments <- function(hc) {
  n <- length(hc$order)
  pos <- numeric(n)
  pos[hc$order] <- seq_len(n)
  xm <- numeric(nrow(hc$merge))
  seg <- list()
  coord <- function(i) if (i < 0) c(pos[-i], 0) else c(xm[i], hc$height[i])
  for (k in seq_len(nrow(hc$merge))) {
    a <- coord(hc$merge[k, 1])
    b <- coord(hc$merge[k, 2])
    h <- hc$height[k]
    xm[k] <- (a[1] + b[1]) / 2
    seg[[k]] <- data.frame(x = c(a[1], b[1], a[1]), y = c(a[2], b[2], h), xend = c(a[1], b[1], b[1]),
                           yend = c(h, h, h))
  }
  do.call(rbind, seg)
}

# Perfiles medianos por clúster (K-means y SOM), con las muestras ordenadas por grupo.
oa_profiles_plot <- function(prof, title, style) {
  prof$cluster <- factor(prof$cluster)
  ggplot2::ggplot(prof, ggplot2::aes(x = .data$order, y = .data$median)) +
    ggplot2::geom_line(colour = "#3C5488") + ggplot2::geom_point(ggplot2::aes(colour = .data$group), size = 1) +
    ggplot2::scale_colour_manual(values = oa_group_palette(unique(prof$group), style)) +
    ggplot2::facet_wrap(~cluster, labeller = ggplot2::label_both) +
    ggplot2::labs(x = "Samples (ordered by group)", y = "Median standardized value", colour = NULL, title = title) +
    style$theme
}

# Regla 24: en proyectos clínicos, las figuras por muestra van por grupo y sin etiquetas de muestra.
oa_hide_sample_axis <- function(style, axis = "x") {
  if (!isTRUE(style$clinical)) return(NULL)
  if (axis == "x") {
    ggplot2::theme(axis.text.x = ggplot2::element_blank(), axis.ticks.x = ggplot2::element_blank())
  } else {
    ggplot2::theme(axis.text.y = ggplot2::element_blank(), axis.ticks.y = ggplot2::element_blank())
  }
}
