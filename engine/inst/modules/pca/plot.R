plot <- function(results, params, style) {
  s <- results$scores
  v <- results$variance
  l <- results$loadings
  pm <- results$permanova
  lab <- function(i) sprintf("PC%d (%.1f %%)", i, v$var_pct[i])
  pal <- oa_group_palette(unique(s$group), style)
  top_k <- min(as.integer(params$top_loadings %||% 15L), nrow(l))
  show_el <- isTRUE(params$show_ellipses %||% TRUE)
  show_lbl <- isTRUE(params$show_labels %||% FALSE) && !isTRUE(style$clinical)

  # 1. Scree plot (varianza individual + acumulada)
  n_scree <- min(10L, nrow(v))
  vs <- v[seq_len(n_scree), , drop = FALSE]
  vs$idx <- seq_len(n_scree)
  scree <- ggplot2::ggplot(vs, ggplot2::aes(x = .data$idx)) +
    ggplot2::geom_col(ggplot2::aes(y = .data$var_pct), fill = "#8491B4", width = 0.65) +
    ggplot2::geom_line(ggplot2::aes(y = .data$cum_pct), colour = "#3C5488", linewidth = 0.6) +
    ggplot2::geom_point(ggplot2::aes(y = .data$cum_pct), colour = "#3C5488", size = 1.8) +
    ggplot2::geom_text(
      ggplot2::aes(y = .data$var_pct, label = sprintf("%.1f%%", .data$var_pct)),
      vjust = -0.5, size = 2.2, colour = "#333333"
    ) +
    ggplot2::scale_x_continuous(breaks = vs$idx, labels = vs$pc) +
    ggplot2::labs(x = "Principal component", y = "Variance explained (%)", title = "PCA Scree plot") +
    style$theme

  # 2. 2D Scores plot (con PERMANOVA global si disponible)
  sub_txt <- NULL
  if (!is.null(pm) && nrow(pm) > 0L && identical(pm$comparison[1], "Global (all groups)")) {
    sub_txt <- sprintf(
      "PERMANOVA: F = %.2f, R2 = %.3f, p = %.3g",
      pm$F_model[1], pm$R2[1], pm$p_value[1]
    )
  }
  scores <- ggplot2::ggplot(s, ggplot2::aes(x = .data$PC1, y = .data$PC2, colour = .data$group, fill = .data$group))
  if (show_el) {
    scores <- scores +
      ggplot2::stat_ellipse(type = "norm", level = 0.95, geom = "polygon", alpha = 0.16, colour = NA)
  }
  scores <- scores +
    ggplot2::geom_point(size = style$point_size * 1.9, shape = 21, colour = "black", stroke = 0.3) +
    ggplot2::scale_colour_manual(values = pal) +
    ggplot2::scale_fill_manual(values = pal) +
    ggplot2::labs(x = lab(1), y = lab(2), title = "PCA Scores plot", subtitle = sub_txt, colour = NULL, fill = NULL) +
    style$theme
  if (show_lbl) {
    scores <- scores + ggrepel::geom_text_repel(
      ggplot2::aes(label = .data$sample_id), size = 2.2, max.overlaps = 20, show.legend = FALSE
    )
  }

  # 3. Loadings plot con ggrepel sobre las top features
  mag <- sqrt(l$PC1^2 + l$PC2^2)
  top_idx <- order(-mag)[seq_len(top_k)]
  l$is_top <- seq_len(nrow(l)) %in% top_idx
  top_df <- l[top_idx, , drop = FALSE]
  load <- ggplot2::ggplot(l, ggplot2::aes(x = .data$PC1, y = .data$PC2)) +
    ggplot2::geom_hline(yintercept = 0, linetype = "dashed", colour = "#CCCCCC", linewidth = 0.3) +
    ggplot2::geom_vline(xintercept = 0, linetype = "dashed", colour = "#CCCCCC", linewidth = 0.3) +
    ggplot2::geom_point(
      ggplot2::aes(colour = .data$is_top),
      size = style$point_size * 1.2, alpha = 0.75, show.legend = FALSE
    ) +
    ggplot2::scale_colour_manual(values = c("FALSE" = "#9AA3B8", "TRUE" = "#B2182B")) +
    ggrepel::geom_text_repel(
      data = top_df,
      ggplot2::aes(x = .data$PC1, y = .data$PC2, label = .data$feature_id),
      size = 2.3, colour = "#1A1A1A", max.overlaps = 25, segment.alpha = 0.5
    ) +
    ggplot2::labs(x = "Loadings 1", y = "Loadings 2", title = sprintf("PCA Loadings (top %d)", top_k)) +
    style$theme

  # 4. Biplot de publicacion: scores + flechas de loadings + ggrepel
  den <- max(abs(l$PC1), abs(l$PC2))
  sc <- if (is.finite(den) && den > 0) 0.85 * max(abs(s$PC1), abs(s$PC2)) / den else 1
  top_bip <- top_df
  top_bip$ax <- top_bip$PC1 * sc
  top_bip$ay <- top_bip$PC2 * sc
  bip <- scores +
    ggplot2::geom_segment(
      data = top_bip,
      ggplot2::aes(x = 0, y = 0, xend = .data$ax, yend = .data$ay),
      inherit.aes = FALSE, colour = "#B2182B", linewidth = 0.4, alpha = 0.85,
      arrow = grid::arrow(length = grid::unit(1.6, "mm"), type = "closed")
    ) +
    ggrepel::geom_text_repel(
      data = top_bip,
      ggplot2::aes(x = .data$ax, y = .data$ay, label = .data$feature_id),
      inherit.aes = FALSE, size = 2.3, colour = "#8B0000", fontface = "bold",
      max.overlaps = 30, box.padding = 0.25
    ) +
    ggplot2::labs(title = sprintf("PCA Biplot (top %d loadings)", top_k))

  # 5. Pairwise Scores Overview (PC1..PCk, estilo MetaboAnalyst)
  pcs <- intersect(paste0("PC", seq_len(5L)), names(s))
  np <- length(pcs)
  out <- list(
    pca_scree = list(plot = scree, spec = list(type = "scree", data = "results/variance.parquet")),
    pca_scores = list(plot = scores, spec = list(type = "scores", data = "results/scores.parquet")),
    pca_loadings = list(plot = load, spec = list(type = "loadings", data = "results/loadings.parquet")),
    pca_biplot = list(plot = bip, spec = list(type = "biplot", data = "results/scores.parquet"))
  )
  if (np >= 3L) {
    panels <- vector("list", np * np)
    for (r in seq_len(np)) {
      for (cc in seq_len(np)) {
        idx <- (r - 1L) * np + cc
        if (r == cc) {
          lbl_pc <- sprintf("%s\n(%.1f%%)", pcs[r], v$var_pct[r])
          panels[[idx]] <- ggplot2::ggplot(s, ggplot2::aes(x = .data[[pcs[r]]], fill = .data$group)) +
            ggplot2::geom_density(alpha = 0.35, colour = NA) +
            ggplot2::scale_fill_manual(values = pal) +
            ggplot2::annotate("text", x = Inf, y = Inf, label = lbl_pc, hjust = 1.1, vjust = 1.2, size = 2.4,
                              fontface = "bold") +
            ggplot2::theme_void() +
            ggplot2::theme(legend.position = "none", panel.border = ggplot2::element_rect(colour = "#CCCCCC", fill = NA))
        } else {
          panels[[idx]] <- ggplot2::ggplot(
            s, ggplot2::aes(x = .data[[pcs[cc]]], y = .data[[pcs[r]]], colour = .data$group)
          ) +
            ggplot2::geom_point(size = 0.9, alpha = 0.8) +
            ggplot2::scale_colour_manual(values = pal) +
            ggplot2::theme_void() +
            ggplot2::theme(legend.position = "none", panel.border = ggplot2::element_rect(colour = "#DDDDDD", fill = NA))
        }
      }
    }
    ov <- patchwork::wrap_plots(panels, ncol = np) +
      patchwork::plot_annotation(title = sprintf("PCA Pairwise Overview (PC1-PC%d)", np))
    out$pca_overview <- list(
      plot = ov, height_ratio = 0.95, spec = list(type = "overview", data = "results/scores.parquet")
    )
  }
  out
}
