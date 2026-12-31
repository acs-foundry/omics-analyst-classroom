plot <- function(results, params, style) {
  s <- results$scores
  sm <- results$summary
  show_el <- isTRUE(params$show_ellipses %||% TRUE)
  show_lbl <- isTRUE(params$show_labels %||% FALSE)
  top_n <- as.integer(params$vip_top_n %||% 15L)
  vip_thr <- as.numeric(params$vip_threshold %||% 1.0)
  pcorr_thr <- as.numeric(params$splot_pcorr %||% 0.5)

  scores <- oa_scores_plot(
    s, "p1", "o1", "T score [1]", "Orthogonal T score [1]",
    sprintf("OPLS-DA scores (R2Y %.2f, Q2 %.2f)", sm$R2Y, sm$Q2), style,
    show_ellipses = show_el, show_labels = show_lbl
  )
  vip <- oa_importance_plot(
    results$vip, "VIP", "VIP scores",
    sprintf("Important features (OPLS-DA VIP, top %d)", top_n),
    style, top = top_n, threshold = vip_thr
  )

  out <- list(
    oplsda_scores = list(plot = scores, spec = list(type = "scores", data = "results/scores.parquet")),
    oplsda_vip = list(
      plot = vip,
      height_ratio = min(1.5, max(0.85, 0.45 + top_n * 0.025)),
      spec = list(type = "importance", data = "results/vip.parquet")
    )
  )

  # OPLS-DA S-plot (p[1] covariance vs p(corr)[1] correlation, estilo MetaboAnalyst)
  sp <- results$splot
  if (!is.null(sp) && nrow(sp) > 0L) {
    sp$highlight <- abs(sp$pcorr1) >= pcorr_thr & sp$VIP >= vip_thr
    top_sp <- sp[order(-abs(sp$pcorr1) * sp$VIP), , drop = FALSE][seq_len(min(top_n, nrow(sp))), , drop = FALSE]
    splot_p <- ggplot2::ggplot(sp, ggplot2::aes(x = .data$p1, y = .data$pcorr1)) +
      ggplot2::geom_hline(yintercept = c(-pcorr_thr, pcorr_thr), linetype = "dashed", colour = "#BBBBBB",
                          linewidth = 0.35) +
      ggplot2::geom_vline(xintercept = 0, linetype = "dotted", colour = "#CCCCCC", linewidth = 0.35) +
      ggplot2::geom_point(ggplot2::aes(colour = .data$highlight), size = style$point_size * 1.4, alpha = 0.8,
                          show.legend = FALSE) +
      ggplot2::scale_colour_manual(values = c("FALSE" = "#9AA3B8", "TRUE" = "#B2182B")) +
      ggrepel::geom_text_repel(
        data = top_sp, ggplot2::aes(label = .data$feature_id),
        size = 2.3, colour = "#1A1A1A", max.overlaps = 25, box.padding = 0.25
      ) +
      ggplot2::labs(
        x = "p[1] (Modeled covariance)",
        y = "p(corr)[1] (Modeled correlation)",
        title = sprintf("OPLS-DA S-Plot (|p(corr)| >= %.2f, VIP >= %.1f)", pcorr_thr, vip_thr)
      ) + style$theme
    out$oplsda_splot <- list(plot = splot_p, spec = list(type = "splot", data = "results/splot.parquet"))
  }

  # Model Overview (R2X / R2Y / Q2 por componente predictivo + ortogonal)
  cv <- results$cv_perf
  if (!is.null(cv) && nrow(cv) >= 1L && "label" %in% names(cv)) {
    long_ov <- do.call(rbind, lapply(c("R2X", "R2Y", "Q2"), function(m) {
      data.frame(
        component = factor(cv$label, levels = cv$label),
        metric = m,
        value = as.numeric(cv[[m]]),
        stringsAsFactors = FALSE
      )
    }))
    long_ov <- long_ov[is.finite(long_ov$value), , drop = FALSE]
    if (nrow(long_ov)) {
      ov_p <- ggplot2::ggplot(long_ov, ggplot2::aes(x = .data$component, y = .data$value, fill = .data$metric)) +
        ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.7), width = 0.62) +
        ggplot2::scale_fill_manual(values = c("R2X" = "#8491B4", "R2Y" = "#00A087", "Q2" = "#E64B35")) +
        ggplot2::labs(
          x = "Model component (p = predictive, o = orthogonal)", y = "Fraction of variance", fill = NULL,
          title = sprintf("OPLS-DA Model Overview (R2X=%.2f, R2Y=%.2f, Q2=%.2f)", sm$R2X, sm$R2Y, sm$Q2)
        ) + style$theme
      out$oplsda_overview <- list(plot = ov_p, spec = list(type = "overview", data = "results/cv_perf.parquet"))
    }
  }

  pm <- results$permutations
  if (!is.null(pm) && nrow(pm) > 1L) {
    out$oplsda_permutation <- list(
      plot = oa_permutation_plot(pm, sm, style),
      spec = list(type = "permutation", data = "results/permutations.parquet")
    )
  }
  out
}
