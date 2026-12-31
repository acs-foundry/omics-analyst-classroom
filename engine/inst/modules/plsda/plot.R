plot <- function(results, params, style) {
  s <- results$scores
  sm <- results$summary
  y2 <- if ("p2" %in% names(s)) "p2" else "p1"
  show_el <- isTRUE(params$show_ellipses %||% TRUE)
  show_lbl <- isTRUE(params$show_labels %||% FALSE)
  top_n <- as.integer(params$vip_top_n %||% 15L)
  vip_thr <- as.numeric(params$vip_threshold %||% 1.0)

  scores <- oa_scores_plot(
    s, "p1", y2, "Component 1", if (y2 == "p2") "Component 2" else "Component 1",
    sprintf("PLS-DA scores (R2Y %.2f, Q2 %.2f)", sm$R2Y, sm$Q2), style,
    show_ellipses = show_el, show_labels = show_lbl
  )
  vip <- oa_importance_plot(
    results$vip, "VIP", "VIP scores",
    sprintf("Important features (PLS-DA VIP, top %d)", top_n),
    style, top = top_n, threshold = vip_thr
  )

  out <- list(
    plsda_scores = list(plot = scores, spec = list(type = "scores", data = "results/scores.parquet")),
    plsda_vip = list(
      plot = vip,
      height_ratio = min(1.5, max(0.85, 0.45 + top_n * 0.025)),
      spec = list(type = "importance", data = "results/vip.parquet")
    )
  )

  # Loadings plot con ggrepel sobre top VIP
  ld <- results$loadings
  if (!is.null(ld) && "p1" %in% names(ld)) {
    ly <- if ("p2" %in% names(ld)) "p2" else "p1"
    v_tbl <- results$vip
    ld$VIP <- v_tbl$VIP[match(ld$feature_id, v_tbl$feature_id)]
    ld$is_top <- ld$feature_id %in% v_tbl$feature_id[order(-v_tbl$VIP)][seq_len(min(top_n, nrow(v_tbl)))]
    top_ld <- ld[ld$is_top, , drop = FALSE]
    load_p <- ggplot2::ggplot(ld, ggplot2::aes(x = .data$p1, y = .data[[ly]])) +
      ggplot2::geom_hline(yintercept = 0, linetype = "dashed", colour = "#CCCCCC", linewidth = 0.3) +
      ggplot2::geom_vline(xintercept = 0, linetype = "dashed", colour = "#CCCCCC", linewidth = 0.3) +
      ggplot2::geom_point(ggplot2::aes(colour = .data$is_top), size = style$point_size * 1.2, alpha = 0.75,
                          show.legend = FALSE) +
      ggplot2::scale_colour_manual(values = c("FALSE" = "#9AA3B8", "TRUE" = "#B2182B")) +
      ggrepel::geom_text_repel(
        data = top_ld, ggplot2::aes(label = .data$feature_id),
        size = 2.3, colour = "#1A1A1A", max.overlaps = 25
      ) +
      ggplot2::labs(x = "Loadings 1", y = if (ly == "p2") "Loadings 2" else "Loadings 1",
                    title = "PLS-DA Loadings") + style$theme
    out$plsda_loadings <- list(plot = load_p, spec = list(type = "loadings", data = "results/loadings.parquet"))
  }

  # CV Performance plot (Accuracy / R2Y / Q2 por componente, estilo MetaboAnalyst)
  cv <- results$cv_perf
  if (!is.null(cv) && nrow(cv) >= 1L && all(c("component", "R2Y", "Q2") %in% names(cv))) {
    metrics <- intersect(c("accuracy", "R2Y", "Q2"), names(cv))
    long_cv <- do.call(rbind, lapply(metrics, function(m) {
      data.frame(
        component = factor(cv$component),
        metric = if (identical(m, "accuracy")) "Accuracy" else m,
        value = as.numeric(cv[[m]]),
        stringsAsFactors = FALSE
      )
    }))
    best_c <- cv$component[which.max(cv$Q2)]
    best_q <- max(cv$Q2, na.rm = TRUE)
    cv_p <- ggplot2::ggplot(long_cv, ggplot2::aes(x = .data$component, y = .data$value, fill = .data$metric)) +
      ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.75), width = 0.68) +
      ggplot2::scale_fill_manual(values = c("Accuracy" = "#3C5488", "R2Y" = "#00A087", "Q2" = "#E64B35")) +
      ggplot2::annotate("text", x = factor(best_c), y = best_q + 0.05, label = "*", colour = "#B2182B", size = 5) +
      ggplot2::labs(
        x = "Number of components", y = "Performance measure", fill = NULL,
        title = sprintf("PLS-DA Cross-Validation (best Q2 at %d comp.)", best_c)
      ) + style$theme
    out$plsda_cv <- list(plot = cv_p, spec = list(type = "cv", data = "results/cv_perf.parquet"))
  }

  pm <- results$permutations
  if (!is.null(pm) && nrow(pm) > 1L) {
    out$plsda_permutation <- list(
      plot = oa_permutation_plot(pm, sm, style),
      spec = list(type = "permutation", data = "results/permutations.parquet")
    )
  }
  out
}
