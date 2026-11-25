# Univariate statistics: Volcano Plot (Welch, Student, limma moderated t-test, Wilcoxon),
# multi-class One-Way ANOVA / Kruskal-Wallis + Tukey/Pairwise post-hoc, and Feature Inspector.

compute_fold_change <- function(fc_mat, idx1, idx2, fc_is_log2 = FALSE) {
  mean1 <- colMeans(fc_mat[idx1, , drop = FALSE], na.rm = TRUE)
  mean2 <- colMeans(fc_mat[idx2, , drop = FALSE], na.rm = TRUE)
  if (isTRUE(fc_is_log2)) {
    log2fc <- mean1 - mean2
    fc <- 2^log2fc
    return(list(fc = fc, log2fc = log2fc, mean1 = mean1, mean2 = mean2))
  }
  if (any(fc_mat < 0, na.rm = TRUE)) {
    # Fallback to difference when negative values exist in unflagged data
    log2fc <- mean1 - mean2
    fc <- 2^log2fc
    return(list(fc = fc, log2fc = log2fc, mean1 = mean1, mean2 = mean2))
  }
  pos_vals <- fc_mat[fc_mat > 0]
  eps <- if (length(pos_vals)) min(pos_vals, na.rm = TRUE) / 10 else 1e-8
  if (!is.finite(eps) || eps <= 0) eps <- 1e-8
  fc <- (mean1 + eps) / (mean2 + eps)
  log2fc <- log2(fc)
  list(fc = fc, log2fc = log2fc, mean1 = mean1, mean2 = mean2)
}

run_volcano <- function(
  norm,
  fc_mat,
  class,
  fc_threshold = 2,
  group1 = NULL,
  group2 = NULL,
  comparison = "forward",
  paired = FALSE,
  test_method = c("welch", "student", "limma", "wilcoxon"),
  p_threshold = 0.05,
  pval_type = c("fdr", "raw"),
  fc_is_log2 = FALSE,
  top_labels = 12L
) {
  test_method <- match.arg(test_method)
  pval_type <- match.arg(pval_type)
  lv <- levels(class)
  if (length(lv) < 2) {
    stop("Volcano plot requires at least two classes.")
  }

  # Allow explicit pair selection (works seamlessly for 2-class AND >=3-class datasets)
  if (!is.null(group1) && !is.null(group2) && group1 %in% lv && group2 %in% lv && group1 != group2) {
    g1 <- group1
    g2 <- group2
  } else {
    g1 <- if (comparison == "reverse") lv[2] else lv[1]
    g2 <- if (comparison == "reverse") lv[1] else lv[2]
  }

  idx1 <- which(class == g1)
  idx2 <- which(class == g2)
  if (length(idx1) < 2 || length(idx2) < 2) {
    stop(sprintf("Volcano plot requires >= 2 samples in both '%s' (%d) and '%s' (%d).", g1, length(idx1), g2, length(idx2)))
  }
  if (paired && length(idx1) != length(idx2)) {
    stop("Paired analysis requires equal sample sizes in both selected groups.")
  }

  notes <- character()
  actual_method <- test_method
  p_values <- rep(NA_real_, ncol(norm))
  t_stats <- rep(NA_real_, ncol(norm))
  names(p_values) <- colnames(norm)
  names(t_stats) <- colnames(norm)

  if (test_method == "limma") {
    if (requireNamespace("limma", quietly = TRUE)) {
      sub_idx <- c(idx1, idx2)
      grp <- factor(c(rep("G1", length(idx1)), rep("G2", length(idx2))), levels = c("G2", "G1"))
      expr <- t(norm[sub_idx, , drop = FALSE])
      if (paired) {
        pair_id <- factor(c(seq_along(idx1), seq_along(idx2)))
        design <- stats::model.matrix(~ pair_id + grp)
      } else {
        design <- stats::model.matrix(~ grp)
      }
      fit <- limma::lmFit(expr, design)
      fit <- limma::eBayes(fit)
      coef_col <- ncol(design)
      p_values <- fit$p.value[, coef_col]
      t_stats <- fit$t[, coef_col]
      notes <- c(notes, "Used limma Empirical Bayes moderated t-test (ProteoAnalyst standard).")
    } else {
      actual_method <- "welch"
      notes <- c(notes, "Package 'limma' is not installed in this R session; fell back to Welch t-test (installed in Docker image).")
    }
  }

  if (actual_method != "limma") {
    for (j in seq_len(ncol(norm))) {
      x <- norm[idx1, j]
      y <- norm[idx2, j]
      res <- tryCatch({
        if (actual_method == "wilcoxon") {
          suppressWarnings(stats::wilcox.test(x, y, paired = paired))
        } else {
          stats::t.test(x, y, paired = paired, var.equal = identical(actual_method, "student"))
        }
      }, error = function(e) NULL)
      if (!is.null(res)) {
        p_values[j] <- res$p.value
        t_stats[j] <- unname(res$statistic)
      }
    }
  }

  p_adj <- stats::p.adjust(p_values, method = "BH")
  used_p <- if (pval_type == "fdr") p_adj else p_values

  fc_res <- compute_fold_change(fc_mat, idx1, idx2, fc_is_log2 = fc_is_log2)
  fc <- fc_res$fc
  log2fc <- fc_res$log2fc

  log2_cut <- log2(max(fc_threshold, 1.0001))
  significant <- !is.na(used_p) & used_p <= p_threshold & is.finite(log2fc) & abs(log2fc) >= log2_cut

  up_label <- sprintf("Up in %s", g1)
  down_label <- sprintf("Up in %s", g2)
  ns_label <- "Not significant"

  direction <- ifelse(
    significant & log2fc > 0, up_label,
    ifelse(significant & log2fc < 0, down_label, ns_label)
  )
  direction <- factor(direction, levels = c(up_label, down_label, ns_label))

  # Named colors prevent alphabetical color inversion bug!
  dir_colors <- stats::setNames(c("#D55E00", "#0072B2", "#94A3B8"), c(up_label, down_label, ns_label))

  safe_p <- pmax(used_p, 1e-300)
  table <- data.frame(
    Feature = names(p_values),
    Mean_G1 = round(fc_res$mean1, 4),
    Mean_G2 = round(fc_res$mean2, 4),
    FC = round(fc, 4),
    log2FC = round(log2fc, 4),
    Statistic = round(t_stats, 4),
    p.value = signif(p_values, 4),
    FDR = signif(p_adj, 4),
    used.p = signif(used_p, 4),
    minus.log10.p = round(-log10(safe_p), 4),
    Significant = significant,
    Direction = as.character(direction),
    check.names = FALSE
  )
  names(table)[2:3] <- c(paste0("Mean_", g1), paste0("Mean_", g2))
  table <- table[order(table$used.p, -abs(table$log2FC)), , drop = FALSE]

  plot_df <- table
  plot_df$Direction <- factor(plot_df$Direction, levels = c(up_label, down_label, ns_label))

  n_up <- sum(plot_df$Direction == up_label, na.rm = TRUE)
  n_down <- sum(plot_df$Direction == down_label, na.rm = TRUE)

  plot <- ggplot2::ggplot(plot_df, ggplot2::aes(x = log2FC, y = minus.log10.p, color = Direction)) +
    ggplot2::geom_point(size = 2.4, alpha = 0.85) +
    ggplot2::geom_vline(xintercept = c(-log2_cut, log2_cut), linetype = "dashed", color = "#64748B", linewidth = 0.5) +
    ggplot2::geom_hline(yintercept = -log10(p_threshold), linetype = "dashed", color = "#64748B", linewidth = 0.5) +
    ggplot2::scale_color_manual(values = dir_colors, drop = FALSE) +
    ggplot2::labs(
      title = sprintf("Volcano Plot: %s vs %s", g1, g2),
      subtitle = sprintf("Method: %s | %s <= %.3g & |FC| >= %.2g | %d up, %d down",
                         actual_method, toupper(pval_type), p_threshold, fc_threshold, n_up, n_down),
      x = sprintf("log2 fold change (%s / %s)", g1, g2),
      y = if (pval_type == "fdr") "-log10(FDR)" else "-log10(raw p-value)",
      color = NULL
    ) +
    theme_omics()

  top <- head(plot_df[plot_df$Significant, , drop = FALSE], max(0L, as.integer(top_labels)))
  if (nrow(top) > 0 && requireNamespace("ggrepel", quietly = TRUE)) {
    plot <- plot + ggrepel::geom_text_repel(
      data = top,
      ggplot2::aes(label = Feature),
      size = 3.1,
      max.overlaps = 25,
      box.padding = 0.35,
      show.legend = FALSE
    )
  }

  list(
    table = table,
    plot = plot,
    group1 = g1,
    group2 = g2,
    method = actual_method,
    n_up = n_up,
    n_down = n_down,
    notes = notes
  )
}

# One-Way ANOVA or Kruskal-Wallis for multi-class datasets (>= 2 groups)
run_multigroup_anova <- function(norm, class, method = c("anova", "kruskal"), p_threshold = 0.05) {
  method <- match.arg(method)
  if (nlevels(class) < 2) stop("At least two classes are required.")

  res_list <- lapply(seq_len(ncol(norm)), function(j) {
    vals <- norm[, j]
    fit <- tryCatch({
      if (method == "kruskal") {
        kt <- stats::kruskal.test(vals ~ class)
        c(stat = unname(kt$statistic), p = kt$p.value)
      } else {
        av <- summary(stats::aov(vals ~ class))[[1]]
        c(stat = av[["F value"]][1], p = av[["Pr(>F)"]][1])
      }
    }, error = function(e) c(stat = NA_real_, p = NA_real_))
    data.frame(
      Feature = colnames(norm)[j],
      Statistic = unname(fit["stat"]),
      p.value = unname(fit["p"]),
      check.names = FALSE
    )
  })
  tbl <- do.call(rbind, res_list)
  tbl$FDR <- stats::p.adjust(tbl$p.value, method = "BH")
  tbl$minus.log10.FDR <- -log10(pmax(tbl$FDR, 1e-300))
  tbl$Significant <- !is.na(tbl$FDR) & tbl$FDR <= p_threshold
  tbl$Index <- seq_len(nrow(tbl))
  tbl_sorted <- tbl[order(tbl$FDR, tbl$p.value), , drop = FALSE]

  plot_df <- tbl
  plot_df$Status <- ifelse(plot_df$Significant, "Significant (FDR)", "Not significant")
  p <- ggplot2::ggplot(plot_df, ggplot2::aes(x = Index, y = minus.log10.FDR, color = Status)) +
    ggplot2::geom_point(size = 2.4, alpha = 0.88) +
    ggplot2::geom_hline(yintercept = -log10(p_threshold), linetype = "dashed", color = "#64748B") +
    ggplot2::scale_color_manual(values = c("Significant (FDR)" = "#D55E00", "Not significant" = "#94A3B8")) +
    ggplot2::labs(
      title = if (method == "anova") "One-Way ANOVA Overview" else "Kruskal-Wallis Overview",
      subtitle = sprintf("%d of %d features significant at FDR <= %.3g", sum(plot_df$Significant, na.rm = TRUE), nrow(plot_df), p_threshold),
      x = "Feature index",
      y = "-log10(FDR)",
      color = NULL
    ) +
    theme_omics()

  top <- head(tbl_sorted[tbl_sorted$Significant, , drop = FALSE], 10)
  if (nrow(top) > 0 && requireNamespace("ggrepel", quietly = TRUE)) {
    top$Status <- "Significant (FDR)"
    p <- p + ggrepel::geom_text_repel(data = top, ggplot2::aes(label = Feature), size = 3, show.legend = FALSE)
  }

  list(table = tbl_sorted[, c("Feature", "Statistic", "p.value", "FDR", "Significant")], plot = p, method = method)
}

run_posthoc_feature <- function(norm, class, feature, method = c("anova", "kruskal")) {
  method <- match.arg(method)
  if (!feature %in% colnames(norm)) stop("Selected feature not found.")
  vals <- norm[, feature]
  if (method == "anova") {
    tk <- stats::TukeyHSD(stats::aov(vals ~ class))[[1]]
    df <- data.frame(
      Comparison = rownames(tk),
      Difference = round(tk[, "diff"], 4),
      Lower95 = round(tk[, "lwr"], 4),
      Upper95 = round(tk[, "upr"], 4),
      Adjusted_p = signif(tk[, "p adj"], 4),
      check.names = FALSE,
      row.names = NULL
    )
    return(df)
  }
  pw <- suppressWarnings(stats::pairwise.wilcox.test(vals, class, p.adjust.method = "BH"))
  pm <- pw$p.value
  out <- list()
  for (r in rownames(pm)) {
    for (c_ in colnames(pm)) {
      if (!is.na(pm[r, c_])) {
        out[[length(out) + 1L]] <- data.frame(
          Comparison = sprintf("%s vs %s", r, c_),
          Adjusted_p = signif(pm[r, c_], 4),
          check.names = FALSE
        )
      }
    }
  }
  if (!length(out)) return(data.frame(Comparison = character(), Adjusted_p = numeric()))
  do.call(rbind, out)
}

# Single-feature distribution plot (violin + boxplot + jittered points)
plot_feature_distribution <- function(mat, class, feature, y_label = "Normalized abundance") {
  if (!feature %in% colnames(mat)) stop("Feature not found in matrix.")
  df <- data.frame(
    Sample = rownames(mat),
    Class = class,
    Value = as.numeric(mat[, feature]),
    check.names = FALSE
  )
  pal <- get_class_palette(class)
  pval <- tryCatch({
    if (nlevels(class) == 2) stats::t.test(Value ~ Class, data = df)$p.value
    else summary(stats::aov(Value ~ Class, data = df))[[1]][["Pr(>F)"]][1]
  }, error = function(e) NA_real_)
  sub_txt <- if (is.finite(pval)) {
    sprintf("%s p = %.3g | n = %d samples", if (nlevels(class) == 2) "Welch t-test" else "One-way ANOVA", pval, nrow(df))
  } else {
    sprintf("n = %d samples", nrow(df))
  }

  ggplot2::ggplot(df, ggplot2::aes(x = Class, y = Value, fill = Class, color = Class)) +
    ggplot2::geom_violin(alpha = 0.22, width = 0.72, color = NA) +
    ggplot2::geom_boxplot(width = 0.34, alpha = 0.65, outlier.shape = NA, color = "#132A3E", linewidth = 0.5) +
    ggplot2::geom_jitter(width = 0.12, size = 2.4, alpha = 0.9) +
    ggplot2::scale_fill_manual(values = pal) +
    ggplot2::scale_color_manual(values = pal) +
    ggplot2::labs(title = feature, subtitle = sub_txt, x = NULL, y = y_label) +
    theme_omics() +
    ggplot2::theme(legend.position = "none")
}

# Feature ranking helper used by Heatmap and summaries (works for 2 and >= 3 classes)
feature_ranking_table <- function(mat, class, criterion = c("pvalue", "variance", "log2fc"), fc_mat = mat, fc_is_log2 = FALSE) {
  criterion <- match.arg(criterion)
  if (criterion == "variance") {
    vars <- apply(mat, 2, stats::var, na.rm = TRUE)
    tbl <- data.frame(
      Feature = names(vars),
      p.value = NA_real_,
      FDR = NA_real_,
      RankingMetric = vars,
      RankingMethod = "Feature variance",
      check.names = FALSE
    )
    return(tbl[order(tbl$RankingMetric, decreasing = TRUE), , drop = FALSE])
  }

  if (criterion == "log2fc" && nlevels(class) == 2) {
    lv <- levels(class)
    fc_r <- compute_fold_change(fc_mat, which(class == lv[2]), which(class == lv[1]), fc_is_log2 = fc_is_log2)
    tbl <- data.frame(
      Feature = colnames(mat),
      log2FC = fc_r$log2fc,
      RankingMetric = abs(fc_r$log2fc),
      RankingMethod = sprintf("Absolute log2FC (%s vs %s)", lv[2], lv[1]),
      check.names = FALSE
    )
    return(tbl[order(tbl$RankingMetric, decreasing = TRUE), , drop = FALSE])
  }

  if (nlevels(class) == 2) {
    lv <- levels(class)
    idx1 <- class == lv[1]
    idx2 <- class == lv[2]
    pvals <- vapply(seq_len(ncol(mat)), function(j) {
      res <- tryCatch(stats::t.test(mat[idx1, j], mat[idx2, j]), error = function(e) NULL)
      if (is.null(res)) NA_real_ else res$p.value
    }, numeric(1))
    tbl <- data.frame(
      Feature = colnames(mat),
      p.value = pvals,
      FDR = stats::p.adjust(pvals, method = "BH"),
      RankingMetric = -log10(pmax(pvals, 1e-300)),
      RankingMethod = sprintf("Welch t-test (%s vs %s)", lv[1], lv[2]),
      check.names = FALSE
    )
    return(tbl[order(tbl$p.value, decreasing = FALSE, na.last = TRUE), , drop = FALSE])
  }

  av <- run_multigroup_anova(mat, class, method = "anova")
  tbl <- av$table
  tbl$RankingMetric <- -log10(pmax(tbl$p.value, 1e-300))
  tbl$RankingMethod <- sprintf("One-way ANOVA (%d classes)", nlevels(class))
  tbl
}

# Backward-compatible alias
feature_ttest_table <- function(mat, class) {
  feature_ranking_table(mat, class, criterion = "pvalue")
}

# ---------------------------------------------------------------------------
# Correlation Heatmap (Feature-Feature or Sample-Sample, MetaboAnalyst style)
# ---------------------------------------------------------------------------
run_correlation_heatmap <- function(norm, method = c("pearson", "spearman"), target = c("features", "samples"), top_n = 30L) {
  method <- match.arg(method)
  target <- match.arg(target)
  mat <- norm[, colSums(is.na(norm)) == 0, drop = FALSE]
  mat <- mat[, apply(mat, 2, stats::sd, na.rm = TRUE) > 0, drop = FALSE]
  if (ncol(mat) < 2 || nrow(mat) < 3) {
    stop("Correlation heatmap requires >= 3 samples and >= 2 non-constant features.")
  }

  if (target == "features") {
    vars <- apply(mat, 2, stats::var, na.rm = TRUE)
    keep <- head(names(sort(vars, decreasing = TRUE)), min(max(2L, as.integer(top_n)), ncol(mat)))
    sub <- mat[, keep, drop = FALSE]
    cmat <- suppressWarnings(stats::cor(sub, method = method, use = "pairwise.complete.obs"))
  } else {
    cmat <- suppressWarnings(stats::cor(t(mat), method = method, use = "pairwise.complete.obs"))
  }
  cmat[!is.finite(cmat)] <- 0
  diag(cmat) <- 1

  dmat <- 1 - cmat
  dmat[dmat < 0] <- 0
  hc <- stats::hclust(stats::as.dist(dmat), method = "ward.D2")
  ord <- rownames(cmat)[hc$order]
  cmat_ord <- cmat[ord, ord, drop = FALSE]

  long_df <- expand.grid(Row = ord, Col = ord, stringsAsFactors = FALSE)
  long_df$Correlation <- as.vector(cmat_ord)
  long_df$Row <- factor(long_df$Row, levels = rev(ord))
  long_df$Col <- factor(long_df$Col, levels = ord)

  p <- ggplot2::ggplot(long_df, ggplot2::aes(x = Col, y = Row, fill = Correlation)) +
    ggplot2::geom_tile() +
    ggplot2::scale_fill_gradient2(low = "#2166AC", mid = "#F7FBFF", high = "#B2182B", midpoint = 0, limits = c(-1, 1)) +
    ggplot2::coord_equal() +
    ggplot2::labs(
      title = sprintf("%s Correlation Heatmap (%s, n = %d)",
                      tools::toTitleCase(method),
                      if (target == "features") "Top features" else "Samples",
                      nrow(cmat_ord)),
      x = NULL,
      y = NULL,
      fill = "r"
    ) +
    theme_omics(base_size = 10) +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(angle = 45, hjust = 1),
      panel.grid = ggplot2::element_blank()
    )

  list(matrix = cmat_ord, plot = p, method = method, target = target)
}

# ---------------------------------------------------------------------------
# PatternHunter (MetaboAnalyst): correlate all features against a target
# feature OR against a custom group-level pattern (e.g. "1-2-3" linear trend)
# ---------------------------------------------------------------------------
run_pattern_hunter <- function(
  norm,
  class,
  mode = c("feature", "trend"),
  target_feature = NULL,
  pattern_str = NULL,
  method = c("pearson", "spearman"),
  top_n = 20L
) {
  mode <- match.arg(mode)
  method <- match.arg(method)
  mat <- norm[, colSums(is.na(norm)) == 0, drop = FALSE]
  if (ncol(mat) < 2 || nrow(mat) < 4) {
    stop("PatternHunter requires >= 4 samples and >= 2 complete features.")
  }

  if (mode == "feature") {
    if (is.null(target_feature) || !target_feature %in% colnames(mat)) {
      target_feature <- colnames(mat)[1]
    }
    ref_vec <- mat[, target_feature]
    cand_cols <- setdiff(colnames(mat), target_feature)
    subtitle_txt <- sprintf("Top correlations (%s) with target feature: %s", method, target_feature)
  } else {
    lv <- levels(class)
    if (is.null(pattern_str) || !nzchar(trimws(pattern_str))) {
      nums <- seq_along(lv)
    } else {
      parts <- trimws(unlist(strsplit(pattern_str, "[-,;\\s]+")))
      nums <- suppressWarnings(as.numeric(parts))
      if (length(nums) != length(lv) || any(!is.finite(nums))) {
        stop(sprintf("Pattern must contain %d numeric values (one per class: %s), e.g. '%s'.",
                     length(lv), paste(lv, collapse = ", "), paste(seq_along(lv), collapse = "-")))
      }
    }
    if (stats::sd(nums) == 0) stop("Group pattern must not be constant (e.g. use '1-2-3' or '1-3-2').")
    ref_vec <- nums[as.integer(class)]
    cand_cols <- colnames(mat)
    subtitle_txt <- sprintf("Top correlations (%s) with group trend %s across [%s]",
                            method, paste(nums, collapse = "-"), paste(lv, collapse = " -> "))
  }

  rows <- lapply(cand_cols, function(fn) {
    x <- mat[, fn]
    ct <- tryCatch(suppressWarnings(stats::cor.test(x, ref_vec, method = method)), error = function(e) NULL)
    data.frame(
      Feature = fn,
      Correlation = if (is.null(ct)) NA_real_ else unname(ct$estimate),
      p.value = if (is.null(ct)) NA_real_ else ct$p.value,
      check.names = FALSE
    )
  })
  tbl <- do.call(rbind, rows)
  tbl <- tbl[is.finite(tbl$Correlation), , drop = FALSE]
  tbl$FDR <- stats::p.adjust(tbl$p.value, method = "BH")
  tbl$Direction <- ifelse(tbl$Correlation >= 0, "Positive", "Negative")
  tbl <- tbl[order(abs(tbl$Correlation), decreasing = TRUE), , drop = FALSE]
  tbl$Correlation <- round(tbl$Correlation, 4)
  tbl$p.value <- signif(tbl$p.value, 4)
  tbl$FDR <- signif(tbl$FDR, 4)

  top_df <- head(tbl, max(3L, as.integer(top_n)))
  p <- ggplot2::ggplot(top_df, ggplot2::aes(x = stats::reorder(Feature, Correlation), y = Correlation, fill = Direction)) +
    ggplot2::geom_col(width = 0.72) +
    ggplot2::geom_hline(yintercept = 0, color = "#334E68", linewidth = 0.5) +
    ggplot2::coord_flip(ylim = c(-1.05, 1.05)) +
    ggplot2::scale_fill_manual(values = c("Positive" = "#D55E00", "Negative" = "#0072B2")) +
    ggplot2::labs(
      title = sprintf("PatternHunter (Top %d Correlated Features)", nrow(top_df)),
      subtitle = subtitle_txt,
      x = NULL,
      y = sprintf("Correlation (%s r)", method),
      fill = NULL
    ) +
    theme_omics()

  list(table = tbl, plot = p, mode = mode, subtitle = subtitle_txt)
}
