# Biomarker discovery & validation (AUROC with 95% CI, Youden optimal cutoff on original scale,
# AUC ranking with CI error bars, and unbiased Stratified Cross-Validated Multivariate Panel ROC).

.roc_single <- function(values, binary_y, positive_label, negative_label, n_boot = 400L, seed = 42L) {
  finite <- is.finite(values) & !is.na(binary_y)
  values <- as.numeric(values[finite])
  y <- as.logical(binary_y[finite])
  n_pos <- sum(y)
  n_neg <- sum(!y)

  if (n_pos < 2L || n_neg < 2L || length(unique(values)) < 2L) {
    return(list(
      auc = NA_real_, ci_low = NA_real_, ci_high = NA_real_, raw_auc = NA_real_,
      direction = "Unavailable", p_value = NA_real_,
      best_cutoff = NA_real_, best_sensitivity = NA_real_, best_specificity = NA_real_,
      youden_j = NA_real_, ppv = NA_real_, npv = NA_real_,
      points = data.frame(FPR = c(0, 1), TPR = c(0, 1), Threshold = NA_real_)
    ))
  }

  ranks <- rank(values, ties.method = "average")
  raw_auc <- (sum(ranks[y]) - n_pos * (n_pos + 1) / 2) / (n_pos * n_neg)
  higher_is_pos <- raw_auc >= 0.5
  direction <- if (higher_is_pos) paste("Higher in", positive_label) else paste("Lower in", positive_label)
  auc <- max(raw_auc, 1 - raw_auc)
  mw_p <- tryCatch(suppressWarnings(stats::wilcox.test(values[y], values[!y])$p.value), error = function(e) NA_real_)

  # 95% CI via DeLong (pROC) when available, else deterministic stratified bootstrap
  ci_low <- NA_real_
  ci_high <- NA_real_
  if (requireNamespace("pROC", quietly = TRUE)) {
    roc_obj <- tryCatch(
      pROC::roc(response = factor(ifelse(y, 1, 0), levels = c(0, 1)),
                predictor = if (higher_is_pos) values else -values,
                direction = "<", quiet = TRUE),
      error = function(e) NULL
    )
    if (!is.null(roc_obj)) {
      ci <- tryCatch(suppressWarnings(as.numeric(pROC::ci.auc(roc_obj, method = "delong"))), error = function(e) NULL)
      if (!is.null(ci) && length(ci) == 3L && all(is.finite(ci))) {
        ci_low <- max(0, ci[1])
        ci_high <- min(1, ci[3])
      }
    }
  }
  if (!is.finite(ci_low) || !is.finite(ci_high)) {
    set.seed(seed)
    pos_v <- values[y]
    neg_v <- values[!y]
    boot_aucs <- vapply(seq_len(n_boot), function(b) {
      bp <- sample(pos_v, n_pos, replace = TRUE)
      bn <- sample(neg_v, n_neg, replace = TRUE)
      r <- rank(c(bp, bn), ties.method = "average")
      a <- (sum(r[seq_len(n_pos)]) - n_pos * (n_pos + 1) / 2) / (n_pos * n_neg)
      if (higher_is_pos) a else 1 - a
    }, numeric(1))
    qs <- stats::quantile(boot_aucs, probs = c(0.025, 0.975), na.rm = TRUE)
    ci_low <- max(0, unname(qs[1]))
    ci_high <- min(1, unname(qs[2]))
  }

  # Compute ROC curve thresholds directly on ORIGINAL scale (no confusing sign inversion!)
  uniq_vals <- sort(unique(values))
  mids <- if (length(uniq_vals) > 1L) (uniq_vals[-1] + uniq_vals[-length(uniq_vals)]) / 2 else uniq_vals
  thresholds <- c(-Inf, mids, Inf)

  pts <- do.call(rbind, lapply(thresholds, function(th) {
    pred_pos <- if (higher_is_pos) (values >= th) else (values <= th)
    tp <- sum(pred_pos & y)
    fp <- sum(pred_pos & !y)
    tn <- sum(!pred_pos & !y)
    fn <- sum(!pred_pos & y)
    data.frame(
      FPR = fp / n_neg,
      TPR = tp / n_pos,
      Threshold = th,
      PPV = if ((tp + fp) > 0) tp / (tp + fp) else NA_real_,
      NPV = if ((tn + fn) > 0) tn / (tn + fn) else NA_real_
    )
  }))
  pts <- pts[order(pts$FPR, pts$TPR), , drop = FALSE]

  # Pick best finite Youden J threshold
  finite_rows <- which(is.finite(pts$Threshold))
  youden <- pts$TPR[finite_rows] - pts$FPR[finite_rows]
  best_idx <- finite_rows[which.max(youden)]

  list(
    auc = auc,
    ci_low = ci_low,
    ci_high = ci_high,
    raw_auc = raw_auc,
    direction = direction,
    higher_is_pos = higher_is_pos,
    p_value = mw_p,
    best_cutoff = pts$Threshold[best_idx],
    best_sensitivity = pts$TPR[best_idx],
    best_specificity = 1 - pts$FPR[best_idx],
    youden_j = pts$TPR[best_idx] - pts$FPR[best_idx],
    ppv = pts$PPV[best_idx],
    npv = pts$NPV[best_idx],
    points = pts
  )
}

# Stratified Cross-Validated multivariate biomarker panel (eliminates data leakage!)
.run_cv_panel_roc <- function(sub_mat, y, positive_label, negative_label, panel_features = NULL, top_k = 5L, seed = 42L) {
  set.seed(seed)
  n <- nrow(sub_mat)
  n_pos <- sum(y)
  n_neg <- sum(!y)
  k_folds <- if (min(n_pos, n_neg) < 5L) n else 5L

  fold_id <- integer(n)
  if (k_folds == n) {
    fold_id <- seq_len(n)
  } else {
    pos_idx <- sample(which(y))
    neg_idx <- sample(which(!y))
    fold_id[pos_idx] <- rep(seq_len(k_folds), length.out = length(pos_idx))
    fold_id[neg_idx] <- rep(seq_len(k_folds), length.out = length(neg_idx))
  }

  fit_linear_panel <- function(X_tr, y_tr, X_te, fixed_feats, k_top) {
    feats <- fixed_feats
    if (is.null(feats) || !length(feats)) {
      # Select top-K biomarkers INSIDE training fold only!
      aucs <- vapply(seq_len(ncol(X_tr)), function(j) {
        vals <- X_tr[, j]
        r <- rank(vals, ties.method = "average")
        np <- sum(y_tr); nn <- sum(!y_tr)
        a <- (sum(r[y_tr]) - np * (np + 1) / 2) / (np * nn)
        max(a, 1 - a)
      }, numeric(1))
      feats <- colnames(X_tr)[head(order(aucs, decreasing = TRUE), min(as.integer(k_top), ncol(X_tr)))]
    }
    Xtr_s <- X_tr[, feats, drop = FALSE]
    Xte_s <- X_te[, feats, drop = FALSE]
    mu <- colMeans(Xtr_s, na.rm = TRUE)
    sdv <- apply(Xtr_s, 2, stats::sd, na.rm = TRUE)
    sdv[!is.finite(sdv) | sdv == 0] <- 1

    Z_tr <- sweep(sweep(Xtr_s, 2, mu, "-"), 2, sdv, "/")
    Z_te <- sweep(sweep(Xte_s, 2, mu, "-"), 2, sdv, "/")

    # Weight each feature by its standardized mean difference inside the training fold (shrinkage linear discriminant)
    w <- colMeans(Z_tr[y_tr, , drop = FALSE]) - colMeans(Z_tr[!y_tr, , drop = FALSE])
    w[!is.finite(w)] <- 0
    if (sum(abs(w)) == 0) w <- rep(1, length(w))
    w <- w / sum(abs(w))

    list(score = as.vector(Z_te %*% w), features = feats)
  }

  cv_scores <- numeric(n)
  selected_counts <- integer(ncol(sub_mat))
  names(selected_counts) <- colnames(sub_mat)

  for (f in seq_len(k_folds)) {
    te <- which(fold_id == f)
    tr <- which(fold_id != f)
    res_f <- fit_linear_panel(sub_mat[tr, , drop = FALSE], y[tr], sub_mat[te, , drop = FALSE], panel_features, top_k)
    cv_scores[te] <- res_f$score
    selected_counts[res_f$features] <- selected_counts[res_f$features] + 1L
  }

  # Apparent (in-sample) score for transparent pedagogical comparison
  app_res <- fit_linear_panel(sub_mat, y, sub_mat, panel_features, top_k)

  cv_roc <- .roc_single(cv_scores, y, positive_label, negative_label, seed = seed)
  app_roc <- .roc_single(app_res$score, y, positive_label, negative_label, seed = seed)

  list(
    cv_roc = cv_roc,
    apparent_roc = app_roc,
    cv_scores = cv_scores,
    apparent_scores = app_res$score,
    folds = k_folds,
    panel_features = app_res$features,
    selection_stability = data.frame(
      Feature = names(selected_counts)[selected_counts > 0],
      SelectedFolds = as.integer(selected_counts[selected_counts > 0]),
      StabilityPct = round(100 * as.numeric(selected_counts[selected_counts > 0]) / k_folds, 1),
      check.names = FALSE
    )
  )
}

run_biomarker <- function(
  norm,
  class,
  positive_class = NULL,
  negative_class = NULL,
  selected_feature = NULL,
  top_n = 10L,
  panel_features = NULL,
  seed = 42L
) {
  lv <- levels(class)
  if (length(lv) < 2) stop("Biomarker Analysis requires at least two classes.")
  if (is.null(positive_class) || !positive_class %in% lv) positive_class <- lv[2]
  if (is.null(negative_class) || !negative_class %in% lv || negative_class == positive_class) {
    negative_class <- lv[lv != positive_class][1]
  }

  keep_samples <- class %in% c(positive_class, negative_class)
  sub_class <- droplevels(class[keep_samples])
  sub_mat <- norm[keep_samples, , drop = FALSE]
  sub_mat <- sub_mat[, colSums(is.na(sub_mat)) == 0, drop = FALSE]
  if (ncol(sub_mat) < 1) stop("No complete numeric features are available for biomarker analysis.")

  y <- sub_class == positive_class
  if (sum(y) < 2 || sum(!y) < 2) {
    stop(sprintf("Biomarker ROC requires >= 2 samples in '%s' and '%s'.", positive_class, negative_class))
  }

  roc_list <- lapply(seq_len(ncol(sub_mat)), function(j) {
    .roc_single(sub_mat[, j], y, positive_class, negative_class, seed = seed + j)
  })
  names(roc_list) <- colnames(sub_mat)

  auc_table <- data.frame(
    Feature = colnames(sub_mat),
    AUC = round(vapply(roc_list, `[[`, numeric(1), "auc"), 4),
    CI95_Low = round(vapply(roc_list, `[[`, numeric(1), "ci_low"), 4),
    CI95_High = round(vapply(roc_list, `[[`, numeric(1), "ci_high"), 4),
    Sensitivity = round(vapply(roc_list, `[[`, numeric(1), "best_sensitivity"), 3),
    Specificity = round(vapply(roc_list, `[[`, numeric(1), "best_specificity"), 3),
    BestCutoff = round(vapply(roc_list, `[[`, numeric(1), "best_cutoff"), 4),
    Direction = vapply(roc_list, `[[`, character(1), "direction"),
    MW_p = signif(vapply(roc_list, `[[`, numeric(1), "p_value"), 4),
    check.names = FALSE
  )
  auc_table <- auc_table[order(auc_table$AUC, -auc_table$MW_p, decreasing = TRUE), , drop = FALSE]

  if (is.null(selected_feature) || !selected_feature %in% colnames(sub_mat)) {
    selected_feature <- auc_table$Feature[1]
  }
  sel <- roc_list[[selected_feature]]
  sel_pts <- sel$points
  sel_pts$Feature <- selected_feature

  # Univariate ROC plot with Youden optimal operating point highlighted
  opt_pt <- data.frame(FPR = 1 - sel$best_specificity, TPR = sel$best_sensitivity)
  roc_plot <- ggplot2::ggplot(sel_pts, ggplot2::aes(x = FPR, y = TPR)) +
    ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "#94A3B8") +
    ggplot2::geom_step(color = "#0072B2", linewidth = 1.15) +
    ggplot2::geom_point(data = opt_pt, ggplot2::aes(x = FPR, y = TPR), color = "#D55E00", size = 3.8) +
    ggplot2::annotate(
      "text",
      x = min(0.95, opt_pt$FPR + 0.06),
      y = max(0.08, opt_pt$TPR - 0.07),
      label = sprintf("Youden Cutoff = %.3g\nSens %.0f%% | Spec %.0f%%",
                      sel$best_cutoff, sel$best_sensitivity * 100, sel$best_specificity * 100),
      hjust = 0,
      size = 3.2,
      color = "#D55E00",
      fontface = "bold"
    ) +
    ggplot2::coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
    ggplot2::labs(
      title = sprintf("ROC Curve: %s (%s vs %s)", selected_feature, positive_class, negative_class),
      subtitle = sprintf("AUROC = %.3f (95%% CI: %.3f–%.3f) | %s",
                         sel$auc, sel$ci_low, sel$ci_high, sel$direction),
      x = "1 - Specificity (False Positive Rate)",
      y = "Sensitivity (True Positive Rate)"
    ) +
    theme_omics()

  # Original-scale boxplot (NO confusing negative sign inversion!)
  pal <- get_class_palette(sub_class)
  box_table <- data.frame(
    Sample = rownames(sub_mat),
    Class = sub_class,
    Value = as.numeric(sub_mat[, selected_feature]),
    BestCutoff = sel$best_cutoff,
    check.names = FALSE
  )
  box_plot <- ggplot2::ggplot(box_table, ggplot2::aes(x = Class, y = Value, fill = Class, color = Class)) +
    ggplot2::geom_boxplot(width = 0.48, outlier.shape = NA, alpha = 0.45, color = "#132A3E") +
    ggplot2::geom_jitter(width = 0.12, size = 2.4, alpha = 0.9) +
    ggplot2::geom_hline(yintercept = sel$best_cutoff, linetype = "dashed", color = "#D55E00", linewidth = 0.85) +
    ggplot2::scale_fill_manual(values = pal) +
    ggplot2::scale_color_manual(values = pal) +
    ggplot2::labs(
      title = sprintf("Optimal Cutoff: %s", selected_feature),
      subtitle = sprintf("Cutoff = %.4g (%s) | Sens %.1f%% | Spec %.1f%%",
                         sel$best_cutoff, sel$direction, sel$best_sensitivity * 100, sel$best_specificity * 100),
      x = NULL,
      y = sprintf("%s (normalized scale)", selected_feature)
    ) +
    theme_omics() +
    ggplot2::theme(legend.position = "none")

  # AUC Ranking plot with 95% CI error bars
  top_auc <- head(auc_table, max(3L, as.integer(top_n)))
  auc_plot <- ggplot2::ggplot(top_auc, ggplot2::aes(x = stats::reorder(Feature, AUC), y = AUC)) +
    ggplot2::geom_hline(yintercept = c(0.5, 0.7, 0.8, 0.9), linetype = "dotted", color = "#CBD5E1") +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = CI95_Low, ymax = CI95_High), width = 0.25, color = "#486581", linewidth = 0.6) +
    ggplot2::geom_point(ggplot2::aes(color = AUC), size = 3.6) +
    ggplot2::coord_flip(ylim = c(0.45, 1.02)) +
    ggplot2::scale_color_gradient(low = "#64748B", high = "#D55E00", limits = c(0.5, 1.0)) +
    ggplot2::labs(
      title = sprintf("Top %d Biomarkers by AUROC (with 95%% CI)", nrow(top_auc)),
      subtitle = sprintf("Contrast: %s (positive) vs %s (negative)", positive_class, negative_class),
      x = NULL,
      y = "AUROC (95% CI)"
    ) +
    theme_omics() +
    ggplot2::theme(legend.position = "none")

  # Multivariate panel ROC with Stratified Cross-Validation (unbiased!) vs Apparent ROC
  valid_manual <- if (!is.null(panel_features)) intersect(panel_features, colnames(sub_mat)) else NULL
  cv_panel <- .run_cv_panel_roc(
    sub_mat, y, positive_class, negative_class,
    panel_features = if (length(valid_manual) >= 2L) valid_manual else NULL,
    top_k = max(2L, min(as.integer(top_n), ncol(sub_mat))),
    seed = seed
  )

  cv_pts <- cv_panel$cv_roc$points
  cv_pts$Curve <- sprintf("Cross-Validated (%d-fold) AUC = %.3f (95%% CI %.3f–%.3f)",
                          cv_panel$folds, cv_panel$cv_roc$auc, cv_panel$cv_roc$ci_low, cv_panel$cv_roc$ci_high)
  app_pts <- cv_panel$apparent_roc$points
  app_pts$Curve <- sprintf("Apparent (training) AUC = %.3f (optimistic)", cv_panel$apparent_roc$auc)
  comb_pts <- rbind(cv_pts[, c("FPR", "TPR", "Curve")], app_pts[, c("FPR", "TPR", "Curve")])

  curve_levels <- c(cv_pts$Curve[1], app_pts$Curve[1])
  comb_pts$Curve <- factor(comb_pts$Curve, levels = curve_levels)

  combined_plot <- ggplot2::ggplot(comb_pts, ggplot2::aes(x = FPR, y = TPR, color = Curve, linetype = Curve)) +
    ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dotted", color = "#94A3B8") +
    ggplot2::geom_step(linewidth = 1.15) +
    ggplot2::scale_color_manual(values = stats::setNames(c("#009E73", "#64748B"), curve_levels)) +
    ggplot2::scale_linetype_manual(values = stats::setNames(c("solid", "dashed"), curve_levels)) +
    ggplot2::coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
    ggplot2::labs(
      title = sprintf("Multivariate Biomarker Panel ROC (%d features)", length(cv_panel$panel_features)),
      subtitle = "Feature selection and weights are refitted inside each CV fold to prevent overfitting/leakage",
      x = "1 - Specificity (False Positive Rate)",
      y = "Sensitivity (True Positive Rate)",
      color = NULL,
      linetype = NULL
    ) +
    theme_omics() +
    ggplot2::theme(legend.position = "bottom", legend.direction = "vertical")

  combined_table <- data.frame(
    Sample = rownames(sub_mat),
    Class = as.character(sub_class),
    PositiveClass = positive_class,
    CV_PanelScore = round(cv_panel$cv_scores, 4),
    Apparent_PanelScore = round(cv_panel$apparent_scores, 4),
    check.names = FALSE
  )

  list(
    positive_class = positive_class,
    negative_class = negative_class,
    auc_table = auc_table,
    selected_feature = selected_feature,
    roc_table = sel_pts,
    box_table = box_table,
    combined_table = combined_table,
    panel_stability = cv_panel$selection_stability,
    cv_auc = cv_panel$cv_roc$auc,
    apparent_auc = cv_panel$apparent_roc$auc,
    roc_plot = roc_plot,
    box_plot = box_plot,
    auc_plot = auc_plot,
    combined_plot = combined_plot
  )
}

# ---------------------------------------------------------------------------
# Multivariate ROC Explorer (MetaboAnalyst style): compare CV ROC curves across
# panel sizes K = 2, 3, 5, 10, 15, 20 with classifier choice (Linear / PLS-DA / RF)
# and optional label-permutation p-value for the best panel AUROC.
# ---------------------------------------------------------------------------
run_roc_explorer <- function(
  norm,
  class,
  positive_class = NULL,
  negative_class = NULL,
  classifier = c("linear", "plsda", "rf"),
  panel_sizes = c(2L, 3L, 5L, 10L, 15L, 20L),
  n_perm = 25L,
  seed = 42L
) {
  classifier <- match.arg(classifier)
  lv <- levels(class)
  if (length(lv) < 2) stop("ROC Explorer requires at least 2 classes.")
  if (is.null(positive_class) || !positive_class %in% lv) positive_class <- lv[2]
  if (is.null(negative_class) || !negative_class %in% lv || negative_class == positive_class) {
    negative_class <- lv[lv != positive_class][1]
  }

  keep_samples <- class %in% c(positive_class, negative_class)
  sub_class <- droplevels(class[keep_samples])
  sub_mat <- norm[keep_samples, , drop = FALSE]
  sub_mat <- sub_mat[, colSums(is.na(sub_mat)) == 0, drop = FALSE]
  y <- sub_class == positive_class
  if (sum(y) < 3 || sum(!y) < 3 || ncol(sub_mat) < 2) {
    stop("ROC Explorer requires >= 3 samples per class and >= 2 complete features.")
  }

  p_avail <- ncol(sub_mat)
  ks <- sort(unique(pmin(as.integer(panel_sizes), p_avail)))
  ks <- ks[ks >= 2L]
  if (!length(ks)) ks <- p_avail

  use_rf <- (classifier == "rf") && requireNamespace("randomForest", quietly = TRUE)

  eval_k_cv <- function(X, y_vec, k_top, s_seed) {
    set.seed(s_seed)
    n <- nrow(X)
    k_folds <- if (min(sum(y_vec), sum(!y_vec)) < 5L) n else 5L
    fold_id <- integer(n)
    if (k_folds == n) {
      fold_id <- seq_len(n)
    } else {
      fold_id[sample(which(y_vec))] <- rep(seq_len(k_folds), length.out = sum(y_vec))
      fold_id[sample(which(!y_vec))] <- rep(seq_len(k_folds), length.out = sum(!y_vec))
    }

    scores <- numeric(n)
    for (f in seq_len(k_folds)) {
      te <- which(fold_id == f)
      tr <- which(fold_id != f)
      X_tr <- X[tr, , drop = FALSE]
      y_tr <- y_vec[tr]
      X_te <- X[te, , drop = FALSE]

      # Strict inside-fold feature selection by univariate AUC
      np <- sum(y_tr); nn <- sum(!y_tr)
      aucs <- vapply(seq_len(ncol(X_tr)), function(j) {
        r <- rank(X_tr[, j], ties.method = "average")
        a <- (sum(r[y_tr]) - np * (np + 1) / 2) / (np * nn)
        max(a, 1 - a)
      }, numeric(1))
      feats <- colnames(X_tr)[head(order(aucs, decreasing = TRUE), k_top)]

      Xtr_s <- X_tr[, feats, drop = FALSE]
      Xte_s <- X_te[, feats, drop = FALSE]

      if (use_rf) {
        rf_f <- randomForest::randomForest(
          x = Xtr_s,
          y = factor(ifelse(y_tr, "Pos", "Neg"), levels = c("Neg", "Pos")),
          ntree = 150L
        )
        scores[te] <- stats::predict(rf_f, Xte_s, type = "prob")[, "Pos"]
      } else if (classifier == "plsda") {
        Y_tr <- matrix(as.numeric(y_tr), ncol = 1L)
        fit <- .fit_nipals_pls(Xtr_s, Y_tr, ncomp = min(2L, k_top, nrow(Xtr_s) - 2L))
        scores[te] <- as.vector(.predict_nipals_pls(fit, Xte_s))
      } else {
        mu <- colMeans(Xtr_s)
        sdv <- apply(Xtr_s, 2, stats::sd)
        sdv[!is.finite(sdv) | sdv == 0] <- 1
        Z_tr <- sweep(sweep(Xtr_s, 2, mu, "-"), 2, sdv, "/")
        Z_te <- sweep(sweep(Xte_s, 2, mu, "-"), 2, sdv, "/")
        w <- colMeans(Z_tr[y_tr, , drop = FALSE]) - colMeans(Z_tr[!y_tr, , drop = FALSE])
        w[!is.finite(w)] <- 0
        if (sum(abs(w)) == 0) w <- rep(1, length(w))
        scores[te] <- as.vector(Z_te %*% (w / sum(abs(w))))
      }
    }
    roc_r <- .roc_single(scores, y_vec, positive_class, negative_class, n_boot = 200L, seed = s_seed)
    acc <- mean((scores >= stats::median(scores)) == y_vec)
    list(roc = roc_r, acc = acc, folds = k_folds)
  }

  all_pts <- list()
  summary_rows <- list()
  for (k in ks) {
    r <- eval_k_cv(sub_mat, y, k, seed + k)
    lbl <- sprintf("K = %d features (CV AUC = %.3f, 95%% CI %.3f–%.3f)",
                   k, r$roc$auc, r$roc$ci_low, r$roc$ci_high)
    pts <- r$roc$points[, c("FPR", "TPR")]
    pts$Model <- lbl
    pts$K <- k
    all_pts[[length(all_pts) + 1L]] <- pts
    summary_rows[[length(summary_rows) + 1L]] <- data.frame(
      PanelSize = k,
      Classifier = if (use_rf) "Random Forest" else if (classifier == "plsda") "PLS-DA" else "Linear Shrinkage",
      CV_AUROC = round(r$roc$auc, 4),
      CI95_Low = round(r$roc$ci_low, 4),
      CI95_High = round(r$roc$ci_high, 4),
      Sensitivity = round(r$roc$best_sensitivity, 3),
      Specificity = round(r$roc$best_specificity, 3),
      CV_Folds = r$folds,
      check.names = FALSE
    )
  }

  summary_tbl <- do.call(rbind, summary_rows)
  pts_df <- do.call(rbind, all_pts)
  pts_df$Model <- factor(pts_df$Model, levels = unique(pts_df$Model))

  best_idx <- which.max(summary_tbl$CV_AUROC)
  best_k <- summary_tbl$PanelSize[best_idx]
  best_auc <- summary_tbl$CV_AUROC[best_idx]

  # Optional permutation p-value for the best panel size
  perm_p <- NA_real_
  n_perm_eff <- max(0L, min(as.integer(n_perm), 100L))
  if (n_perm_eff > 0L) {
    set.seed(seed)
    perm_aucs <- vapply(seq_len(n_perm_eff), function(b) {
      y_perm <- sample(y)
      eval_k_cv(sub_mat, y_perm, best_k, seed + 1000L + b)$roc$auc
    }, numeric(1))
    perm_p <- (sum(perm_aucs >= best_auc, na.rm = TRUE) + 1) / (n_perm_eff + 1)
  }

  pal_k <- get_class_palette(levels(pts_df$Model))
  roc_multi_plot <- ggplot2::ggplot(pts_df, ggplot2::aes(x = FPR, y = TPR, color = Model)) +
    ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dotted", color = "#94A3B8") +
    ggplot2::geom_step(linewidth = 1.05, alpha = 0.9) +
    ggplot2::scale_color_manual(values = pal_k) +
    ggplot2::coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
    ggplot2::labs(
      title = sprintf("Multivariate ROC Explorer (%s, %s vs %s)",
                      summary_tbl$Classifier[1], positive_class, negative_class),
      subtitle = if (is.finite(perm_p)) {
        sprintf("Best panel: K = %d (CV AUROC = %.3f | permutation p = %.3f, B = %d)", best_k, best_auc, perm_p, n_perm_eff)
      } else {
        sprintf("Best panel: K = %d (CV AUROC = %.3f)", best_k, best_auc)
      },
      x = "1 - Specificity (FPR)",
      y = "Sensitivity (TPR)",
      color = NULL
    ) +
    theme_omics() +
    ggplot2::theme(legend.position = "bottom", legend.direction = "vertical")

  acc_plot <- ggplot2::ggplot(summary_tbl, ggplot2::aes(x = factor(PanelSize), y = CV_AUROC)) +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = CI95_Low, ymax = CI95_High), width = 0.2, color = "#486581") +
    ggplot2::geom_point(color = "#0072B2", size = 3.8) +
    ggplot2::geom_line(ggplot2::aes(group = 1), color = "#0072B2", linewidth = 0.85) +
    ggplot2::ylim(0.45, 1.02) +
    ggplot2::labs(
      title = "Cross-Validated AUROC vs Number of Biomarkers",
      subtitle = "Helps students identify the parsimonious panel size before overfitting",
      x = "Number of features in panel (K)",
      y = "CV AUROC (95% CI)"
    ) +
    theme_omics()

  list(
    summary_table = summary_tbl,
    best_k = best_k,
    best_auc = best_auc,
    perm_p = perm_p,
    roc_multi_plot = roc_multi_plot,
    accuracy_plot = acc_plot
  )
}
