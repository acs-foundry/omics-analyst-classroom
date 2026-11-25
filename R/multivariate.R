# Multivariate omics engine:
# - PCA (always centered, selectable PC axes, cumulative Scree, signed Loadings, ggrepel Biplot)
# - PLS-DA (2 or >= 3 classes; uses Bioconductor ropls OR exact pure-R NIPALS PLS-DA with VIP, CV Q2 & permutations)
# - OPLS-DA (2 classes; ropls Score Plot, ggrepel S-Plot, VIP >= 1 line, ggplot2 Permutation & Overview)
# - Heatmap (pheatmap + pure ggplot2 clustered fallback, synchronized class colors, safe correlation distances)

.safe_add_ellipses <- function(p, df, class_col = "Class") {
  counts <- table(df[[class_col]])
  if (any(counts >= 4)) {
    ell_df <- df[df[[class_col]] %in% names(counts)[counts >= 4], , drop = FALSE]
    p <- p + ggplot2::stat_ellipse(
      data = ell_df,
      geom = "polygon",
      type = "norm",
      level = 0.95,
      alpha = 0.14,
      linewidth = 0.7,
      show.legend = FALSE
    )
  }
  p
}

run_pca <- function(norm, class, top_loadings = 12L, pc_x = 1L, pc_y = 2L, show_ellipses = TRUE, show_labels = FALSE) {
  mat <- norm[, colSums(is.na(norm)) == 0, drop = FALSE]
  mat <- mat[, apply(mat, 2, stats::sd, na.rm = TRUE) > 0, drop = FALSE]
  if (nrow(mat) < 3 || ncol(mat) < 2) {
    stop("PCA requires at least 3 samples and 2 non-constant complete features after normalization.")
  }

  # Always center in PCA so PC1 captures biological variance even when user leaves Scaling = None
  pca <- stats::prcomp(mat, center = TRUE, scale. = FALSE)
  variance <- (pca$sdev^2) / sum(pca$sdev^2)
  n_pcs <- ncol(pca$x)
  pc_x <- max(1L, min(as.integer(pc_x), n_pcs))
  pc_y <- max(1L, min(as.integer(pc_y), n_pcs))
  if (pc_x == pc_y && n_pcs >= 2L) pc_y <- if (pc_x == 1L) 2L else 1L

  scores <- as.data.frame(pca$x)
  if (!"PC2" %in% colnames(scores)) {
    scores$PC2 <- 0
    pca$rotation <- cbind(pca$rotation, PC2 = 0)
    variance <- c(variance, 0)
  }
  scores$Sample <- rownames(mat)
  scores$Class <- class
  loadings <- as.data.frame(pca$rotation)
  if (!"PC2" %in% colnames(loadings)) loadings$PC2 <- 0
  loadings$Feature <- rownames(loadings)

  col_x <- paste0("PC", pc_x)
  col_y <- paste0("PC", pc_y)
  pal <- get_class_palette(class)

  score_plot <- ggplot2::ggplot(scores, ggplot2::aes(x = .data[[col_x]], y = .data[[col_y]], color = Class, fill = Class))
  if (isTRUE(show_ellipses)) score_plot <- .safe_add_ellipses(score_plot, scores)
  score_plot <- score_plot +
    ggplot2::geom_hline(yintercept = 0, linetype = "dotted", color = "#CBD5E1") +
    ggplot2::geom_vline(xintercept = 0, linetype = "dotted", color = "#CBD5E1") +
    ggplot2::geom_point(size = 3.2, alpha = 0.9) +
    ggplot2::scale_color_manual(values = pal) +
    ggplot2::scale_fill_manual(values = pal) +
    ggplot2::labs(
      title = sprintf("PCA Score Plot (%s vs %s)", col_x, col_y),
      subtitle = sprintf("Total explained variance (%s + %s): %.1f%% | n = %d samples, p = %d features",
                         col_x, col_y, (variance[pc_x] + variance[pc_y]) * 100, nrow(mat), ncol(mat)),
      x = sprintf("%s (%.1f%%)", col_x, variance[pc_x] * 100),
      y = sprintf("%s (%.1f%%)", col_y, variance[pc_y] * 100)
    ) +
    theme_omics()

  if (isTRUE(show_labels) && requireNamespace("ggrepel", quietly = TRUE)) {
    score_plot <- score_plot + ggrepel::geom_text_repel(
      ggplot2::aes(label = Sample),
      size = 2.8,
      max.overlaps = 30,
      show.legend = FALSE
    )
  }

  scree <- data.frame(
    Component = paste0("PC", seq_along(variance)),
    Variance = variance,
    CumulativeVariance = cumsum(variance),
    ComponentIndex = seq_along(variance),
    check.names = FALSE
  )
  scree_top <- head(scree, 10)
  scree_plot <- ggplot2::ggplot(scree_top, ggplot2::aes(x = ComponentIndex)) +
    ggplot2::geom_col(ggplot2::aes(y = Variance * 100), fill = "#0072B2", alpha = 0.85, width = 0.65) +
    ggplot2::geom_line(ggplot2::aes(y = CumulativeVariance * 100), color = "#D55E00", linewidth = 0.9) +
    ggplot2::geom_point(ggplot2::aes(y = CumulativeVariance * 100), color = "#D55E00", size = 2.4) +
    ggplot2::geom_text(ggplot2::aes(y = Variance * 100, label = sprintf("%.1f%%", Variance * 100)),
                       vjust = -0.5, size = 2.9, color = "#132A3E") +
    ggplot2::scale_x_continuous(breaks = scree_top$ComponentIndex, labels = scree_top$Component) +
    ggplot2::scale_y_continuous(limits = c(0, 108)) +
    ggplot2::labs(
      title = "PCA Scree Plot (Individual & Cumulative Variance)",
      x = NULL,
      y = "Explained variance (%)"
    ) +
    theme_omics()

  loading_df <- loadings[order(abs(loadings[[col_x]]), decreasing = TRUE), , drop = FALSE]
  loading_top <- head(loading_df, max(3L, as.integer(top_loadings)))
  loading_top$Sign <- ifelse(loading_top[[col_x]] >= 0, "Positive", "Negative")
  loading_plot <- ggplot2::ggplot(
    loading_top,
    ggplot2::aes(x = stats::reorder(Feature, .data[[col_x]]), y = .data[[col_x]], fill = Sign)
  ) +
    ggplot2::geom_col(width = 0.72) +
    ggplot2::coord_flip() +
    ggplot2::scale_fill_manual(values = c("Positive" = "#D55E00", "Negative" = "#0072B2")) +
    ggplot2::labs(title = sprintf("Top %s Loadings", col_x), x = NULL, y = sprintf("%s loading", col_x), fill = NULL) +
    theme_omics()

  # Biplot (normalized score & loading coordinates)
  max_x <- max(abs(scores[[col_x]]), na.rm = TRUE)
  max_y <- max(abs(scores[[col_y]]), na.rm = TRUE)
  if (!is.finite(max_x) || max_x == 0) max_x <- 1
  if (!is.finite(max_y) || max_y == 0) max_y <- 1
  biplot_scores <- data.frame(
    Sample = scores$Sample,
    Class = scores$Class,
    X = scores[[col_x]] / max_x,
    Y = scores[[col_y]] / max_y,
    check.names = FALSE
  )
  arrows <- data.frame(
    Feature = loadings$Feature,
    X = loadings[[col_x]],
    Y = loadings[[col_y]],
    Contribution = loadings[[col_x]]^2 + loadings[[col_y]]^2,
    check.names = FALSE
  )
  arrows <- head(arrows[order(arrows$Contribution, decreasing = TRUE), , drop = FALSE], max(3L, as.integer(top_loadings)))
  arrow_norm <- max(sqrt(arrows$X^2 + arrows$Y^2), na.rm = TRUE)
  if (!is.finite(arrow_norm) || arrow_norm == 0) arrow_norm <- 1
  arrows$Xs <- arrows$X / arrow_norm * 0.76
  arrows$Ys <- arrows$Y / arrow_norm * 0.76

  biplot <- ggplot2::ggplot(biplot_scores, ggplot2::aes(x = X, y = Y, color = Class, fill = Class))
  if (isTRUE(show_ellipses)) biplot <- .safe_add_ellipses(biplot, biplot_scores)
  biplot <- biplot +
    ggplot2::geom_hline(yintercept = 0, linetype = "dotted", color = "#CBD5E1") +
    ggplot2::geom_vline(xintercept = 0, linetype = "dotted", color = "#CBD5E1") +
    ggplot2::geom_point(size = 3.0, alpha = 0.85) +
    ggplot2::scale_color_manual(values = pal) +
    ggplot2::scale_fill_manual(values = pal) +
    ggplot2::geom_segment(
      data = arrows,
      ggplot2::aes(x = 0, y = 0, xend = Xs, yend = Ys),
      inherit.aes = FALSE,
      arrow = ggplot2::arrow(length = grid::unit(0.16, "cm")),
      color = "#1E293B",
      linewidth = 0.55
    )
  if (requireNamespace("ggrepel", quietly = TRUE)) {
    biplot <- biplot + ggrepel::geom_text_repel(
      data = arrows,
      ggplot2::aes(x = Xs, y = Ys, label = Feature),
      inherit.aes = FALSE,
      color = "#132A3E",
      size = 3.1,
      max.overlaps = 25
    )
  } else {
    biplot <- biplot + ggplot2::geom_text(
      data = arrows,
      ggplot2::aes(x = Xs, y = Ys, label = Feature),
      inherit.aes = FALSE,
      color = "#132A3E",
      size = 3.1,
      vjust = -0.35
    )
  }
  biplot <- biplot +
    ggplot2::coord_equal(xlim = c(-1.12, 1.12), ylim = c(-1.12, 1.12)) +
    ggplot2::labs(
      title = sprintf("PCA Biplot (%s vs %s)", col_x, col_y),
      x = sprintf("%s (%.1f%%)", col_x, variance[pc_x] * 100),
      y = sprintf("%s (%.1f%%)", col_y, variance[pc_y] * 100)
    ) +
    theme_omics()

  list(
    model = pca,
    n_pcs = n_pcs,
    scores = scores,
    loadings = loadings,
    variance = scree,
    score_plot = score_plot,
    scree_plot = scree_plot,
    loading_plot = loading_plot,
    biplot = biplot
  )
}

# ---------------------------------------------------------------------------
# Pure-R NIPALS PLS-DA (multi-class, exact Chong & Jun 2005 VIP, K-fold Q2 & Permutations)
# Works identically with 2 or >= 3 classes, with or without Bioconductor ropls!
# ---------------------------------------------------------------------------

.make_dummy_Y <- function(class) {
  lv <- levels(class)
  if (length(lv) == 2L) {
    Y <- matrix(as.numeric(class == lv[2]), ncol = 1L)
    colnames(Y) <- lv[2]
  } else {
    Y <- stats::model.matrix(~ class - 1)
    colnames(Y) <- lv
  }
  Y
}

.fit_nipals_pls <- function(X, Y, ncomp = 2L) {
  n <- nrow(X)
  p <- ncol(X)
  q <- ncol(Y)
  ncomp <- max(1L, min(as.integer(ncomp), n - 1L, p))

  x_mean <- colMeans(X)
  y_mean <- colMeans(Y)
  E <- sweep(X, 2, x_mean, "-")
  F_mat <- sweep(Y, 2, y_mean, "-")

  ss_x_tot <- sum(E^2)
  ss_y_tot <- sum(F_mat^2)

  T_mat <- matrix(0, n, ncomp)
  P_mat <- matrix(0, p, ncomp)
  W_mat <- matrix(0, p, ncomp)
  Q_mat <- matrix(0, q, ncomp)
  r2x_comp <- numeric(ncomp)
  r2y_comp <- numeric(ncomp)

  for (a in seq_len(ncomp)) {
    u <- F_mat[, which.max(colSums(F_mat^2)), drop = FALSE]
    if (sum(u^2) < 1e-12) break
    for (iter in seq_len(80L)) {
      w <- crossprod(E, u)
      wn <- sqrt(sum(w^2))
      if (!is.finite(wn) || wn < 1e-12) break
      w <- w / wn
      t_vec <- E %*% w
      tn <- sum(t_vec^2)
      if (!is.finite(tn) || tn < 1e-12) break
      q_vec <- crossprod(F_mat, t_vec) / tn
      u_new <- F_mat %*% q_vec
      un <- sum(q_vec^2)
      if (is.finite(un) && un > 1e-12) u_new <- u_new / un
      if (sqrt(sum((u_new - u)^2)) < 1e-8) {
        u <- u_new
        break
      }
      u <- u_new
    }
    tn <- sum(t_vec^2)
    if (!is.finite(tn) || tn < 1e-12) break
    p_vec <- crossprod(E, t_vec) / tn
    q_vec <- crossprod(F_mat, t_vec) / tn

    T_mat[, a] <- t_vec
    P_mat[, a] <- p_vec
    W_mat[, a] <- w
    Q_mat[, a] <- q_vec

    E <- E - tcrossprod(t_vec, p_vec)
    F_mat <- F_mat - tcrossprod(t_vec, q_vec)

    r2x_comp[a] <- if (ss_x_tot > 0) sum(tcrossprod(t_vec, p_vec)^2) / ss_x_tot else 0
    r2y_comp[a] <- if (ss_y_tot > 0) sum(tcrossprod(t_vec, q_vec)^2) / ss_y_tot else 0
  }

  # Regression weights R = W (P' W)^-1 and coefficients B = R Q'
  pw <- crossprod(P_mat, W_mat)
  R_mat <- tryCatch(W_mat %*% solve(pw), error = function(e) W_mat %*% MASS::ginv(pw))
  B_mat <- R_mat %*% t(Q_mat)

  # Exact VIP (Chong & Jun, Chemom Intell Lab Syst 2005)
  ssy_total <- sum(r2y_comp)
  if (ssy_total > 1e-12) {
    w_norm_sq <- sweep(W_mat^2, 2, colSums(W_mat^2) + 1e-15, "/")
    vip <- sqrt(p * as.vector(w_norm_sq %*% r2y_comp) / ssy_total)
  } else {
    vip <- rep(0, p)
  }
  names(vip) <- colnames(X)

  list(
    T = T_mat,
    P = P_mat,
    W = W_mat,
    Q = Q_mat,
    B = B_mat,
    x_mean = x_mean,
    y_mean = y_mean,
    r2x_comp = r2x_comp,
    r2y_comp = r2y_comp,
    R2X = sum(r2x_comp),
    R2Y = sum(r2y_comp),
    vip = vip
  )
}

.predict_nipals_pls <- function(fit, X_new) {
  Xc <- sweep(X_new, 2, fit$x_mean, "-")
  sweep(Xc %*% fit$B, 2, fit$y_mean, "+")
}

.cv_q2_nipals <- function(X, class, ncomp = 2L, folds = 5L, seed = 42L) {
  set.seed(seed)
  Y <- .make_dummy_Y(class)
  n <- nrow(X)
  min_grp <- min(table(class))
  k_folds <- if (min_grp < 3L) n else min(as.integer(folds), as.integer(min_grp), n)

  fold_id <- integer(n)
  if (k_folds == n) {
    fold_id <- seq_len(n)
  } else {
    for (lv in levels(class)) {
      idx <- sample(which(class == lv))
      fold_id[idx] <- rep(seq_len(k_folds), length.out = length(idx))
    }
  }

  Y_hat <- matrix(NA_real_, nrow = n, ncol = ncol(Y))
  for (f in seq_len(k_folds)) {
    test_idx <- which(fold_id == f)
    train_idx <- which(fold_id != f)
    fit <- .fit_nipals_pls(X[train_idx, , drop = FALSE], Y[train_idx, , drop = FALSE], ncomp = ncomp)
    Y_hat[test_idx, ] <- .predict_nipals_pls(fit, X[test_idx, , drop = FALSE])
  }

  press <- sum((Y - Y_hat)^2)
  ssy <- sum(sweep(Y, 2, colMeans(Y), "-")^2)
  q2 <- if (ssy > 0) 1 - press / ssy else NA_real_

  # Classification accuracy
  lv <- levels(class)
  pred_class <- if (length(lv) == 2L) {
    factor(ifelse(Y_hat[, 1] >= 0.5, lv[2], lv[1]), levels = lv)
  } else {
    factor(lv[max.col(Y_hat, ties.method = "first")], levels = lv)
  }
  acc <- mean(pred_class == class)
  list(Q2 = q2, Accuracy = acc, folds = k_folds)
}

slot_or_null <- function(object, slot_name) {
  if (!methods::is(object, "opls") || !slot_name %in% methods::slotNames(object)) return(NULL)
  methods::slot(object, slot_name)
}

run_supervised_pls <- function(
  norm,
  class,
  model_type = c("plsda", "oplsda"),
  ncomp = 2L,
  permutations = 20L,
  show_ellipses = TRUE,
  seed = 42L
) {
  model_type <- match.arg(model_type)
  if (nlevels(class) < 2) stop("PLS-DA / OPLS-DA requires at least two classes.")

  mat <- norm[, colSums(is.na(norm)) == 0, drop = FALSE]
  mat <- mat[, apply(mat, 2, stats::sd, na.rm = TRUE) > 0, drop = FALSE]
  if (nrow(mat) < 6 || ncol(mat) < 2) {
    stop("PLS-DA / OPLS-DA requires at least 6 samples and 2 non-constant features.")
  }

  ncomp_eff <- max(2L, min(as.integer(ncomp), nrow(mat) - 2L, ncol(mat), 5L))
  perm_eff <- max(0L, min(as.integer(permutations), get_brand_config()$max_permutations))
  notes <- character()
  pal <- get_class_palette(class)

  # OPLS-DA is mathematically defined for 2 classes only
  if (model_type == "oplsda" && nlevels(class) > 2) {
    notes <- c(notes, sprintf("OPLS-DA requires exactly 2 classes (%d classes detected); automatically switched to multi-class PLS-DA.", nlevels(class)))
    model_type <- "plsda"
  }

  # 1. Try Bioconductor ropls first if available
  ropls_model <- NULL
  if (requireNamespace("ropls", quietly = TRUE)) {
    ropls_model <- tryCatch(
      if (model_type == "oplsda") {
        ropls::opls(
          x = mat, y = class, predI = 1, orthoI = NA,
          permI = if (nrow(mat) >= 8) perm_eff else 0,
          fig.pdfC = "none", info.txtC = "none"
        )
      } else {
        ropls::opls(
          x = mat, y = class, predI = ncomp_eff, orthoI = 0,
          permI = if (nrow(mat) >= 8) perm_eff else 0,
          fig.pdfC = "none", info.txtC = "none"
        )
      },
      error = function(e) e
    )
    if (inherits(ropls_model, "error")) {
      notes <- c(notes, paste("ropls note:", conditionMessage(ropls_model)))
      ropls_model <- NULL
    }
  } else {
    notes <- c(notes, "Bioconductor 'ropls' not installed in this local R session; using exact pure-R NIPALS PLS-DA engine (ropls is included in Docker).")
  }

  use_ropls <- !is.null(ropls_model) && !is.null(slot_or_null(ropls_model, "scoreMN")) &&
    ncol(as.matrix(slot_or_null(ropls_model, "scoreMN"))) >= 1

  if (use_ropls && model_type == "oplsda") {
    score <- slot_or_null(ropls_model, "scoreMN")
    ortho <- slot_or_null(ropls_model, "orthoScoreMN")
    vip <- slot_or_null(ropls_model, "vipVn")
    summary_df <- slot_or_null(ropls_model, "summaryDF")
    perm_mn <- slot_or_null(ropls_model, "suppLs")$permMN

    score_df <- data.frame(
      Sample = rownames(mat),
      Comp1 = score[, 1],
      Comp2 = if (!is.null(ortho) && ncol(ortho) > 0) ortho[, 1] else 0,
      Class = class,
      check.names = FALSE
    )
    x_lab <- "Predictive component (t1)"
    y_lab <- "Orthogonal component (to1)"
    title_prefix <- "OPLS-DA"
    vip_df <- data.frame(Feature = names(vip), VIP = as.numeric(vip), check.names = FALSE)
    vip_df <- vip_df[order(vip_df$VIP, decreasing = TRUE), , drop = FALSE]
    overview_df <- if (!is.null(summary_df) && nrow(summary_df) > 0) {
      od <- data.frame(Metric = colnames(summary_df), Value = as.numeric(summary_df[1, ]), check.names = FALSE)
      od[is.finite(od$Value), , drop = FALSE]
    } else {
      data.frame(Metric = character(), Value = numeric())
    }
    perm_df <- if (!is.null(perm_mn) && nrow(perm_mn) > 1) {
      as.data.frame(perm_mn)
    } else {
      NULL
    }
    engine_label <- "Bioconductor ropls (OPLS-DA)"
  } else if (use_ropls && model_type == "plsda" && ncol(as.matrix(slot_or_null(ropls_model, "scoreMN"))) >= 2) {
    score <- slot_or_null(ropls_model, "scoreMN")
    vip <- slot_or_null(ropls_model, "vipVn")
    summary_df <- slot_or_null(ropls_model, "summaryDF")
    perm_mn <- slot_or_null(ropls_model, "suppLs")$permMN

    score_df <- data.frame(
      Sample = rownames(mat),
      Comp1 = score[, 1],
      Comp2 = score[, 2],
      Class = class,
      check.names = FALSE
    )
    x_lab <- "Component 1 (t1)"
    y_lab <- "Component 2 (t2)"
    title_prefix <- "PLS-DA"
    vip_df <- data.frame(Feature = names(vip), VIP = as.numeric(vip), check.names = FALSE)
    vip_df <- vip_df[order(vip_df$VIP, decreasing = TRUE), , drop = FALSE]
    overview_df <- if (!is.null(summary_df) && nrow(summary_df) > 0) {
      od <- data.frame(Metric = colnames(summary_df), Value = as.numeric(summary_df[1, ]), check.names = FALSE)
      od[is.finite(od$Value), , drop = FALSE]
    } else {
      data.frame(Metric = character(), Value = numeric())
    }
    perm_df <- if (!is.null(perm_mn) && nrow(perm_mn) > 1) {
      as.data.frame(perm_mn)
    } else {
      NULL
    }
    engine_label <- "Bioconductor ropls (PLS-DA)"
  } else {
    # Exact pure-R NIPALS PLS-DA engine (multi-class + stratified CV Q2 + permutation test)
    if (model_type == "oplsda") {
      notes <- c(notes, "OPLS-DA orthogonal component unavailable; displaying exact NIPALS PLS-DA (2 components).")
    }
    Y <- .make_dummy_Y(class)
    fit <- .fit_nipals_pls(mat, Y, ncomp = ncomp_eff)
    cv <- .cv_q2_nipals(mat, class, ncomp = ncomp_eff, folds = 5L, seed = seed)

    score_df <- data.frame(
      Sample = rownames(mat),
      Comp1 = fit$T[, 1],
      Comp2 = if (ncol(fit$T) >= 2) fit$T[, 2] else 0,
      Class = class,
      check.names = FALSE
    )
    x_lab <- sprintf("Component 1 (R2X = %.1f%%)", fit$r2x_comp[1] * 100)
    y_lab <- if (length(fit$r2x_comp) >= 2) sprintf("Component 2 (R2X = %.1f%%)", fit$r2x_comp[2] * 100) else "Component 2"
    title_prefix <- "PLS-DA"

    vip_df <- data.frame(Feature = names(fit$vip), VIP = round(as.numeric(fit$vip), 4), check.names = FALSE)
    vip_df <- vip_df[order(vip_df$VIP, decreasing = TRUE), , drop = FALSE]

    perm_df <- NULL
    p_r2y <- NA_real_
    p_q2 <- NA_real_
    if (perm_eff > 0L) {
      set.seed(seed)
      r2_perm <- numeric(perm_eff)
      q2_perm <- numeric(perm_eff)
      sim_perm <- numeric(perm_eff)
      y_num <- as.numeric(class)
      for (b in seq_len(perm_eff)) {
        perm_cls <- factor(sample(as.character(class)), levels = levels(class))
        Yp <- .make_dummy_Y(perm_cls)
        fp <- .fit_nipals_pls(mat, Yp, ncomp = ncomp_eff)
        cvp <- .cv_q2_nipals(mat, perm_cls, ncomp = ncomp_eff, folds = 5L, seed = seed + b)
        r2_perm[b] <- fp$R2Y
        q2_perm[b] <- cvp$Q2
        sim_perm[b] <- abs(suppressWarnings(stats::cor(y_num, as.numeric(perm_cls))))
      }
      sim_perm[!is.finite(sim_perm)] <- 0
      p_r2y <- (sum(r2_perm >= fit$R2Y, na.rm = TRUE) + 1) / (perm_eff + 1)
      p_q2 <- (sum(q2_perm >= cv$Q2, na.rm = TRUE) + 1) / (perm_eff + 1)
      perm_df <- data.frame(
        sim = c(1.0, sim_perm),
        `R2Y(cum)` = c(fit$R2Y, r2_perm),
        `Q2(cum)` = c(cv$Q2, q2_perm),
        check.names = FALSE
      )
    }

    overview_df <- data.frame(
      Metric = c("R2X(cum)", "R2Y(cum)", "Q2(cum)", "CV_Accuracy", "pR2Y", "pQ2"),
      Value = round(c(fit$R2X, fit$R2Y, cv$Q2, cv$Accuracy, p_r2y, p_q2), 4),
      check.names = FALSE
    )
    overview_df <- overview_df[is.finite(overview_df$Value), , drop = FALSE]
    engine_label <- sprintf("NIPALS PLS-DA (%d components, %d-fold CV)", ncomp_eff, cv$folds)
  }

  # Score plot
  score_plot <- ggplot2::ggplot(score_df, ggplot2::aes(x = Comp1, y = Comp2, color = Class, fill = Class))
  if (isTRUE(show_ellipses)) score_plot <- .safe_add_ellipses(score_plot, score_df)
  score_plot <- score_plot +
    ggplot2::geom_hline(yintercept = 0, linetype = "dotted", color = "#CBD5E1") +
    ggplot2::geom_vline(xintercept = 0, linetype = "dotted", color = "#CBD5E1") +
    ggplot2::geom_point(size = 3.2, alpha = 0.9) +
    ggplot2::scale_color_manual(values = pal) +
    ggplot2::scale_fill_manual(values = pal) +
    ggplot2::labs(
      title = sprintf("%s Score Plot", title_prefix),
      subtitle = engine_label,
      x = x_lab,
      y = y_lab
    ) +
    theme_omics()

  # VIP plot with standard VIP = 1.0 significance threshold line
  vip_top <- head(vip_df, 20)
  vip_top$Important <- ifelse(vip_top$VIP >= 1.0, "VIP >= 1.0", "VIP < 1.0")
  vip_plot <- ggplot2::ggplot(vip_top, ggplot2::aes(x = stats::reorder(Feature, VIP), y = VIP, fill = Important)) +
    ggplot2::geom_col(width = 0.72) +
    ggplot2::geom_hline(yintercept = 1.0, linetype = "dashed", color = "#D55E00", linewidth = 0.65) +
    ggplot2::coord_flip() +
    ggplot2::scale_fill_manual(values = c("VIP >= 1.0" = "#009E73", "VIP < 1.0" = "#94A3B8")) +
    ggplot2::labs(
      title = sprintf("%s VIP Scores (Top %d)", title_prefix, nrow(vip_top)),
      subtitle = "Dashed line marks standard VIP = 1.0 selection threshold",
      x = NULL,
      y = "Variable Importance in Projection (VIP)",
      fill = NULL
    ) +
    theme_omics()

  # S-Plot (covariance vs correlation with predictive component Comp1)
  pred <- score_df$Comp1
  splot_df <- data.frame(
    Feature = colnames(mat),
    Covariance = apply(mat, 2, stats::cov, y = pred, use = "pairwise.complete.obs"),
    Correlation = apply(mat, 2, stats::cor, y = pred, use = "pairwise.complete.obs"),
    VIP = vip_df$VIP[match(colnames(mat), vip_df$Feature)],
    check.names = FALSE
  )
  splot <- ggplot2::ggplot(splot_df, ggplot2::aes(x = Covariance, y = Correlation, color = VIP)) +
    ggplot2::geom_hline(yintercept = 0, linetype = "dotted", color = "#CBD5E1") +
    ggplot2::geom_vline(xintercept = 0, linetype = "dotted", color = "#CBD5E1") +
    ggplot2::geom_point(size = 2.5, alpha = 0.9) +
    ggplot2::scale_color_gradient(low = "#94A3B8", high = "#D55E00", na.value = "#94A3B8") +
    ggplot2::labs(
      title = sprintf("%s S-Plot", title_prefix),
      subtitle = "Features in upper-right and lower-left corners combine high magnitude & reliability",
      x = "Covariance p[1]",
      y = "Correlation p(corr)[1]"
    ) +
    theme_omics()

  top_s <- head(splot_df[order(splot_df$VIP, decreasing = TRUE), , drop = FALSE], 10)
  if (nrow(top_s) > 0 && requireNamespace("ggrepel", quietly = TRUE)) {
    splot <- splot + ggrepel::geom_text_repel(
      data = top_s,
      ggplot2::aes(label = Feature),
      color = "#132A3E",
      size = 3.0,
      max.overlaps = 20
    )
  }

  # Clean ggplot2 Permutation Plot (works consistently in ropls AND pure-R engine!)
  if (!is.null(perm_df) && all(c("sim", "R2Y(cum)", "Q2(cum)") %in% colnames(perm_df))) {
    obs <- perm_df[1, , drop = FALSE]
    perms <- perm_df[-1, , drop = FALSE]
    long_p <- rbind(
      data.frame(Similarity = perms$sim, Value = perms[["R2Y(cum)"]], Metric = "R2Y (permuted)", Type = "Permuted"),
      data.frame(Similarity = perms$sim, Value = perms[["Q2(cum)"]], Metric = "Q2 (permuted)", Type = "Permuted"),
      data.frame(Similarity = obs$sim, Value = obs[["R2Y(cum)"]], Metric = "R2Y (observed)", Type = "Observed"),
      data.frame(Similarity = obs$sim, Value = obs[["Q2(cum)"]], Metric = "Q2 (observed)", Type = "Observed")
    )
    p_r2_val <- (sum(perms[["R2Y(cum)"]] >= obs[["R2Y(cum)"]], na.rm = TRUE) + 1) / (nrow(perms) + 1)
    p_q2_val <- (sum(perms[["Q2(cum)"]] >= obs[["Q2(cum)"]], na.rm = TRUE) + 1) / (nrow(perms) + 1)
    perm_plot <- ggplot2::ggplot(long_p, ggplot2::aes(x = Similarity, y = Value, color = Metric, shape = Type)) +
      ggplot2::geom_hline(yintercept = 0, linetype = "dotted", color = "#94A3B8") +
      ggplot2::geom_point(size = 3.0, alpha = 0.88) +
      ggplot2::scale_color_manual(values = c(
        "R2Y (permuted)" = "#93C5FD",
        "Q2 (permuted)" = "#FDBA74",
        "R2Y (observed)" = "#0072B2",
        "Q2 (observed)" = "#D55E00"
      )) +
      ggplot2::labs(
        title = sprintf("%s Permutation Validation (%d permutations)", title_prefix, nrow(perms)),
        subtitle = sprintf("Observed R2Y = %.3f (p = %.3f) | Observed Q2 = %.3f (p = %.3f)",
                           obs[["R2Y(cum)"]], p_r2_val, obs[["Q2(cum)"]], p_q2_val),
        x = "Correlation between permuted and original class labels",
        y = "R2Y / Q2",
        color = NULL,
        shape = NULL
      ) +
      theme_omics()
  } else {
    perm_plot <- ggplot2::ggplot() +
      ggplot2::annotate("text", x = 0, y = 0, label = "Set Permutations > 0 to run label-permutation validation.",
                        size = 4.2, color = "#486581") +
      ggplot2::xlim(-1, 1) + ggplot2::ylim(-1, 1) +
      ggplot2::labs(title = sprintf("%s Permutation Validation", title_prefix)) +
      theme_omics() +
      ggplot2::theme(axis.text = ggplot2::element_blank(), axis.title = ggplot2::element_blank())
  }

  overview_plot <- ggplot2::ggplot(overview_df, ggplot2::aes(x = Metric, y = Value)) +
    ggplot2::geom_col(fill = "#0072B2", width = 0.6) +
    ggplot2::geom_text(ggplot2::aes(label = sprintf("%.3f", Value)), hjust = -0.15, size = 3.2, color = "#132A3E") +
    ggplot2::coord_flip() +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0.05, 0.2))) +
    ggplot2::labs(title = sprintf("%s Model Quality Overview", title_prefix), subtitle = engine_label, x = NULL, y = NULL) +
    theme_omics()

  # Standardized column names matching previous exports
  colnames(score_df)[2:3] <- if (title_prefix == "OPLS-DA") c("Predictive", "Orthogonal") else c("Comp1", "Comp2")

  list(
    model = ropls_model,
    model_type = model_type,
    engine = engine_label,
    score_table = score_df,
    vip_table = vip_df,
    splot_table = splot_df,
    overview_table = overview_df,
    score_plot = score_plot,
    vip_plot = vip_plot,
    splot = splot,
    permutation_plot = perm_plot,
    overview_plot = overview_plot,
    permutations = perm_eff,
    notes = notes
  )
}

# Backward-compatible wrapper
run_oplsda <- function(norm, class, permutations = 20L) {
  run_supervised_pls(norm, class, model_type = "oplsda", permutations = permutations)
}

# ---------------------------------------------------------------------------
# Heatmap (pheatmap with pure ggplot2 clustered fallback)
# ---------------------------------------------------------------------------

run_heatmap <- function(
  norm,
  class,
  top_n = 40L,
  distance = "euclidean",
  cluster_method = "ward.D2",
  palette_name = "blue-red",
  rank_by = c("pvalue", "variance", "log2fc"),
  scale_rows = TRUE,
  fc_mat = norm,
  fc_is_log2 = FALSE
) {
  rank_by <- match.arg(rank_by)
  mat <- norm[, colSums(is.na(norm)) == 0, drop = FALSE]
  if (ncol(mat) < 2 || nrow(mat) < 2) {
    stop("Heatmap requires at least 2 complete features and 2 samples.")
  }

  stats_table <- feature_ranking_table(mat, class, criterion = rank_by, fc_mat = fc_mat, fc_is_log2 = fc_is_log2)
  keep <- head(stats_table$Feature, min(max(2L, as.integer(top_n)), ncol(mat)))
  hm <- t(mat[, keep, drop = FALSE])
  if (isTRUE(scale_rows)) {
    hm <- t(scale(t(hm), center = TRUE, scale = TRUE))
  }
  hm[!is.finite(hm)] <- 0

  sample_ann <- data.frame(Class = class)
  rownames(sample_ann) <- rownames(mat)
  ann_colors <- list(Class = get_class_palette(class))

  make_dist <- function(x) {
    if (distance %in% c("pearson", "spearman")) {
      safe_cor_dist(x, method = distance)
    } else {
      stats::dist(x, method = distance)
    }
  }
  row_dist <- make_dist(hm)
  col_dist <- make_dist(t(hm))

  pal_vec <- switch(
    palette_name,
    "blue-red" = c("#2166AC", "#F7FBFF", "#B2182B"),
    "viridis"  = c("#440154", "#21908C", "#FDE725"),
    "navy-green" = c("#17324D", "#F7FBFF", "#009E73"),
    c("#2166AC", "#F7FBFF", "#B2182B")
  )
  colors <- grDevices::colorRampPalette(pal_vec)(100)

  # Build portable ggplot2 fallback (also used when pheatmap isn't installed locally)
  hc_r <- stats::hclust(row_dist, method = cluster_method)
  hc_c <- stats::hclust(col_dist, method = cluster_method)
  ord_r <- rownames(hm)[hc_r$order]
  ord_c <- colnames(hm)[hc_c$order]

  long_hm <- expand.grid(Feature = ord_r, Sample = ord_c, stringsAsFactors = FALSE)
  long_hm$Value <- as.vector(hm[ord_r, ord_c])
  long_hm$Feature <- factor(long_hm$Feature, levels = rev(ord_r))
  long_hm$Sample <- factor(long_hm$Sample, levels = ord_c)

  gg_heatmap <- ggplot2::ggplot(long_hm, ggplot2::aes(x = Sample, y = Feature, fill = Value)) +
    ggplot2::geom_tile() +
    ggplot2::scale_fill_gradientn(colors = colors) +
    ggplot2::labs(
      title = sprintf("Clustered Heatmap (Top %d by %s)", length(keep), rank_by),
      subtitle = sprintf("Distance: %s | Clustering: %s | Scaling: %s",
                         distance, cluster_method, if (scale_rows) "Row Z-score" else "Normalized"),
      x = NULL,
      y = NULL,
      fill = if (scale_rows) "Z-score" else "Value"
    ) +
    theme_omics(base_size = 10.5) +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(angle = 45, hjust = 1),
      panel.grid = ggplot2::element_blank()
    )

  pheatmap_obj <- NULL
  if (requireNamespace("pheatmap", quietly = TRUE)) {
    pheatmap_obj <- pheatmap::pheatmap(
      hm,
      annotation_col = sample_ann,
      annotation_colors = ann_colors,
      color = colors,
      clustering_distance_rows = row_dist,
      clustering_distance_cols = col_dist,
      clustering_method = cluster_method,
      border_color = NA,
      fontsize = 9.5,
      silent = TRUE
    )
  }

  list(
    matrix = hm,
    feature_table = stats_table[stats_table$Feature %in% keep, , drop = FALSE],
    annotation = sample_ann,
    annotation_colors = ann_colors,
    colors = colors,
    row_distance = row_dist,
    col_distance = col_dist,
    cluster_method = cluster_method,
    pheatmap_obj = pheatmap_obj,
    ggplot_fallback = gg_heatmap
  )
}

# ---------------------------------------------------------------------------
# Random Forest Classification + OOB Error + Mean Decrease Accuracy (MetaboAnalyst)
# ---------------------------------------------------------------------------
run_random_forest <- function(norm, class, ntree = 500L, top_n = 20L, seed = 42L) {
  if (nlevels(class) < 2) stop("Random Forest requires at least 2 classes.")
  mat <- norm[, colSums(is.na(norm)) == 0, drop = FALSE]
  mat <- mat[, apply(mat, 2, stats::sd, na.rm = TRUE) > 0, drop = FALSE]
  if (nrow(mat) < 6 || ncol(mat) < 2) stop("Random Forest requires >= 6 samples and >= 2 features.")

  if (!requireNamespace("randomForest", quietly = TRUE)) {
    stop("Package 'randomForest' is required for Random Forest classification (installed in Docker image).")
  }

  ntree_eff <- max(50L, min(as.integer(ntree), 2000L))
  set.seed(seed)
  # Clean column names temporarily for formula-free matrix interface
  rf <- randomForest::randomForest(
    x = mat,
    y = class,
    ntree = ntree_eff,
    importance = TRUE
  )

  imp <- randomForest::importance(rf)
  mda <- if ("MeanDecreaseAccuracy" %in% colnames(imp)) imp[, "MeanDecreaseAccuracy"] else imp[, 1]
  mdg <- if ("MeanDecreaseGini" %in% colnames(imp)) imp[, "MeanDecreaseGini"] else imp[, ncol(imp)]
  imp_df <- data.frame(
    Feature = rownames(imp),
    MeanDecreaseAccuracy = round(as.numeric(mda), 4),
    MeanDecreaseGini = round(as.numeric(mdg), 4),
    check.names = FALSE
  )
  imp_df <- imp_df[order(imp_df$MeanDecreaseAccuracy, decreasing = TRUE), , drop = FALSE]

  oob_rate <- rf$err.rate[nrow(rf$err.rate), "OOB"]
  err_df <- data.frame(
    Trees = seq_len(nrow(rf$err.rate)),
    OOB_Error = rf$err.rate[, "OOB"] * 100
  )
  for (lv in levels(class)) {
    if (lv %in% colnames(rf$err.rate)) {
      err_df[[lv]] <- rf$err.rate[, lv] * 100
    }
  }
  long_err <- do.call(rbind, lapply(setdiff(colnames(err_df), "Trees"), function(col) {
    data.frame(Trees = err_df$Trees, Series = col, ErrorPct = err_df[[col]], stringsAsFactors = FALSE)
  }))
  pal <- c("OOB_Error" = "#132A3E", get_class_palette(class))

  oob_plot <- ggplot2::ggplot(long_err, ggplot2::aes(x = Trees, y = ErrorPct, color = Series)) +
    ggplot2::geom_line(linewidth = 0.85, alpha = 0.9) +
    ggplot2::scale_color_manual(values = pal) +
    ggplot2::labs(
      title = sprintf("Random Forest Classification Error (OOB = %.1f%%)", oob_rate * 100),
      subtitle = sprintf("%d trees | mtry = %d | %d classes", ntree_eff, rf$mtry, nlevels(class)),
      x = "Number of trees",
      y = "Classification error (%)",
      color = NULL
    ) +
    theme_omics()

  top_imp <- head(imp_df, max(3L, as.integer(top_n)))
  imp_plot <- ggplot2::ggplot(top_imp, ggplot2::aes(x = stats::reorder(Feature, MeanDecreaseAccuracy), y = MeanDecreaseAccuracy)) +
    ggplot2::geom_segment(ggplot2::aes(xend = Feature, y = 0, yend = MeanDecreaseAccuracy), color = "#94A3B8", linewidth = 0.7) +
    ggplot2::geom_point(color = "#D55E00", size = 3.4) +
    ggplot2::coord_flip() +
    ggplot2::labs(
      title = sprintf("Random Forest Variable Importance (Top %d)", nrow(top_imp)),
      subtitle = sprintf("OOB accuracy = %.1f%% | Higher Mean Decrease Accuracy = stronger predictor", (1 - oob_rate) * 100),
      x = NULL,
      y = "Mean Decrease Accuracy"
    ) +
    theme_omics()

  conf <- as.data.frame(rf$confusion, check.names = FALSE)
  conf <- data.frame(ActualClass = rownames(conf), conf, check.names = FALSE, row.names = NULL)

  list(
    model = rf,
    oob_error = oob_rate,
    oob_accuracy = 1 - oob_rate,
    importance_table = imp_df,
    confusion_table = conf,
    oob_plot = oob_plot,
    importance_plot = imp_plot
  )
}

# ---------------------------------------------------------------------------
# Sample Clustering: Hierarchical Dendrogram + K-Means on PCA space
# ---------------------------------------------------------------------------
run_sample_clustering <- function(norm, class, k_clusters = NULL, distance = "euclidean", cluster_method = "ward.D2", seed = 42L) {
  mat <- norm[, colSums(is.na(norm)) == 0, drop = FALSE]
  mat <- mat[, apply(mat, 2, stats::sd, na.rm = TRUE) > 0, drop = FALSE]
  if (nrow(mat) < 4 || ncol(mat) < 2) stop("Clustering requires >= 4 samples and >= 2 features.")

  k_eff <- if (is.null(k_clusters)) nlevels(class) else max(2L, min(as.integer(k_clusters), nrow(mat) - 1L))
  d_samples <- if (distance %in% c("pearson", "spearman")) safe_cor_dist(mat, method = distance) else stats::dist(mat, method = distance)
  hc <- stats::hclust(d_samples, method = cluster_method)

  set.seed(seed)
  km <- stats::kmeans(scale(mat, center = TRUE, scale = FALSE), centers = k_eff, nstart = 25)
  pca <- stats::prcomp(mat, center = TRUE, scale. = FALSE)
  var_exp <- (pca$sdev^2) / sum(pca$sdev^2)

  df <- data.frame(
    Sample = rownames(mat),
    TrueClass = class,
    KMeansCluster = factor(paste0("Cluster_", km$cluster)),
    PC1 = pca$x[, 1],
    PC2 = if (ncol(pca$x) >= 2) pca$x[, 2] else 0,
    check.names = FALSE
  )

  pal <- get_class_palette(df$KMeansCluster)
  km_plot <- ggplot2::ggplot(df, ggplot2::aes(x = PC1, y = PC2, color = KMeansCluster, shape = TrueClass)) +
    ggplot2::geom_point(size = 3.5, alpha = 0.9) +
    ggplot2::scale_color_manual(values = pal) +
    ggplot2::labs(
      title = sprintf("Unsupervised K-Means (k = %d) Projected on PCA", k_eff),
      subtitle = "Color = unsupervised K-means cluster | Shape = known biological class",
      x = sprintf("PC1 (%.1f%%)", var_exp[1] * 100),
      y = sprintf("PC2 (%.1f%%)", if (length(var_exp) >= 2) var_exp[2] * 100 else 0),
      color = "K-Means",
      shape = "True Class"
    ) +
    theme_omics()

  # Agreement contingency table
  ct <- as.data.frame.matrix(table(TrueClass = df$TrueClass, Cluster = df$KMeansCluster))
  ct <- data.frame(TrueClass = rownames(ct), ct, check.names = FALSE, row.names = NULL)

  list(hclust = hc, table = df[, c("Sample", "TrueClass", "KMeansCluster")], contingency = ct, kmeans_plot = km_plot)
}
