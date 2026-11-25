# Missing-value imputation (MetaboAnalyst & Perseus/ProteoAnalyst MNAR),
# sample normalization (incl. PQN & Quantile), transformation, scaling, and
# Before-vs-After diagnostic plots.

impute_matrix <- function(mat, method = "min5", is_log2 = FALSE, seed = 42L) {
  out <- mat
  n_na <- sum(is.na(out))
  if (n_na == 0L) {
    return(list(mat = out, note = "No missing values detected; imputation was not needed."))
  }

  if (method == "none") {
    keep <- colSums(is.na(out)) == 0
    if (sum(keep) < 2) {
      stop("Removing all incomplete features leaves fewer than 2 features. Choose an imputation method.")
    }
    return(list(
      mat = out[, keep, drop = FALSE],
      note = sprintf("Dropped %d feature(s) containing missing values (no imputation).", sum(!keep))
    ))
  }

  if (method == "zero") {
    out[is.na(out)] <- 0
    return(list(mat = out, note = sprintf("Imputed %d missing value(s) with 0.", n_na)))
  }

  if (method == "median") {
    for (j in seq_len(ncol(out))) {
      na_idx <- is.na(out[, j])
      if (any(na_idx)) {
        med <- stats::median(out[, j], na.rm = TRUE)
        out[na_idx, j] <- if (is.finite(med)) med else 0
      }
    }
    return(list(mat = out, note = sprintf("Imputed %d missing value(s) with per-feature median (MCAR).", n_na)))
  }

  if (method == "minprob") {
    # Perseus / ProteoAnalyst MNAR down-shifted Gaussian imputation (deterministic seed)
    set.seed(seed)
    all_vals <- out[is.finite(out)]
    glob_mean <- mean(all_vals)
    glob_sd <- stats::sd(all_vals)
    if (!is.finite(glob_sd) || glob_sd == 0) glob_sd <- 1
    for (i in seq_len(nrow(out))) {
      na_idx <- is.na(out[i, ])
      if (any(na_idx)) {
        row_vals <- out[i, !na_idx]
        mu <- if (length(row_vals) >= 3) mean(row_vals) else glob_mean
        sd_i <- if (length(row_vals) >= 3) stats::sd(row_vals) else glob_sd
        if (!is.finite(sd_i) || sd_i == 0) sd_i <- glob_sd
        draws <- stats::rnorm(sum(na_idx), mean = mu - 1.8 * sd_i, sd = 0.3 * sd_i)
        if (!is_log2) {
          min_pos <- suppressWarnings(min(row_vals[row_vals > 0], na.rm = TRUE))
          if (!is.finite(min_pos)) min_pos <- 1e-3
          draws <- pmax(draws, min_pos / 10)
        }
        out[i, na_idx] <- draws
      }
    }
    return(list(
      mat = out,
      note = sprintf("Imputed %d missing value(s) via Perseus MinProb down-shifted normal (shift = 1.8 SD, width = 0.3 SD, seed = %d).", n_na, seed)
    ))
  }

  if (method == "knn") {
    # Pure-R deterministic sample-wise kNN imputation (k = 5) on standardized features
    k_eff <- min(5L, max(1L, nrow(out) - 1L))
    col_meds <- apply(out, 2, stats::median, na.rm = TRUE)
    col_meds[!is.finite(col_meds)] <- 0
    filled <- out
    for (j in seq_len(ncol(filled))) {
      filled[is.na(filled[, j]), j] <- col_meds[j]
    }
    z <- scale(filled)
    z[!is.finite(z)] <- 0
    dmat <- as.matrix(stats::dist(z))
    diag(dmat) <- Inf
    for (i in seq_len(nrow(out))) {
      na_cols <- which(is.na(out[i, ]))
      if (!length(na_cols)) next
      ord <- order(dmat[i, ])
      for (j in na_cols) {
        obs_nbrs <- ord[!is.na(out[ord, j])]
        if (length(obs_nbrs) > 0) {
          nbrs <- head(obs_nbrs, k_eff)
          w <- 1 / pmax(dmat[i, nbrs], 1e-6)
          out[i, j] <- sum(w * out[nbrs, j]) / sum(w)
        } else {
          out[i, j] <- col_meds[j]
        }
      }
    }
    return(list(mat = out, note = sprintf("Imputed %d missing value(s) using k-Nearest Neighbors (k = %d).", n_na, k_eff)))
  }

  # Default: MetaboAnalyst 1/5 minimum positive value (LoD)
  for (j in seq_len(ncol(out))) {
    x <- out[, j]
    if (!any(is.na(x))) next
    if (is_log2) {
      min_v <- suppressWarnings(min(x, na.rm = TRUE))
      x[is.na(x)] <- if (is.finite(min_v)) (min_v - 1.0) else 0
    } else {
      min_pos <- suppressWarnings(min(x[x > 0], na.rm = TRUE))
      if (!is.finite(min_pos)) min_pos <- suppressWarnings(min(abs(x), na.rm = TRUE))
      if (!is.finite(min_pos) || min_pos == 0) min_pos <- 1
      x[is.na(x)] <- min_pos / 5
    }
    out[, j] <- x
  }
  list(
    mat = out,
    note = if (is_log2) {
      sprintf("Imputed %d missing value(s) with feature minimum minus 1.0 log2 unit (half intensity LoD).", n_na)
    } else {
      sprintf("Imputed %d missing value(s) with 1/5 of each feature's minimum positive value (LoD).", n_na)
    }
  )
}

# Backward-compatible helper
impute_min_positive <- function(mat) {
  impute_matrix(mat, method = "min5", is_log2 = FALSE)$mat
}

quantile_normalize <- function(mat) {
  if (requireNamespace("preprocessCore", quietly = TRUE)) {
    out <- tryCatch(preprocessCore::normalize.quantiles(as.matrix(t(mat)), copy = TRUE), error = function(e) NULL)
    if (!is.null(out)) {
      out <- t(out)
      rownames(out) <- rownames(mat)
      colnames(out) <- colnames(mat)
      return(out)
    }
  }
  ranks <- t(apply(mat, 1, rank, ties.method = "min", na.last = "keep"))
  sorted <- t(apply(mat, 1, sort, na.last = NA))
  means <- colMeans(sorted, na.rm = TRUE)
  out <- mat
  for (i in seq_len(nrow(mat))) {
    out[i, ] <- means[ranks[i, ]]
  }
  rownames(out) <- rownames(mat)
  colnames(out) <- colnames(mat)
  out
}

# Probabilistic Quotient Normalization (Dieterle et al., Anal Chem 2006)
pqn_normalize <- function(mat, is_log2 = FALSE) {
  if (is_log2) {
    ref <- apply(mat, 2, stats::median, na.rm = TRUE)
    shifts <- apply(sweep(mat, 2, ref, "-"), 1, stats::median, na.rm = TRUE)
    shifts[!is.finite(shifts)] <- 0
    return(sweep(mat, 1, shifts, "-"))
  }
  ref <- apply(mat, 2, stats::median, na.rm = TRUE)
  ref[ref == 0 | !is.finite(ref)] <- NA_real_
  quotients <- sweep(mat, 2, ref, "/")
  factors <- apply(quotients, 1, stats::median, na.rm = TRUE)
  factors[factors == 0 | !is.finite(factors)] <- 1
  sweep(mat, 1, factors, "/")
}

normalize_dataset <- function(
  data,
  row_norm = "median",
  trans_norm = "none",
  scale_norm = "mean",
  reference_feature = NULL,
  impute_method = "min5",
  is_log2_input = FALSE
) {
  imp <- impute_matrix(data, method = impute_method, is_log2 = is_log2_input)
  raw_imputed <- imp$mat
  mat <- raw_imputed
  messages <- imp$note

  # 1. Sample normalization (respects log2 additive vs linear multiplicative scale)
  if (row_norm == "sum") {
    if (is_log2_input) {
      lin <- 2^mat
      rs <- rowSums(lin, na.rm = TRUE)
      rs[rs == 0 | !is.finite(rs)] <- 1
      mat <- log2(sweep(lin, 1, rs, "/") * 1e6)
      messages <- c(messages, "Sum normalization applied on back-transformed linear scale (CPM) and returned in log2.")
    } else {
      row_sums <- rowSums(mat, na.rm = TRUE)
      row_sums[row_sums == 0 | !is.finite(row_sums)] <- 1
      mat <- sweep(mat, 1, row_sums, "/") * 1000
    }
  } else if (row_norm == "median") {
    row_medians <- apply(mat, 1, stats::median, na.rm = TRUE)
    if (is_log2_input) {
      global_med <- stats::median(row_medians, na.rm = TRUE)
      mat <- sweep(mat, 1, row_medians - global_med, "-")
      messages <- c(messages, "Median centering applied additively on log2 proteomics intensities.")
    } else {
      row_medians[row_medians == 0 | !is.finite(row_medians)] <- 1
      mat <- sweep(mat, 1, row_medians, "/") * stats::median(row_medians, na.rm = TRUE)
    }
  } else if (row_norm == "pqn") {
    mat <- pqn_normalize(mat, is_log2 = is_log2_input)
    messages <- c(messages, "Applied Probabilistic Quotient Normalization (Dieterle et al., 2006).")
  } else if (row_norm == "quantile") {
    mat <- quantile_normalize(mat)
  } else if (row_norm == "reference") {
    if (is.null(reference_feature) || !reference_feature %in% colnames(mat)) {
      stop("Select a valid reference feature for reference normalization.")
    }
    ref <- mat[, reference_feature]
    if (is_log2_input) {
      ref[!is.finite(ref)] <- stats::median(ref, na.rm = TRUE)
      mat <- sweep(mat, 1, ref - stats::median(ref, na.rm = TRUE), "-")
    } else {
      ref[ref == 0 | !is.finite(ref)] <- NA
      ref[is.na(ref)] <- stats::median(ref, na.rm = TRUE)
      if (!is.finite(ref[1])) stop("The selected reference feature cannot be used for normalization.")
      mat <- sweep(mat, 1, ref, "/") * 1000
    }
    keep <- colnames(mat) != reference_feature
    mat <- mat[, keep, drop = FALSE]
    raw_imputed <- raw_imputed[, keep, drop = FALSE]
    messages <- c(messages, sprintf("Reference feature '%s' was removed after normalization.", reference_feature))
  }

  # Save pre-scaling matrix for accurate Fold-Change computation in Volcano
  fc_mat <- mat
  fc_is_log2 <- is_log2_input

  # 2. Transformation
  if (is_log2_input && trans_norm %in% c("log2", "log10")) {
    messages <- c(messages, sprintf("Warning: applying %s transformation on data already marked as log2-transformed.", trans_norm))
  }
  if (trans_norm == "log10") {
    min_val <- suppressWarnings(min(abs(mat[mat != 0]), na.rm = TRUE)) / 10
    if (!is.finite(min_val) || min_val == 0) min_val <- 1e-6
    mat <- log10((mat + sqrt(mat^2 + min_val^2)) / 2)
  } else if (trans_norm == "log2") {
    min_val <- suppressWarnings(min(abs(mat[mat != 0]), na.rm = TRUE)) / 10
    if (!is.finite(min_val) || min_val == 0) min_val <- 1e-6
    mat <- log2((mat + sqrt(mat^2 + min_val^2)) / 2)
    if (!is_log2_input) {
      # Keep unscaled log2 matrix for proteomics-consistent log2FC option if desired
      fc_mat_log2 <- mat
    }
  } else if (trans_norm == "sqrt") {
    min_val <- suppressWarnings(min(abs(mat[mat != 0]), na.rm = TRUE)) / 10
    if (!is.finite(min_val) || min_val == 0) min_val <- 1e-6
    mat <- sqrt((mat + sqrt(mat^2 + min_val^2)) / 2)
  } else if (trans_norm == "cube") {
    mat <- sign(mat) * abs(mat)^(1 / 3)
  }

  unscaled_mat <- mat

  # 3. Scaling
  if (scale_norm == "mean") {
    mat <- scale(mat, center = TRUE, scale = FALSE)
  } else if (scale_norm == "auto") {
    sds <- apply(mat, 2, stats::sd, na.rm = TRUE)
    sds[sds == 0 | !is.finite(sds)] <- 1
    mat <- sweep(scale(mat, center = TRUE, scale = FALSE), 2, sds, "/")
  } else if (scale_norm == "pareto") {
    sds <- apply(mat, 2, stats::sd, na.rm = TRUE)
    sds[sds == 0 | !is.finite(sds)] <- 1
    mat <- sweep(scale(mat, center = TRUE, scale = FALSE), 2, sqrt(sds), "/")
  } else if (scale_norm == "range") {
    ranges <- apply(mat, 2, function(x) diff(range(x, na.rm = TRUE)))
    ranges[ranges == 0 | !is.finite(ranges)] <- 1
    mat <- sweep(scale(mat, center = TRUE, scale = FALSE), 2, ranges, "/")
  }

  mat <- as.matrix(mat)
  storage.mode(mat) <- "numeric"
  mat[!is.finite(mat)] <- NA
  keep <- colSums(is.na(mat)) < nrow(mat)
  mat <- mat[, keep, drop = FALSE]
  fc_mat <- fc_mat[, colnames(mat), drop = FALSE]
  unscaled_mat <- unscaled_mat[, colnames(mat), drop = FALSE]
  raw_imputed <- raw_imputed[, colnames(mat), drop = FALSE]

  list(
    norm = mat,
    unscaled = unscaled_mat,
    fc = fc_mat,
    raw_imputed = raw_imputed,
    fc_is_log2 = fc_is_log2,
    messages = messages,
    params = list(
      impute_method = impute_method,
      row_norm = row_norm,
      trans_norm = trans_norm,
      scale_norm = scale_norm,
      is_log2_input = is_log2_input
    )
  )
}

# MetaboAnalyst-style Before vs After Normalization diagnostic plots
plot_normalization_diagnostics <- function(norm_res, class, max_samples = 30L) {
  before <- norm_res$raw_imputed
  after <- norm_res$norm
  pal <- get_class_palette(class)

  # Density comparison across all feature values
  b_vals <- as.numeric(before)
  a_vals <- as.numeric(after)
  b_vals <- b_vals[is.finite(b_vals)]
  a_vals <- a_vals[is.finite(a_vals)]
  if (length(b_vals) > 50000L) b_vals <- b_vals[seq(1L, length(b_vals), length.out = 50000L)]
  if (length(a_vals) > 50000L) a_vals <- a_vals[seq(1L, length(a_vals), length.out = 50000L)]

  dens_df <- rbind(
    data.frame(Value = b_vals, Stage = "Before normalization", stringsAsFactors = FALSE),
    data.frame(Value = a_vals, Stage = "After normalization", stringsAsFactors = FALSE)
  )
  dens_df$Stage <- factor(dens_df$Stage, levels = c("Before normalization", "After normalization"))

  density_plot <- ggplot2::ggplot(dens_df, ggplot2::aes(x = Value, fill = Stage, color = Stage)) +
    ggplot2::geom_density(alpha = 0.28, linewidth = 0.8) +
    ggplot2::facet_wrap(~Stage, scales = "free") +
    ggplot2::scale_fill_manual(values = c("Before normalization" = "#64748B", "After normalization" = "#0072B2")) +
    ggplot2::scale_color_manual(values = c("Before normalization" = "#475569", "After normalization" = "#00518C")) +
    ggplot2::labs(
      title = "Global Intensity Distribution: Before vs After",
      x = "Feature intensity / scaled value",
      y = "Density"
    ) +
    theme_omics() +
    ggplot2::theme(legend.position = "none")

  # Sample-wise boxplots (capped to max_samples for classroom readability)
  idx <- seq_len(min(nrow(before), max_samples))
  make_long <- function(m, stage_label) {
    sub <- m[idx, , drop = FALSE]
    data.frame(
      Sample = rep(rownames(sub), times = ncol(sub)),
      Class = rep(as.character(class[idx]), times = ncol(sub)),
      Value = as.numeric(sub),
      Stage = stage_label,
      stringsAsFactors = FALSE
    )
  }
  box_df <- rbind(make_long(before, "Before normalization"), make_long(after, "After normalization"))
  box_df <- box_df[is.finite(box_df$Value), , drop = FALSE]
  box_df$Stage <- factor(box_df$Stage, levels = c("Before normalization", "After normalization"))
  box_df$Sample <- factor(box_df$Sample, levels = rev(rownames(before)[idx]))

  boxplot_samples <- ggplot2::ggplot(box_df, ggplot2::aes(x = Sample, y = Value, fill = Class)) +
    ggplot2::geom_boxplot(outlier.size = 0.6, alpha = 0.78, linewidth = 0.35) +
    ggplot2::coord_flip() +
    ggplot2::facet_wrap(~Stage, scales = "free_x") +
    ggplot2::scale_fill_manual(values = pal) +
    ggplot2::labs(
      title = sprintf("Sample-wise Distributions (showing %d of %d samples)", length(idx), nrow(before)),
      x = NULL,
      y = "Intensity / normalized value"
    ) +
    theme_omics(base_size = 11)

  list(density_plot = density_plot, sample_boxplot = boxplot_samples)
}
