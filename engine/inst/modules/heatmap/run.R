run <- function(ds, params, ctx) {
  d <- oa_complete_matrix(ds, params$block, ctx, unlist(params$exclude_groups))
  g <- factor(d$group)
  rank_by <- params$rank_by %||% "anova"

  # Puntuacion de ranking (menor = mas relevante para ordenar)
  rank_score <- function(x, grp, mode) {
    if (identical(mode, "iqr")) {
      val <- apply(x, 2, stats::IQR)
      return(list(order_key = -val, metric = "IQR", score = val))
    }
    if (identical(mode, "variance")) {
      val <- apply(x, 2, stats::var)
      return(list(order_key = -val, metric = "Variance", score = val))
    }
    if (identical(mode, "logfc") && nlevels(grp) >= 2L) {
      lv <- levels(grp)
      means <- vapply(lv, function(l) colMeans(x[grp == l, , drop = FALSE]), numeric(ncol(x)))
      val <- apply(means, 1, function(r) max(r) - min(r))
      return(list(order_key = -val, metric = "MaxMeanDiff", score = val))
    }
    if (identical(mode, "plsda_vip") && nlevels(grp) >= 2L && nrow(x) >= 6L) {
      fit <- tryCatch(
        suppressMessages(suppressWarnings(ropls::opls(
          x, grp, predI = min(2L, nrow(x) - 2L, ncol(x)), orthoI = 0L,
          crossvalI = min(5L, nrow(x)), permI = 0L, fig.pdfC = "none", info.txtC = "none", scaleC = "standard"
        ))),
        error = function(e) NULL
      )
      if (!is.null(fit)) {
        val <- unname(ropls::getVipVn(fit))
        return(list(order_key = -val, metric = "PLSDA_VIP", score = val))
      }
      ctx$warn("PLS-DA VIP no convergio para el ranking del heatmap; se usa ANOVA.")
    }
    if (identical(mode, "ttest") && nlevels(grp) >= 2L) {
      lv <- levels(grp)
      p <- apply(x, 2, function(v) {
        if (length(lv) == 2L) {
          tryCatch(stats::t.test(v[grp == lv[1]], v[grp == lv[2]])$p.value, error = function(e) NA_real_)
        } else {
          prs <- utils::combn(lv, 2L, simplify = FALSE)
          min(vapply(prs, function(pr) {
            tryCatch(stats::t.test(v[grp == pr[1]], v[grp == pr[2]])$p.value, error = function(e) NA_real_)
          }, numeric(1)), na.rm = TRUE)
        }
      })
      p[!is.finite(p)] <- 1
      return(list(order_key = p, metric = "ttest_p", score = p))
    }
    if (nlevels(grp) >= 2L) {
      p <- apply(x, 2, function(v) {
        tryCatch(stats::anova(stats::lm(v ~ grp))[["Pr(>F)"]][1], error = function(e) NA_real_)
      })
      p[!is.finite(p)] <- 1
      return(list(order_key = p, metric = "ANOVA_p", score = p))
    }
    val <- apply(x, 2, stats::IQR)
    list(order_key = -val, metric = "IQR", score = val)
  }

  rk <- rank_score(d$x, g, rank_by)
  k <- min(params$top_n, ncol(d$x))
  sel <- order(rk$order_key)[seq_len(k)]
  m <- t(d$x[, sel, drop = FALSE]) # features x muestras
  col_grp <- as.character(d$group)

  if (isTRUE(params$group_averages) && nlevels(g) >= 2L) {
    lv <- levels(g)
    m_avg <- vapply(lv, function(l) rowMeans(m[, col_grp == l, drop = FALSE], na.rm = TRUE), numeric(nrow(m)))
    m <- matrix(m_avg, nrow = nrow(m), ncol = length(lv), dimnames = list(rownames(m), lv))
    col_grp <- lv
  }

  if (isTRUE(params$scale_rows)) {
    m <- t(scale(t(m)))
  }
  m[!is.finite(m)] <- 0

  ro <- if (isTRUE(params$cluster_rows) && nrow(m) >= 2L) {
    stats::hclust(oa_dist(m, params$distance), method = params$method)$order
  } else {
    seq_len(nrow(m))
  }
  co <- if (isTRUE(params$cluster_samples) && ncol(m) >= 2L) {
    stats::hclust(oa_dist(t(m), params$distance), method = params$method)$order
  } else {
    order(factor(col_grp))
  }

  long <- expand.grid(i = seq_len(nrow(m)), j = seq_len(ncol(m)))
  out <- data.frame(
    feature_id = rownames(m)[long$i],
    sample_id = colnames(m)[long$j],
    group = col_grp[long$j],
    value = m[cbind(long$i, long$j)],
    row_order = match(long$i, ro),
    col_order = match(long$j, co),
    stringsAsFactors = FALSE
  )

  # Anotaciones adicionales del diseno (si no se colapso a medias por grupo)
  ann_cols <- setdiff(unlist(params$annotation_cols), c("sample_id", "group", ""))
  if (!isTRUE(params$group_averages) && length(ann_cols) && !is.null(ds$design)) {
    valid_ann <- intersect(ann_cols, names(ds$design))
    idx_des <- match(out$sample_id, ds$design$sample_id)
    for (ac in valid_ann) {
      out[[paste0("ann_", ac)]] <- as.character(ds$design[[ac]][idx_des])
    }
  }

  feat_tbl <- data.frame(
    feature_id = rownames(m),
    rank = seq_len(nrow(m)),
    rank_metric = rk$metric,
    score = unname(rk$score[sel]),
    row_order = match(seq_len(nrow(m)), ro),
    stringsAsFactors = FALSE
  )
  list(ds = ds, results = list(heatmap = out, features = feat_tbl))
}
