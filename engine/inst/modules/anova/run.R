run <- function(ds, params, ctx) {
  oa_guard_microbiome_de(oa_get_block(ds, params$block))
  ds2 <- oa_drop_groups(ds, params$block, unlist(params$exclude_groups), params$group_column)
  m <- ds2$blocks[[params$block]]$assay
  g <- factor(oa_sample_groups(ds2, params$block, params$group_column))
  if (nlevels(g) < 3) ctx$warn("Hay menos de 3 grupos: para dos grupos es equivalente a un t-test.")
  pairs_sig <- function(pm) {
    if (is.null(pm)) return("")
    idx <- which(!is.na(pm) & pm < 0.05, arr.ind = TRUE)
    if (!nrow(idx)) return("")
    paste(sprintf("%s-%s", rownames(pm)[idx[, 1]], colnames(pm)[idx[, 2]]), collapse = "; ")
  }
  one <- function(v) {
    ok <- !is.na(v)
    if (length(unique(g[ok])) < 2) return(list(NA_real_, NA_real_, ""))
    if (params$method == "anova") {
      fit <- stats::aov(v ~ g, subset = ok)
      tab <- summary(fit)[[1]]
      post <- if (params$posthoc == "tukey") {
        tk <- suppressWarnings(tryCatch(stats::TukeyHSD(fit)$g, error = function(e) NULL))
        if (is.null(tk)) "" else {
          sig <- rownames(tk)[!is.na(tk[, "p adj"]) & tk[, "p adj"] < 0.05]
          paste(sig, collapse = "; ")
        }
      } else {
        pairs_sig(suppressWarnings(stats::pairwise.t.test(v, g, p.adjust.method = "none", pool.sd = TRUE))$p.value)
      }
      list(tab[1, "F value"], tab[1, "Pr(>F)"], post)
    } else {
      kt <- stats::kruskal.test(v ~ g)
      post <- pairs_sig(suppressWarnings(
        stats::pairwise.wilcox.test(v, g, p.adjust.method = "BH", exact = FALSE)
      )$p.value)
      list(unname(kt$statistic), kt$p.value, post)
    }
  }
  res <- lapply(seq_len(nrow(m)), function(i) one(m[i, ]))
  stat <- vapply(res, function(r) as.numeric(r[[1]]), 0)
  p <- vapply(res, function(r) as.numeric(r[[2]]), 0)
  fdr <- stats::p.adjust(p, "BH")
  crit <- if (isTRUE(params$use_fdr)) fdr else p
  out <- data.frame(
    feature_id = rownames(m), statistic = stat, p.value = p, fdr = fdr, log10p = -log10(p),
    significant = !is.na(crit) & crit < params$threshold,
    posthoc = vapply(res, function(r) as.character(r[[3]]), ""),
    stringsAsFactors = FALSE
  )
  top_k <- min(as.integer(params$top_boxplots %||% 6L), nrow(out))
  ord <- order(out$p.value, na.last = TRUE)
  if (top_k > 0L) {
    top_ids <- out$feature_id[ord[seq_len(top_k)]]
    rows <- lapply(top_ids, function(fid) {
      ri <- match(fid, out$feature_id)
      data.frame(
        feature_id = fid,
        group = as.character(g),
        value = as.numeric(m[fid, ]),
        p.value = out$p.value[ri],
        fdr = out$fdr[ri],
        posthoc = out$posthoc[ri],
        stringsAsFactors = FALSE
      )
    })
    posthoc_data <- do.call(rbind, rows)
    posthoc_data <- posthoc_data[is.finite(posthoc_data$value), , drop = FALSE]
  } else {
    posthoc_data <- data.frame(
      feature_id = character(0), group = character(0), value = numeric(0),
      p.value = numeric(0), fdr = numeric(0), posthoc = character(0),
      stringsAsFactors = FALSE
    )
  }
  list(ds = ds, results = list(anova = out, posthoc_data = posthoc_data))
}
