run <- function(ds, params, ctx) {
  d <- oa_complete_matrix(ds, params$block, ctx, unlist(params$exclude_groups))
  k <- min(params$n_pcs, nrow(d$x) - 1L, ncol(d$x))
  p <- stats::prcomp(d$x, center = TRUE, scale. = FALSE, rank. = k)
  ve <- p$sdev^2 / sum(p$sdev^2)
  scores <- data.frame(
    sample_id = rownames(d$x),
    group = d$group,
    p$x[, seq_len(k), drop = FALSE],
    check.names = FALSE
  )
  loadings <- data.frame(
    feature_id = rownames(p$rotation),
    p$rotation[, seq_len(k), drop = FALSE],
    check.names = FALSE
  )
  variance <- data.frame(
    pc = paste0("PC", seq_along(ve)),
    var_pct = 100 * ve,
    cum_pct = 100 * cumsum(ve),
    stringsAsFactors = FALSE
  )

  # PERMANOVA global y por pares (sin QC/BLANK, estilo MetaboAnalyst 6.0)
  perm_rows <- list()
  if (isTRUE(params$run_permanova %||% TRUE) && requireNamespace("vegan", quietly = TRUE)) {
    keep_bio <- !(d$group %in% c("QC", "BLANK"))
    xb <- d$x[keep_bio, , drop = FALSE]
    gb <- factor(d$group[keep_bio])
    if (nlevels(gb) >= 2L && nrow(xb) >= 4L) {
      dm <- stats::dist(xb)
      ad_all <- tryCatch(
        suppressMessages(vegan::adonis2(dm ~ gb, permutations = 499L)),
        error = function(e) NULL
      )
      if (!is.null(ad_all) && nrow(ad_all) >= 1L) {
        perm_rows[[1L]] <- data.frame(
          comparison = "Global (all groups)",
          F_model = as.numeric(ad_all$F[1]),
          R2 = as.numeric(ad_all$R2[1]),
          p_value = as.numeric(ad_all$`Pr(>F)`[1]),
          q_value = as.numeric(ad_all$`Pr(>F)`[1]),
          n_samples = nrow(xb),
          stringsAsFactors = FALSE
        )
      }
      lv <- levels(gb)
      if (length(lv) >= 2L) {
        prs <- utils::combn(lv, 2L, simplify = FALSE)
        pw <- lapply(prs, function(pr) {
          idx <- gb %in% pr
          if (sum(idx) < 4L) return(NULL)
          dm_p <- stats::dist(xb[idx, , drop = FALSE])
          gp <- droplevels(gb[idx])
          ad <- tryCatch(
            suppressMessages(vegan::adonis2(dm_p ~ gp, permutations = 499L)),
            error = function(e) NULL
          )
          if (is.null(ad) || nrow(ad) < 1L) return(NULL)
          data.frame(
            comparison = paste(pr[1], "vs", pr[2]),
            F_model = as.numeric(ad$F[1]),
            R2 = as.numeric(ad$R2[1]),
            p_value = as.numeric(ad$`Pr(>F)`[1]),
            q_value = NA_real_,
            n_samples = sum(idx),
            stringsAsFactors = FALSE
          )
        })
        pw <- Filter(Negate(is.null), pw)
        if (length(pw)) {
          pw_df <- do.call(rbind, pw)
          pw_df$q_value <- stats::p.adjust(pw_df$p_value, method = "BH")
          perm_rows[[length(perm_rows) + 1L]] <- pw_df
        }
      }
    }
  }
  permanova <- if (length(perm_rows)) {
    do.call(rbind, perm_rows)
  } else {
    data.frame(
      comparison = character(0), F_model = numeric(0), R2 = numeric(0),
      p_value = numeric(0), q_value = numeric(0), n_samples = integer(0),
      stringsAsFactors = FALSE
    )
  }

  list(ds = ds, results = list(scores = scores, loadings = loadings, variance = variance, permanova = permanova))
}
