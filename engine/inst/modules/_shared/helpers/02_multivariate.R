# PLS-DA (ortho = FALSE) u OPLS-DA (ortho = TRUE) con ropls: scores, loadings, VIP con medias por grupo,
# cv_perf por componente, S-plot (OPLS-DA), resumen y permutaciones.
oa_opls <- function(ds, params, ctx, ortho) {
  if (params$permutations < 100) {
    ctx$warn("Menos de 100 permutaciones: la validacion del modelo es poco fiable (regla 15).")
  }
  d <- oa_complete_matrix(ds, params$block, ctx, unlist(params$exclude_groups))
  ga <- trimws(as.character(params$group_a %||% ""))
  gb <- trimws(as.character(params$group_b %||% ""))
  if (nzchar(ga) && nzchar(gb)) {
    if (identical(ga, gb)) stop("Elige dos grupos distintos.", call. = FALSE)
    keep_pair <- d$group %in% c(ga, gb)
    if (sum(keep_pair) < 4L) stop("No hay suficientes muestras para esos dos grupos.", call. = FALSE)
    d$x <- d$x[keep_pair, , drop = FALSE]
    d$group <- d$group[keep_pair]
  }
  y <- factor(d$group)
  if (ortho && nlevels(y) != 2L) {
    stop("OPLS-DA compara exactamente dos grupos; elige Group A y Group B o excluye los demas.", call. = FALSE)
  }
  seg <- min(params$cv_segments, nrow(d$x))
  fit <- suppressMessages(suppressWarnings(ropls::opls(
    d$x, y, predI = if (ortho) 1 else params$n_comp, orthoI = if (ortho) NA else 0, crossvalI = seg,
    permI = params$permutations, fig.pdfC = "none", info.txtC = "none", scaleC = "center"
  )))
  sm <- ropls::getSummaryDF(fit)
  sc <- ropls::getScoreMN(fit)
  scores <- data.frame(sample_id = rownames(d$x), group = d$group, sc, check.names = FALSE)
  if (ortho) scores$o1 <- ropls::getScoreMN(fit, orthoL = TRUE)[, 1]

  # Loadings
  ld <- ropls::getLoadingMN(fit)
  loadings <- data.frame(feature_id = rownames(ld), ld, check.names = FALSE)
  if (ortho) {
    ld_o <- tryCatch(ropls::getLoadingMN(fit, orthoL = TRUE), error = function(e) NULL)
    if (!is.null(ld_o) && ncol(ld_o) >= 1L) loadings$o1 <- ld_o[, 1]
  }

  # Correlacion p(corr) y covarianza p[1] con el componente predictivo t1 (S-plot y PathCraft)
  t1 <- as.numeric(sc[, 1])
  cov_p1 <- as.numeric(stats::cov(d$x, t1))
  p_corr <- suppressWarnings(as.numeric(stats::cor(d$x, t1)))
  cov_p1[!is.finite(cov_p1)] <- 0
  p_corr[!is.finite(p_corr)] <- 0

  vip_vec <- unname(ropls::getVipVn(fit))
  vip <- data.frame(
    feature_id = colnames(d$x),
    VIP = vip_vec,
    p_corr = p_corr,
    cov_p1 = cov_p1,
    oa_group_means(d$x, d$group),
    check.names = FALSE
  )

  pick <- function(n) if (n %in% names(sm)) as.numeric(sm[[n]]) else NA_real_
  mdf <- fit@modelDF
  n_ortho <- if (ortho && "ort" %in% names(sm)) as.integer(sm[["ort"]]) else 0L
  r2x_pred <- if (!is.null(mdf) && "R2X" %in% names(mdf) && nrow(mdf) >= 1L) as.numeric(mdf$R2X[1]) else NA_real_
  r2x_ortho <- if (ortho && !is.null(mdf) && "R2X" %in% names(mdf) && nrow(mdf) >= 2L) {
    sum(as.numeric(mdf$R2X[-1]), na.rm = TRUE)
  } else {
    0
  }
  summary <- data.frame(
    R2X = pick("R2X(cum)"), R2Y = pick("R2Y(cum)"), Q2 = pick("Q2(cum)"),
    pR2Y = pick("pR2Y"), pQ2 = pick("pQ2"), n_comp = ncol(sc),
    n_ortho = n_ortho, r2x_pred = r2x_pred, r2x_ortho = r2x_ortho
  )

  # Rendimiento por componente (estilo MetaboAnalyst PLS-DA CV: Accuracy / R2Y / Q2)
  cv_perf <- if (!ortho && !is.null(mdf) && nrow(mdf) >= 1L) {
    nc_max <- min(max(ncol(sc), 3L), 5L, nrow(d$x) - 2L, ncol(d$x))
    acc_vec <- vapply(seq_len(nc_max), function(k) {
      fk <- tryCatch(
        suppressMessages(suppressWarnings(ropls::opls(
          d$x, y, predI = k, orthoI = 0L, crossvalI = seg, permI = 0L,
          fig.pdfC = "none", info.txtC = "none", scaleC = "center"
        ))),
        error = function(e) NULL
      )
      if (is.null(fk)) return(NA_real_)
      pr <- tryCatch(ropls::fitted(fk), error = function(e) NULL)
      if (is.null(pr) || length(pr) != length(y)) return(NA_real_)
      mean(as.character(pr) == as.character(y))
    }, numeric(1))
    fmax <- tryCatch(
      suppressMessages(suppressWarnings(ropls::opls(
        d$x, y, predI = nc_max, orthoI = 0L, crossvalI = seg, permI = 0L,
        fig.pdfC = "none", info.txtC = "none", scaleC = "center"
      ))),
      error = function(e) fit
    )
    dfm <- fmax@modelDF
    nr_m <- min(nc_max, nrow(dfm))
    data.frame(
      component = seq_len(nr_m),
      R2X = as.numeric(dfm$`R2X(cum)`[seq_len(nr_m)]),
      R2Y = as.numeric(dfm$`R2Y(cum)`[seq_len(nr_m)]),
      Q2 = as.numeric(dfm$`Q2(cum)`[seq_len(nr_m)]),
      accuracy = acc_vec[seq_len(nr_m)],
      stringsAsFactors = FALSE
    )
  } else if (!is.null(mdf) && nrow(mdf) >= 1L) {
    data.frame(
      component = seq_len(nrow(mdf)),
      label = rownames(mdf),
      R2X = as.numeric(mdf$R2X),
      R2Y = as.numeric(mdf$R2Y),
      Q2 = as.numeric(mdf$Q2),
      stringsAsFactors = FALSE
    )
  } else {
    data.frame(component = integer(0), R2X = numeric(0), R2Y = numeric(0), Q2 = numeric(0))
  }

  splot <- data.frame(
    feature_id = colnames(d$x),
    p1 = cov_p1,
    pcorr1 = p_corr,
    VIP = vip_vec,
    oa_group_means(d$x, d$group),
    check.names = FALSE
  )

  perm <- fit@suppLs$permMN
  permutations <- if (is.null(perm) || !nrow(perm)) {
    data.frame(sim = numeric(0), R2Y = numeric(0), Q2 = numeric(0))
  } else {
    data.frame(sim = perm[, "sim"], R2Y = perm[, "R2Y(cum)"], Q2 = perm[, "Q2(cum)"])
  }

  res <- list(
    scores = scores, loadings = loadings, vip = vip,
    summary = summary, cv_perf = cv_perf, permutations = permutations
  )
  if (ortho) res$splot <- splot
  list(ds = ds, results = res)
}

# Distancia entre filas de x según el método de MetaboAnalyst (euclidean, pearson o spearman).
oa_dist <- function(x, distance) {
  if (distance == "euclidean") return(stats::dist(x))
  stats::as.dist(1 - stats::cor(t(x), method = distance, use = "pairwise.complete.obs"))
}

# Resultados comunes de clustering de features: asignación y perfil mediano de cada clúster por muestra.
oa_cluster_profiles <- function(ds, clusters, m, group) {
  prof <- do.call(rbind, lapply(sort(unique(clusters$cluster)), function(k) {
    sel <- clusters$feature_id[clusters$cluster == k]
    data.frame(cluster = k, sample_id = rownames(m), group = group, order = seq_len(nrow(m)),
               median = apply(m[, sel, drop = FALSE], 1, stats::median))
  }))
  list(ds = ds, results = list(clusters = clusters, profiles = prof))
}

