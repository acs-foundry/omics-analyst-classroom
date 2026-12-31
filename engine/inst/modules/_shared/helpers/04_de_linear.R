# Conteos crudos del bloque: los guarda norm_counts en b$counts; si no se ha normalizado, son el propio assay.
oa_counts <- function(b) {
  if (!is.null(b$counts)) return(b$counts)
  if (identical(b$prior_state, "raw") && b$layer %in% c("transcriptomica", "microbioma")) return(b$assay)
  stop("El bloque no tiene conteos crudos: importa una matriz de conteos (formato counts o featurecounts).", call. = FALSE)
}

# Mantiene b$counts alineado con las features y muestras de b$assay tras un filtro o una edición.
oa_sync_counts <- function(b) {
  if (!is.null(b$counts)) b$counts <- b$counts[rownames(b$assay), colnames(b$assay), drop = FALSE]
  b
}

# Diseño del modelo lineal de T20 (factor de interés + covariables en la fórmula + bloque), común a limma (de_design)
# y a los modelos de conteos (de_counts). Con block_fixed = TRUE el bloque entra como efecto fijo (DESeq2, edgeR).
oa_model_frame <- function(ds, block, params, ctx, block_fixed = FALSE) {
  ds2 <- oa_drop_groups(ds, block, unlist(params$exclude_groups))
  ids <- colnames(ds2$blocks[[block]]$assay)
  meta <- data.frame(sample_id = ids, stringsAsFactors = FALSE)
  for (side in c("design", "clinical")) {
    d <- ds2[[side]]
    if (is.null(d)) next
    d <- d[match(ids, d$sample_id), setdiff(names(d), c("sample_id", names(meta))), drop = FALSE]
    meta <- cbind(meta, d)
  }
  block_by <- if (is.null(params$block_by)) "" else params$block_by
  need <- unique(c(params$factor, unlist(params$covariates), if (nzchar(block_by)) block_by))
  miss <- setdiff(need, names(meta))
  if (length(miss)) stop("No existen en el diseño ni en la clínica: ", paste(miss, collapse = ", "), call. = FALSE)
  ok <- stats::complete.cases(meta[need]) & vapply(seq_len(nrow(meta)), function(i) {
    all(nzchar(as.character(unlist(meta[i, need]))))
  }, logical(1))
  if (!all(ok)) ctx$warn(sprintf("%d muestras sin valor en el factor, las covariables o el bloque: no entran en el modelo.",
                                 sum(!ok)))
  meta <- meta[ok, , drop = FALSE]
  f <- factor(meta[[params$factor]])
  if (any(make.names(levels(f)) != levels(f))) {
    stop("Los niveles del factor deben ser sintácticos (letras, números, _ y .): ",
         paste(levels(f), collapse = ", "), call. = FALSE)
  }
  covs <- unlist(params$covariates)
  df <- data.frame(f = f)
  kinds <- character(0)
  for (cv in covs) {
    v <- meta[[cv]]
    num <- suppressWarnings(as.numeric(as.character(v)))
    if (!anyNA(num) && length(unique(num)) > 2) {
      df[[make.names(cv)]] <- num
      kinds[cv] <- "numeric"
    } else {
      df[[make.names(cv)]] <- factor(v)
      kinds[cv] <- "categorical"
    }
  }
  terms <- make.names(covs)
  if (block_fixed && nzchar(block_by)) {
    df[[make.names(block_by)]] <- factor(meta[[block_by]])
    terms <- c(terms, make.names(block_by))
  }
  form <- stats::as.formula(paste("~ 0 + f", if (length(terms)) paste("+", paste(terms, collapse = " + ")) else ""))
  design <- stats::model.matrix(form, data = df)
  colnames(design)[seq_len(nlevels(f))] <- levels(f)
  colnames(design) <- make.names(colnames(design), unique = TRUE)
  if (qr(design)$rank < ncol(design)) stop("El diseño no es de rango completo: alguna covariable está confundida con el factor.",
                                           call. = FALSE)
  parts <- strsplit(unlist(params$contrasts), "=", fixed = TRUE)
  exprs <- vapply(parts, function(p) trimws(p[[length(p)]]), "")
  labels <- vapply(seq_along(parts), function(i) {
    if (length(parts[[i]]) > 1L) trimws(parts[[i]][[1]]) else gsub("[^A-Za-z0-9]+", "_", exprs[[i]])
  }, "")
  cm <- limma::makeContrasts(contrasts = exprs, levels = design)
  colnames(cm) <- labels
  blockvec <- if (nzchar(block_by)) as.character(meta[[block_by]]) else NULL
  model <- data.frame(term = c(params$factor, covs, if (!is.null(blockvec)) block_by),
                      kind = c("factor", unname(kinds[covs]),
                               if (!is.null(blockvec)) if (block_fixed) "block (fixed)" else "block"),
                      n_samples = length(ids[ok]), stringsAsFactors = FALSE)
  list(ids = ids[ok], design = design, cm = cm, labels = labels, blockvec = blockvec, model = model, df = df,
       terms = terms, levels = levels(f))
}

# Ajuste limma de de_design (T20) sobre una matriz features x muestras ya alineada con mf$ids: con bloque,
# duplicateCorrelation; avisa de las features sin datos suficientes; contrastes de mf$cm con eBayes y confint.
# Devuelve la tabla larga (feature_id, contrast, logFC, CI.L, CI.R, AveExpr, t, P.Value, adj.P.Val, stdev_unscaled,
# df_residual) y la correlacion. Las dos ultimas columnas (M11-1) son stdev.unscaled del contraste y df.residual de
# lmFit por feature (nunca df.total de eBayes).
oa_limma_contrasts <- function(m, mf, params, ctx) {
  design <- mf$design
  blockvec <- mf$blockvec
  if (isFALSE(params$moderated) && !is.null(blockvec)) {
    stop("moderated: false no vale con block_by: con la correlación de bloque el t ordinario no tiene unos grados ",
         "de libertad bien definidos. Pon el lote o el emparejamiento en covariates.", call. = FALSE)
  }
  cor <- NA_real_
  if (!is.null(blockvec)) {
    dc <- suppressWarnings(limma::duplicateCorrelation(m, design, block = blockvec))
    cor <- dc$consensus.correlation
    fit0 <- suppressWarnings(limma::lmFit(m, design, block = blockvec, correlation = cor))
  } else {
    fit0 <- suppressWarnings(limma::lmFit(m, design))
  }
  okf <- rowSums(is.na(fit0$coefficients)) == 0 & fit0$df.residual > 0
  if (any(!okf)) ctx$warn(sprintf("%d features sin datos suficientes no entran en el modelo.", sum(!okf)))
  fit <- limma::contrasts.fit(fit0[okf, ], mf$cm)
  if (isFALSE(params$moderated)) {
    # M12-1: t ordinario (sin eBayes): t = coef / (sigma * stdev.unscaled), p y IC con df.residual, BH por contraste
    se <- fit$stdev.unscaled * fit$sigma
    res <- do.call(rbind, lapply(mf$labels, function(co) {
      b <- unname(fit$coefficients[, co])
      s <- unname(se[, co])
      df <- as.numeric(fit$df.residual)
      t <- b / s
      p <- 2 * stats::pt(-abs(t), df)
      q <- stats::qt(0.975, df)
      data.frame(feature_id = rownames(fit$coefficients), contrast = co, logFC = b, CI.L = b - q * s, CI.R = b + q * s,
                 AveExpr = unname(fit$Amean), t = t, P.Value = p, adj.P.Val = stats::p.adjust(p, "BH"),
                 stdev_unscaled = unname(fit$stdev.unscaled[, co]), df_residual = df, stringsAsFactors = FALSE)
    }))
    return(list(res = res, cor = cor))
  }
  fit <- limma::eBayes(fit, trend = params$trend, robust = params$robust)
  res <- do.call(rbind, lapply(mf$labels, function(co) {
    t <- limma::topTable(fit, coef = co, number = Inf, sort.by = "none", confint = TRUE)
    data.frame(feature_id = rownames(t), contrast = co, logFC = t$logFC, CI.L = t$CI.L, CI.R = t$CI.R,
               AveExpr = t$AveExpr, t = t$t, P.Value = t$P.Value, adj.P.Val = t$adj.P.Val,
               stdev_unscaled = unname(fit$stdev.unscaled[, co]), df_residual = as.numeric(fit$df.residual),
               stringsAsFactors = FALSE)
  }))
  list(res = res, cor = cor)
}

# M11-2: la X del modelo (una fila por muestra que entra) y los vectores de contraste (una fila por columna de X y una
# columna por contraste, con su etiqueta). Resultados del paso `design_matrix` y `contrast_vectors`.
oa_design_tables <- function(mf) {
  dm <- data.frame(sample_id = mf$ids, unclass(mf$design), check.names = FALSE, stringsAsFactors = FALSE)
  attr(dm, "assign") <- NULL
  attr(dm, "contrasts") <- NULL
  rownames(dm) <- NULL
  cv <- data.frame(term = rownames(mf$cm), unclass(mf$cm), check.names = FALSE, stringsAsFactors = FALSE)
  rownames(cv) <- NULL
  list(design_matrix = dm, contrast_vectors = cv)
}

