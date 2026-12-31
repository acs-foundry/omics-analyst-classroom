# Analizador aritmetico lineal sin eval/parse/makeContrasts (M16-11).
parse_contrast_vec <- function(expr, levels) {
  s <- trimws(as.character(expr))
  if (!nzchar(s)) stop("Expresi\u00f3n de contraste vac\u00eda.", call. = FALSE)
  toks <- list()
  pos <- 1L
  n <- nchar(s)
  while (pos <= n) {
    rest <- substr(s, pos, n)
    ws <- regexpr("^[ \t\r\n]+", rest)
    if (ws[1] == 1L) {
      pos <- pos + attr(ws, "match.length")
      next
    }
    ch <- substr(s, pos, pos)
    if (ch %in% c("+", "-", "*", "/", "(", ")")) {
      toks[[length(toks) + 1L]] <- list(type = "op", val = ch)
      pos <- pos + 1L
      next
    }
    num <- regexpr("^([0-9]+(\\.[0-9]*)?|\\.[0-9]+)([eE][+-]?[0-9]+)?", rest)
    if (num[1] == 1L) {
      len <- attr(num, "match.length")
      toks[[length(toks) + 1L]] <- list(type = "num", val = as.numeric(substr(rest, 1L, len)))
      pos <- pos + len
      next
    }
    id <- regexpr("^[[:alpha:].][[:alnum:]_.]*", rest)
    if (id[1] == 1L) {
      len <- attr(id, "match.length")
      toks[[length(toks) + 1L]] <- list(type = "id", val = substr(rest, 1L, len))
      pos <- pos + len
      next
    }
    stop("Car\u00e1cter no permitido en contraste: ", ch, call. = FALSE)
  }
  idx <- 1L
  peek <- function() if (idx <= length(toks)) toks[[idx]] else NULL
  take <- function() {
    tk <- peek()
    idx <<- idx + 1L # nolint: undesirable_operator_linter.
    tk
  }
  parse_expr <- NULL
  parse_factor <- function() {
    tk <- peek()
    if (is.null(tk)) stop("Expresi\u00f3n de contraste incompleta.", call. = FALSE)
    if (tk$type == "op" && tk$val %in% c("+", "-")) {
      op <- take()$val
      sub <- parse_factor()
      if (op == "-") sub$vec <- -sub$vec
      return(sub)
    }
    if (tk$type == "op" && tk$val == "(") {
      take()
      sub <- parse_expr()
      cl <- take()
      if (is.null(cl) || cl$type != "op" || cl$val != ")") {
        stop("Falta par\u00e9ntesis de cierre en contraste: ", s, call. = FALSE)
      }
      return(sub)
    }
    if (tk$type == "num") {
      return(list(kind = "scalar", vec = take()$val))
    }
    if (tk$type == "id") {
      nm <- take()$val
      j <- match(nm, levels)
      if (is.na(j)) stop("Grupo desconocido en contraste: ", nm, call. = FALSE)
      v <- numeric(length(levels))
      v[j] <- 1
      return(list(kind = "vec", vec = v))
    }
    stop("Token no v\u00e1lido en contraste: ", s, call. = FALSE)
  }
  parse_term <- function() {
    lhs <- parse_factor()
    repeat {
      tk <- peek()
      if (is.null(tk) || tk$type != "op" || !(tk$val %in% c("*", "/"))) break
      op <- take()$val
      rhs <- parse_factor()
      if (op == "*") {
        if (lhs$kind == "vec" && rhs$kind == "vec") {
          stop("Producto no lineal en contraste: ", s, call. = FALSE)
        }
        kind <- if (lhs$kind == "vec" || rhs$kind == "vec") "vec" else "scalar"
        lhs <- list(kind = kind, vec = lhs$vec * rhs$vec)
      } else {
        if (rhs$kind != "scalar" || rhs$vec == 0) {
          stop("Divisi\u00f3n no v\u00e1lida en contraste: ", s, call. = FALSE)
        }
        lhs <- list(kind = lhs$kind, vec = lhs$vec / rhs$vec)
      }
    }
    lhs
  }
  parse_expr <- function() {
    lhs <- parse_term()
    repeat {
      tk <- peek()
      if (is.null(tk) || tk$type != "op" || !(tk$val %in% c("+", "-"))) break
      op <- take()$val
      rhs <- parse_term()
      if (lhs$kind != rhs$kind) {
        stop("Suma o resta no lineal en contraste: ", s, call. = FALSE)
      }
      lhs <- list(kind = lhs$kind, vec = if (op == "+") lhs$vec + rhs$vec else lhs$vec - rhs$vec)
    }
    lhs
  }
  out <- parse_expr()
  if (idx <= length(toks)) stop("Sobran elementos en contraste: ", s, call. = FALSE)
  if (out$kind != "vec") stop("El contraste debe referenciar al menos un grupo: ", s, call. = FALSE)
  out$vec
}

run <- function(ds, params, ctx) {
  b <- oa_get_block(ds, params$block)
  oa_guard_microbiome_de(b)
  if (oa_is_raw_counts(b)) {
    stop("limma no se aplica a conteos crudos: usa voom, DESeq2 o edgeR (regla 15).", call. = FALSE)
  }
  if (!oa_is_log(b$prior_state)) stop("limma necesita escala log: añade transform_log2 antes.", call. = FALSE)
  ds_fit <- oa_drop_groups(ds, params$block, unlist(params$exclude_groups), params$group_column)
  b <- ds_fit$blocks[[params$block]]
  g <- factor(oa_sample_groups(ds_fit, params$block, params$group_column))
  if (any(make.names(levels(g)) != levels(g))) {
    stop("Los nombres de grupo deben ser sintácticos (letras, números, _ y .): ",
         paste(levels(g), collapse = ", "), call. = FALSE)
  }
  design <- stats::model.matrix(~ 0 + g)
  colnames(design) <- levels(g)
  parts <- strsplit(unlist(params$contrasts), "=", fixed = TRUE)
  if (any(vapply(parts, length, integer(1)) > 2L)) {
    stop("Expresi\u00f3n de contraste no v\u00e1lida.", call. = FALSE)
  }
  exprs <- vapply(parts, function(p) trimws(p[[length(p)]]), "")
  labels <- vapply(seq_along(parts), function(i) {
    if (length(parts[[i]]) > 1L) trimws(parts[[i]][[1]]) else gsub("[^A-Za-z0-9]+", "_", exprs[[i]])
  }, "")
  cm <- vapply(exprs, parse_contrast_vec, numeric(ncol(design)), levels = colnames(design))
  if (!is.matrix(cm)) cm <- matrix(cm, nrow = ncol(design), ncol = length(exprs))
  dimnames(cm) <- list(Levels = colnames(design), Contrasts = labels)
  fit0 <- suppressWarnings(limma::lmFit(b$assay, design)) # el aviso de coeficientes NA se sustituye por el nuestro
  ok <- rowSums(is.na(fit0$coefficients)) == 0 & fit0$df.residual > 0
  if (!any(ok)) stop("Ninguna feature tiene datos suficientes en todos los grupos para limma.", call. = FALSE)
  if (any(!ok)) {
    ctx$warn(sprintf("%d features sin datos suficientes en alg\u00fan grupo no entran en limma (usa Missing value o el filtro de faltantes).", sum(!ok)))
    fit0 <- limma::lmFit(b$assay[ok, , drop = FALSE], design)
  }
  fit <- limma::eBayes(limma::contrasts.fit(fit0, cm), trend = params$trend, robust = params$robust)
  res <- do.call(rbind, lapply(labels, function(co) {
    t <- limma::topTable(fit, coef = co, number = Inf, sort.by = "none", confint = TRUE)
    data.frame(feature_id = rownames(t), contrast = co, logFC = t$logFC, CI.L = t$CI.L, CI.R = t$CI.R,
               AveExpr = t$AveExpr, t = t$t, P.Value = t$P.Value, adj.P.Val = t$adj.P.Val,
               stringsAsFactors = FALSE)
  }))
  list(ds = ds, results = list(de = res))
}
