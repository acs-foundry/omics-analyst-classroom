run <- function(ds, params, ctx) {
  ds2 <- oa_drop_groups(ds, params$block, unlist(params$exclude_groups))
  m <- ds2$blocks[[params$block]]$assay
  if (nzchar(params$feature)) {
    if (!params$feature %in% rownames(m)) stop("No existe la feature ", params$feature, call. = FALSE)
    target <- m[params$feature, ]
    m <- m[rownames(m) != params$feature, , drop = FALSE]
  } else {
    g <- oa_sample_groups(ds2, params$block)
    lv <- unique(g)
    if (nzchar(params$pattern)) {
      kv <- strsplit(strsplit(params$pattern, ",", fixed = TRUE)[[1]], ":", fixed = TRUE)
      val <- stats::setNames(as.numeric(vapply(kv, `[`, "", 2)), trimws(vapply(kv, `[`, "", 1)))
      if (anyNA(val) || !all(lv %in% names(val))) stop("El patrón debe dar un número a cada grupo: ",
                                                       paste(lv, collapse = ", "), call. = FALSE)
    } else {
      val <- stats::setNames(seq_along(lv), lv)
    }
    target <- unname(val[g])
  }
  one <- function(v) {
    r <- suppressWarnings(tryCatch(stats::cor.test(v, target, method = params$method, exact = FALSE),
                                   error = function(e) NULL))
    if (is.null(r)) c(NA_real_, NA_real_) else c(unname(r$estimate), r$p.value)
  }
  res <- t(apply(m, 1, one))
  out <- data.frame(feature_id = rownames(m), r = res[, 1], p.value = res[, 2], fdr = stats::p.adjust(res[, 2], "BH"))
  list(ds = ds, results = list(pattern = out))
}
