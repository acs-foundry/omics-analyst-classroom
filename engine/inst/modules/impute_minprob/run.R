run <- function(ds, params, ctx) {
  b <- oa_get_block(ds, params$block)
  if (!oa_is_log(b$prior_state)) stop("MinProb necesita escala log: añade transform_log2 antes.", call. = FALSE)
  m <- b$assay
  sds <- apply(m, 1, stats::sd, na.rm = TRUE)
  sigma <- stats::median(sds, na.rm = TRUE) * params$tune_sigma
  n_imp <- integer(ncol(m))
  for (j in seq_len(ncol(m))) {
    miss <- is.na(m[, j])
    if (!any(miss)) next
    mu <- stats::quantile(m[, j], params$q, na.rm = TRUE, names = FALSE)
    m[miss, j] <- stats::rnorm(sum(miss), mean = mu, sd = sigma)
    n_imp[j] <- sum(miss)
  }
  b$assay <- m
  ds$blocks[[params$block]] <- b
  list(ds = ds, results = list(imputed = data.frame(sample_id = colnames(m), n_imputed = n_imp)))
}
