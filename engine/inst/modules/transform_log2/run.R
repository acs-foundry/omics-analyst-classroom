run <- function(ds, params, ctx) {
  b <- oa_get_block(ds, params$block)
  if (oa_is_log(b$prior_state)) stop("El bloque ", params$block, " ya está en escala log.", call. = FALSE)
  m <- b$assay
  m[!is.na(m) & m <= 0] <- NA
  b$assay <- log2(m)
  b$log_base <- 2
  b$prior_state <- if (identical(b$prior_state, "normalized")) "normalized_log" else "log"
  ds$blocks[[params$block]] <- b
  list(ds = ds, results = list())
}
