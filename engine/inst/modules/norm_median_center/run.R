run <- function(ds, params, ctx) {
  b <- oa_get_block(ds, params$block)
  if (!oa_is_log(b$prior_state)) stop("El centrado de medianas necesita escala log: añade transform_log2 antes.",
                                      call. = FALSE)
  if (identical(b$prior_state, "normalized_log") && !isTRUE(params$force)) {
    stop("El bloque ya viene normalized (regla 9): usa force: true si quieres renormalizarlo.", call. = FALSE)
  }
  rows <- if (params$reference == "complete") stats::complete.cases(b$assay) else rep(TRUE, nrow(b$assay))
  if (sum(rows) < 10) stop("Menos de 10 features completas para calcular las medianas.", call. = FALSE)
  med <- apply(b$assay[rows, , drop = FALSE], 2, stats::median, na.rm = TRUE)
  f <- med - mean(med)
  b$assay <- sweep(b$assay, 2, f, "-")
  ds$blocks[[params$block]] <- b
  list(ds = ds, results = list(factors = data.frame(sample_id = names(f), factor = unname(f))))
}
