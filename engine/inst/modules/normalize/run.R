run <- function(ds, params, ctx) {
  b <- oa_get_block(ds, params$block)
  m <- b$assay
  before <- m
  f <- stats::setNames(rep(1, ncol(m)), colnames(m))
  if (!params$sample_norm %in% c("none", "median_log")) {
    if (identical(b$prior_state, "normalized") && !isTRUE(params$force)) {
      stop("El bloque ya viene normalized (regla 9): usa force: true para normalizarlo otra vez.", call. = FALSE)
    }
    if (oa_is_log(b$prior_state)) stop("La normalización por muestra se hace en escala lineal.", call. = FALSE)
    rows <- if (params$reference == "complete") stats::complete.cases(m) else rep(TRUE, nrow(m))
    need <- function(x, what) if (!nzchar(x)) stop("Indica ", what, ".", call. = FALSE)
    pqn_factor <- function(ref) apply(m[rows, , drop = FALSE] / ref[rows], 2, stats::median, na.rm = TRUE)
    if (params$sample_norm == "quantile") {
      q <- preprocessCore::normalize.quantiles(m, keep.names = TRUE)
      f <- stats::setNames(colSums(m, na.rm = TRUE) / colSums(q, na.rm = TRUE), colnames(m))
      m <- q
    } else {
      f <- switch(params$sample_norm,
        sum = colSums(m[rows, , drop = FALSE], na.rm = TRUE),
        median = apply(m[rows, , drop = FALSE], 2, stats::median, na.rm = TRUE),
        ref_sample = {
          need(params$ref_sample, "la muestra de referencia")
          if (!params$ref_sample %in% colnames(m)) stop("No existe la muestra ", params$ref_sample, call. = FALSE)
          pqn_factor(m[, params$ref_sample])
        },
        pqn = pqn_factor(apply(m, 1, stats::median, na.rm = TRUE)),
        pqn_group = {
          need(params$ref_group, "el grupo de referencia")
          g <- ds$design$group[match(colnames(m), ds$design$sample_id)]
          if (!any(g == params$ref_group, na.rm = TRUE)) stop("No hay muestras del grupo ", params$ref_group, call. = FALSE)
          pqn_factor(apply(m[, which(g == params$ref_group), drop = FALSE], 1, stats::median, na.rm = TRUE))
        },
        ref_feature = {
          need(params$ref_feature, "la feature de referencia")
          if (!params$ref_feature %in% rownames(m)) stop("No existe la feature ", params$ref_feature, call. = FALSE)
          m[params$ref_feature, ]
        }
      )
      if (any(!is.finite(f) | f <= 0)) stop("Hay factores de normalización no positivos o faltantes.", call. = FALSE)
      if (params$sample_norm %in% c("sum", "median")) f <- f / mean(f)
      m <- sweep(m, 2, f, "/")
    }
  }
  if (params$transform != "none") {
    if (oa_is_log(b$prior_state)) stop("El bloque ", params$block, " ya está en escala log.", call. = FALSE)
    if (params$transform %in% c("log2", "log10")) {
      m[!is.na(m) & m <= 0] <- NA
      m <- if (params$transform == "log2") log2(m) else log10(m)
      b$log_base <- if (params$transform == "log2") 2 else 10
      b$prior_state <- if (identical(b$prior_state, "normalized")) "normalized_log" else "log"
    } else {
      m <- if (params$transform == "sqrt") sqrt(pmax(m, 0)) else sign(m) * abs(m)^(1 / 3)
    }
  }
  if (params$sample_norm == "median_log") {
    # Centrado de medianas en escala log: factor = mediana de cada muestra (features completas) - media de factores.
    if (!oa_is_log(b$prior_state)) stop("median_log necesita escala log (elige una transformaci\u00f3n log).", call. = FALSE)
    if (identical(b$prior_state, "normalized_log") && !isTRUE(params$force)) {
      stop("El bloque ya viene normalized (regla 9): usa force: true para normalizarlo otra vez.", call. = FALSE)
    }
    rows <- if (params$reference == "complete") stats::complete.cases(m) else rep(TRUE, nrow(m))
    if (sum(rows) < 10) stop("Menos de 10 features completas para calcular las medianas.", call. = FALSE)
    med <- apply(m[rows, , drop = FALSE], 2, stats::median, na.rm = TRUE)
    f <- med - mean(med)
    m <- sweep(m, 2, f, "-")
  }
  if (params$scaling != "none") {
    mu <- rowMeans(m, na.rm = TRUE)
    s <- apply(m, 1, stats::sd, na.rm = TRUE)
    rng <- apply(m, 1, function(v) diff(range(v, na.rm = TRUE)))
    m <- switch(params$scaling,
      mean_center = m - mu,
      auto = (m - mu) / s,
      pareto = (m - mu) / sqrt(s),
      range = (m - mu) / rng
    )
  }
  b$assay <- m
  ds$blocks[[params$block]] <- b
  boxes <- function(x, stage) {
    q <- t(apply(x, 2, stats::quantile, probs = c(0, 0.25, 0.5, 0.75, 1), na.rm = TRUE))
    data.frame(sample_id = colnames(x), stage = stage, q0 = q[, 1], q25 = q[, 2], q50 = q[, 3], q75 = q[, 4],
               q100 = q[, 5])
  }
  dens <- function(x, stage) {
    v <- x[is.finite(x)]
    d <- stats::density(v, n = 128)
    data.frame(stage = stage, x = d$x, y = d$y)
  }
  learned <- c(if (params$sample_norm %in% c("pqn", "pqn_group", "quantile")) params$sample_norm,
               if (params$scaling != "none") paste("escalado", params$scaling))
  if (length(learned)) ds$blocks[[params$block]] <- oa_note_learned(ds$blocks[[params$block]], learned)
  list(ds = ds, results = list(
    factors = data.frame(sample_id = names(f), factor = unname(f)),
    sample_boxes = rbind(boxes(before, "before"), boxes(m, "after")),
    density = rbind(dens(before, "before"), dens(m, "after"))
  ))
}
