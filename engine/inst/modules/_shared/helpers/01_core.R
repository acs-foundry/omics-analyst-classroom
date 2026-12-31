# Utilidades compartidas por los módulos. Se cargan antes de cada run.R y se copian en commands.R.
oa_get_block <- function(ds, name) {
  b <- ds$blocks[[name]]
  if (is.null(b)) stop("No existe el bloque: ", name, call. = FALSE)
  b
}

oa_sample_groups <- function(ds, block, column = "group") {
  ids <- colnames(ds$blocks[[block]]$assay)
  if (is.null(ds$design) || is.null(ds$design[[column]])) {
    stop("El diseño no tiene la columna '", column, "': asigna el rol design:", column, call. = FALSE)
  }
  g <- ds$design[[column]][match(ids, ds$design$sample_id)]
  g[is.na(g)] <- ""
  if (all(!nzchar(g))) stop("Ninguna muestra tiene valor en '", column, "'.", call. = FALSE)
  g # "" = muestra sin etiqueta (solo la usa el ROC Tester); oa_drop_groups la quita siempre
}

oa_is_log <- function(state) state %in% c("log", "normalized_log")

oa_is_raw_counts <- function(b) {
  v <- b$assay[!is.na(b$assay)]
  b$layer %in% c("transcriptomica", "microbioma") && identical(b$prior_state, "raw") &&
    all(v >= 0) && all(v == round(v))
}

# Quita del bloque (y del diseño y la clínica) las muestras de los grupos indicados (por defecto, QC y BLANK).
oa_drop_groups <- function(ds, block, groups = c("QC", "BLANK"), column = "group") {
  if (is.null(ds$design) || is.null(ds$design[[column]])) return(ds)
  ids <- colnames(ds$blocks[[block]]$assay)
  g <- ds$design[[column]][match(ids, ds$design$sample_id)]
  keep <- !(g %in% groups) & !is.na(g) & nzchar(g) # las muestras sin etiqueta nunca entran
  ds$blocks[[block]]$assay <- ds$blocks[[block]]$assay[, keep, drop = FALSE]
  ds$blocks[[block]]$samples <- ds$blocks[[block]]$samples[keep, , drop = FALSE]
  ds$blocks[[block]] <- oa_sync_counts(ds$blocks[[block]])
  ds
}

# Matriz y grupos de una comparación entre dos grupos (sin QC/BLANK).
oa_two_groups <- function(ds, block, a, b, column = "group") {
  if (identical(a, b)) stop("Elige dos grupos distintos.", call. = FALSE)
  oa_guard_microbiome_de(ds$blocks[[block]])
  ds <- oa_drop_groups(ds, block, character(0), column)
  m <- ds$blocks[[block]]$assay
  g <- oa_sample_groups(ds, block, column)
  for (x in c(a, b)) if (!x %in% g) stop("No hay muestras del grupo ", x, call. = FALSE)
  list(m = m, a = which(g == a), b = which(g == b))
}

oa_log_base <- function(b) if (is.null(b$log_base)) 2 else b$log_base

# Matriz muestras × features sin faltantes para métodos multivariantes (quita features con NA y avisa).
oa_complete_matrix <- function(ds, block, ctx, exclude = c("BLANK"), column = "group") {
  ds2 <- oa_drop_groups(ds, block, exclude, column)
  m <- ds2$blocks[[block]]$assay
  ok <- stats::complete.cases(m)
  if (!all(ok)) ctx$warn(sprintf("%d features con faltantes no entran en el análisis multivariante (usa Missing value).", sum(!ok)))
  if (sum(ok) < 2) stop("Quedan menos de 2 features completas.", call. = FALSE)
  m <- m[ok, , drop = FALSE]
  list(x = t(m), group = oa_sample_groups(ds2, block, column))
}

# Medias por grupo de cada feature (para la tira de calor de VIP e importancia).
oa_group_means <- function(x, group) {
  mm <- vapply(unique(group), function(g) colMeans(x[group == g, , drop = FALSE]), numeric(ncol(x)))
  mm <- matrix(mm, ncol = length(unique(group)), dimnames = list(colnames(x), paste0("mean_", unique(group))))
  as.data.frame(mm, check.names = FALSE)
}

