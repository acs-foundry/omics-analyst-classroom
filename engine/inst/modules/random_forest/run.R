run <- function(ds, params, ctx) {
  d <- oa_complete_matrix(ds, params$block, ctx, unlist(params$exclude_groups))
  y <- factor(d$group)
  if (nlevels(y) < 2) stop("Hacen falta al menos dos grupos.", call. = FALSE)
  x <- d$x
  colnames(x) <- make.names(colnames(x), unique = TRUE)
  mtry <- if (params$mtry > 0) min(params$mtry, ncol(x)) else max(1, floor(sqrt(ncol(x))))
  fit <- randomForest::randomForest(x, y, ntree = params$ntree, mtry = mtry, importance = TRUE)
  imp <- randomForest::importance(fit, type = 1)
  importance <- data.frame(feature_id = colnames(d$x), MeanDecreaseAccuracy = unname(imp[, 1]),
                           oa_group_means(d$x, d$group), check.names = FALSE)
  cm <- table(observed = y, predicted = fit$predicted)
  confusion <- as.data.frame(cm, responseName = "n", stringsAsFactors = FALSE)
  er <- fit$err.rate
  oob <- do.call(rbind, lapply(colnames(er), function(cl) data.frame(trees = seq_len(nrow(er)), class = cl, error = er[, cl])))
  summary <- data.frame(oob_error = unname(er[nrow(er), "OOB"]), n_samples = nrow(x), n_features = ncol(x))
  list(ds = ds, results = list(importance = importance, confusion = confusion, oob = oob, summary = summary))
}
