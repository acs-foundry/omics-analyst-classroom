# AUC por Mann-Whitney (dos clases): probabilidad de que un positivo puntúe más que un negativo.
oa_auc <- function(score, positive) {
  r <- rank(score)
  n1 <- sum(positive)
  n0 <- sum(!positive)
  if (!n1 || !n0) return(NA_real_)
  (sum(r[positive]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

# Validación cruzada repetida y estratificada para clasificadores. Dentro de cada pliegue, y solo con las muestras de
# entrenamiento: autoescalado y (opcional) selección de las top_k features por estadístico F. Nada se aprende con las
# muestras de prueba (regla 16).
oa_cv_classifier <- function(ds, params, ctx, fit_predict) {
  d <- oa_complete_matrix(ds, params$block, ctx, unlist(params$exclude_groups))
  y <- factor(d$group)
  if (nlevels(y) < 2) stop("Hacen falta al menos dos grupos.", call. = FALSE)
  k <- min(params$folds, min(table(y)))
  if (k < 2) stop("Cada grupo necesita al menos 2 muestras para la validaci\u00f3n cruzada.", call. = FALSE)
  preds <- list()
  weights <- list()
  for (r in seq_len(params$repeats)) {
    fold <- integer(length(y))
    for (lv in levels(y)) {
      idx <- which(y == lv)
      fold[idx] <- sample(rep(seq_len(k), length.out = length(idx)))
    }
    for (f in seq_len(k)) {
      tr <- fold != f
      xtr <- d$x[tr, , drop = FALSE]
      xte <- d$x[!tr, , drop = FALSE]
      mu <- colMeans(xtr)
      s <- apply(xtr, 2, stats::sd)
      s[!is.finite(s) | s == 0] <- 1
      xtr <- sweep(sweep(xtr, 2, mu, "-"), 2, s, "/")
      xte <- sweep(sweep(xte, 2, mu, "-"), 2, s, "/")
      if (params$top_k > 0 && params$top_k < ncol(xtr)) {
        fstat <- apply(xtr, 2, function(v) {
          a <- tryCatch(stats::anova(stats::lm(v ~ y[tr]))[["F value"]][1], error = function(e) 0)
          if (is.finite(a)) a else 0
        })
        keep <- order(-fstat)[seq_len(params$top_k)]
        xtr <- xtr[, keep, drop = FALSE]
        xte <- xte[, keep, drop = FALSE]
      }
      out <- fit_predict(xtr, droplevels(y[tr]), xte)
      prob <- out$prob
      pred <- colnames(prob)[max.col(prob, ties.method = "first")]
      score <- if (nlevels(y) == 2) prob[, levels(y)[2]] else apply(prob, 1, max)
      preds[[length(preds) + 1L]] <- data.frame(sample_id = rownames(d$x)[!tr], observed = as.character(y[!tr]),
                                                predicted = pred, score = unname(score), `repeat` = r,
                                                check.names = FALSE)
      weights[[length(weights) + 1L]] <- out$weight
    }
  }
  pr <- do.call(rbind, preds)
  acc <- mean(pr$observed == pr$predicted)
  auc <- if (nlevels(y) == 2) oa_auc(pr$score, pr$observed == levels(y)[2]) else NA_real_
  w <- vapply(colnames(d$x), function(f) mean(vapply(weights, function(v) if (f %in% names(v)) v[[f]] else 0, 0)), 0)
  importance <- data.frame(feature_id = colnames(d$x), importance = unname(w), oa_group_means(d$x, d$group),
                           check.names = FALSE)
  list(ds = ds, results = list(importance = importance, predictions = pr,
                               summary = data.frame(accuracy = acc, auc = auc, folds = k, repeats = params$repeats)))
}

# Datos de dos grupos para biomarcadores: matriz muestras x features completa, respuesta 0/1 (1 = grupo B).
oa_binary_data <- function(ds, block, a, b, ctx, column = "group") {
  d <- oa_complete_matrix(ds, block, ctx, character(0), column)
  keep <- d$group %in% c(a, b)
  if (sum(d$group == a) < 3 || sum(d$group == b) < 3) stop("Cada grupo necesita al menos 3 muestras.", call. = FALSE)
  list(x = d$x[keep, , drop = FALSE], y = as.integer(d$group[keep] == b), group = d$group[keep])
}

# Ajusta y predice un clasificador binario (probabilidad de clase 1). Autoescalado con las muestras de entrenamiento.
oa_binary_fit_predict <- function(xtr, ytr, xte, classifier) {
  mu <- colMeans(xtr)
  s <- apply(xtr, 2, stats::sd)
  s[!is.finite(s) | s == 0] <- 1
  xtr <- sweep(sweep(xtr, 2, mu, "-"), 2, s, "/")
  xte <- sweep(sweep(xte, 2, mu, "-"), 2, s, "/")
  yf <- factor(ytr, levels = c(0, 1))
  switch(classifier,
    logistic = {
      df <- data.frame(y = ytr, xtr, check.names = FALSE)
      fit <- suppressWarnings(stats::glm(y ~ ., data = df, family = stats::binomial()))
      unname(suppressWarnings(stats::predict(fit, newdata = data.frame(xte, check.names = FALSE), type = "response")))
    },
    rf = {
      colnames(xtr) <- colnames(xte) <- make.names(colnames(xtr), unique = TRUE)
      fit <- randomForest::randomForest(xtr, yf, ntree = 300)
      unname(stats::predict(fit, xte, type = "prob")[, "1"])
    },
    svm = {
      fit <- e1071::svm(xtr, yf, kernel = "linear", scale = FALSE, probability = TRUE)
      unname(attr(stats::predict(fit, xte, probability = TRUE), "probabilities")[, "1"])
    },
    plsda = {
      fit <- suppressMessages(suppressWarnings(ropls::opls(xtr, yf, predI = min(2, ncol(xtr)), crossvalI = min(7, nrow(xtr)),
                                                           permI = 0, fig.pdfC = "none", info.txtC = "none",
                                                           scaleC = "none")))
      sc <- ropls::predict(fit, newdata = xte, type = "numeric")
      p <- if (is.matrix(sc)) sc[, ncol(sc)] else as.numeric(sc)
      pmin(pmax(p, 0), 1)
    }
  )
}

# Ranking de features con solo las muestras de entrenamiento (t-test de Welch).
oa_rank_features <- function(x, y) {
  p <- apply(x, 2, function(v) tryCatch(stats::t.test(v[y == 1], v[y == 0])$p.value, error = function(e) 1))
  order(p)
}

# Curva ROC media sobre una rejilla de FPR (para promediar curvas de validación cruzada).
oa_roc_on_grid <- function(score, y, grid = seq(0, 1, by = 0.02)) {
  r <- pROC::roc(y, score, levels = c(0, 1), direction = "<", quiet = TRUE)
  fpr <- 1 - r$specificities
  tpr <- r$sensitivities
  o <- order(fpr, tpr)
  stats::approx(fpr[o], tpr[o], xout = grid, ties = max, rule = 2)$y
}

