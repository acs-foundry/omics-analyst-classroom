#' Datos sintéticos de proteómica con efectos conocidos
#'
#' Cuatro grupos (WT, Ob, TrtA, TrtB) de `n_per_group` muestras y `n_features` proteínas en escala lineal. Las
#' primeras `n_effect` proteínas tienen un efecto conocido en Ob frente a WT (log2FC de ±1 a ±2). Los faltantes son
#' MNAR: la probabilidad de perder un valor crece al bajar la intensidad.
#'
#' @param seed Semilla.
#' @param n_per_group Muestras por grupo.
#' @param n_features Número de proteínas.
#' @param n_effect Número de proteínas con efecto en Ob frente a WT.
#' @return Lista con `assay` (matriz features x muestras), `samples` y `features` (con `true_effect` y `base_log2`).
#' @export
oa_synthetic_proteomics <- function(seed = 20261126L, n_per_group = 4L, n_features = 500L, n_effect = 50L) {
  with_seed(seed, {
    groups <- c("WT", "Ob", "TrtA", "TrtB")
    samples <- data.frame(
      sample_id = sprintf("S%02d", seq_len(4L * n_per_group)),
      group = rep(groups, each = n_per_group),
      stringsAsFactors = FALSE
    )
    feature_id <- sprintf("P%05d", seq_len(n_features))
    base_log2 <- stats::rnorm(n_features, mean = 22, sd = 2.5)
    effect <- numeric(n_features)
    effect[seq_len(n_effect)] <- sample(c(-1, 1), n_effect, replace = TRUE) * stats::runif(n_effect, 1, 2)
    log2m <- matrix(base_log2, n_features, nrow(samples)) +
      matrix(stats::rnorm(n_features * nrow(samples), sd = 0.35), n_features)
    is_ob <- samples$group == "Ob"
    log2m[, is_ob] <- log2m[, is_ob] + effect
    sample_shift <- stats::rnorm(nrow(samples), sd = 0.2) # factor de carga por muestra
    log2m <- sweep(log2m, 2, sample_shift, "+")
    p_missing <- stats::plogis((18.5 - log2m) * 1.5) # MNAR por intensidad
    log2m[stats::runif(length(log2m)) < p_missing] <- NA
    assay <- 2^log2m
    dimnames(assay) <- list(feature_id, samples$sample_id)
    features <- data.frame(feature_id = feature_id, base_log2 = base_log2, true_effect = effect,
                           n_peptides = stats::rpois(n_features, 6) + 1L, stringsAsFactors = FALSE)
    list(assay = assay, samples = samples, features = features)
  })
}

#' Datos sintéticos de metabolómica con QC pooled y deriva
#'
#' Tres grupos (A, B, C) y muestras QC pooled intercaladas cada 5 inyecciones, con deriva de intensidad según el
#' orden de inyección y dos lotes.
#'
#' @inheritParams oa_synthetic_proteomics
#' @param n_qc Número de muestras QC.
#' @return Lista con `assay`, `samples` (con `injection_order` y `batch`) y `features`.
#' @export
oa_synthetic_metabolomics <- function(seed = 20261126L, n_per_group = 6L, n_features = 200L, n_effect = 20L,
                                      n_qc = 5L) {
  with_seed(seed, {
    bio <- rep(c("A", "B", "C"), each = n_per_group)
    order_bio <- sample(bio)
    groups <- character(0)
    k <- 0L
    for (g in order_bio) {
      if (k %% 5L == 0L && sum(groups == "QC") < n_qc) groups <- c(groups, "QC")
      groups <- c(groups, g)
      k <- k + 1L
    }
    while (sum(groups == "QC") < n_qc) groups <- c(groups, "QC")
    n <- length(groups)
    samples <- data.frame(
      sample_id = sprintf("M%02d", seq_len(n)), group = groups, injection_order = seq_len(n),
      batch = ifelse(seq_len(n) <= ceiling(n / 2), "B1", "B2"), stringsAsFactors = FALSE
    )
    feature_id <- sprintf("met%04d", seq_len(n_features))
    base <- stats::rnorm(n_features, 16, 2)
    effect <- numeric(n_features)
    effect[seq_len(n_effect)] <- sample(c(-1, 1), n_effect, replace = TRUE) * stats::runif(n_effect, 0.8, 1.5)
    bio_sd <- ifelse(groups == "QC", 0.05, 0.4)
    log2m <- matrix(base, n_features, n) + sweep(matrix(stats::rnorm(n_features * n), n_features), 2, bio_sd, "*")
    log2m[, groups == "B"] <- log2m[, groups == "B"] + effect
    drift <- -0.004 * samples$injection_order
    log2m <- sweep(log2m, 2, drift, "+")
    assay <- 2^log2m
    dimnames(assay) <- list(feature_id, samples$sample_id)
    features <- data.frame(feature_id = feature_id, base_log2 = base, true_effect = effect, stringsAsFactors = FALSE)
    list(assay = assay, samples = samples, features = features)
  })
}

#' Bloque clínico sintético
#'
#' @param samples Tabla de muestras con `sample_id` y `group`.
#' @inheritParams oa_synthetic_proteomics
#' @return data.frame con `sample_id`, `age`, `sex` y `glucose` (mayor en el grupo Ob si existe).
#' @export
oa_synthetic_clinical <- function(samples, seed = 20261126L) {
  with_seed(seed, {
    n <- nrow(samples)
    sex <- rep(c("F", "M"), length.out = n)
    glucose <- stats::rnorm(n, 110, 12) + ifelse(samples$group == "Ob", 60, 0)
    data.frame(sample_id = samples$sample_id, age = round(stats::rnorm(n, 12, 2), 1), sex = sex,
               glucose = round(glucose, 1), stringsAsFactors = FALSE)
  })
}

#' Tabla mixta (clínica + ómica) con muestras en filas
#'
#' @param omics Resultado de `oa_synthetic_proteomics()` u `oa_synthetic_metabolomics()`.
#' @param clinical Resultado de `oa_synthetic_clinical()`.
#' @return data.frame: `sample_id`, `group`, columnas clínicas y una columna por feature.
#' @export
oa_synthetic_mixed_table <- function(omics, clinical) {
  stopifnot(identical(omics$samples$sample_id, clinical$sample_id))
  om <- as.data.frame(t(omics$assay), check.names = FALSE)
  cbind(omics$samples[, c("sample_id", "group")], clinical[, setdiff(names(clinical), "sample_id")], om,
        row.names = NULL)
}

#' Escribe los ficheros de ejemplo sintéticos en un directorio
#'
#' @param dir Directorio de salida.
#' @inheritParams oa_synthetic_proteomics
#' @return Rutas escritas (invisible).
#' @export
oa_write_synthetic_fixtures <- function(dir, seed = 20261126L) {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  p <- oa_synthetic_proteomics(seed = seed)
  m <- oa_synthetic_metabolomics(seed = seed)
  cl <- oa_synthetic_clinical(p$samples, seed = seed)
  out <- c(
    proteomics = file.path(dir, "proteomics_features_in_rows.csv"),
    proteomics_truth = file.path(dir, "proteomics_truth.csv"),
    metabolomics = file.path(dir, "metabolomics_samples_in_rows.csv"),
    mixed = file.path(dir, "mixed_clinical_proteomics.csv"),
    metaboanalyst = file.path(dir, "metaboanalyst_rows.csv"),
    counts = file.path(dir, "counts_rnaseq.csv"),
    counts_design = file.path(dir, "counts_design.csv"),
    microbiome = file.path(dir, "microbiome_otu.tsv"),
    microbiome_design = file.path(dir, "microbiome_design.csv")
  )
  prot <- data.frame(feature_id = rownames(p$assay), p$assay, check.names = FALSE)
  utils::write.csv(prot, out[["proteomics"]], row.names = FALSE, na = "")
  utils::write.csv(p$features, out[["proteomics_truth"]], row.names = FALSE)
  met <- cbind(m$samples, as.data.frame(t(m$assay), check.names = FALSE))
  utils::write.csv(met, out[["metabolomics"]], row.names = FALSE)
  utils::write.csv(oa_synthetic_mixed_table(p, cl), out[["mixed"]], row.names = FALSE, na = "")
  ma <- data.frame(Sample = m$samples$sample_id, Label = m$samples$group, t(m$assay), check.names = FALSE)
  utils::write.csv(ma, out[["metaboanalyst"]], row.names = FALSE)
  cs <- oa_synthetic_counts(seed = seed, n_genes = 600L, n_effect = 40L)
  utils::write.csv(data.frame(gene = rownames(cs$counts), cs$counts, check.names = FALSE), out[["counts"]],
                   row.names = FALSE)
  utils::write.csv(cs$samples, out[["counts_design"]], row.names = FALSE)
  mb <- oa_synthetic_microbiome(seed = seed)
  otu <- data.frame(`#OTU ID` = rownames(mb$counts), mb$counts, taxonomy = mb$taxonomy, check.names = FALSE)
  utils::write.table(otu, out[["microbiome"]], sep = "\t", quote = FALSE, row.names = FALSE)
  utils::write.csv(mb$samples, out[["microbiome_design"]], row.names = FALSE)
  invisible(out)
}

with_seed <- function(seed, code) {
  old <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv()) else NULL
  on.exit({
    if (is.null(old)) {
      if (exists(".Random.seed", envir = globalenv())) rm(".Random.seed", envir = globalenv())
    } else {
      assign(".Random.seed", old, envir = globalenv())
    }
  })
  set.seed(seed, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
  code
}

#' Conteos sintéticos de RNA-seq (binomial negativa) con genes diferenciales conocidos
#'
#' @inheritParams oa_synthetic_proteomics
#' @param n_genes Número de genes.
#' @return Lista con `counts` (genes x muestras, enteros), `samples` (`sample_id`, `group`) y `truth` (log2FC real).
#' @export
oa_synthetic_counts <- function(seed = 20261126L, n_per_group = 4L, n_genes = 2000L, n_effect = 100L) {
  with_seed(seed, {
    group <- rep(c("Ctl", "Trt"), each = n_per_group)
    mu <- exp(stats::rnorm(n_genes, 4, 1.8))
    lfc <- numeric(n_genes)
    lfc[seq_len(n_effect)] <- sample(c(-1, 1), n_effect, replace = TRUE) * stats::runif(n_effect, 1, 2.5)
    size <- stats::runif(length(group), 0.8, 1.2)
    m <- vapply(seq_along(group), function(j) {
      stats::rnbinom(n_genes, mu = mu * size[j] * 2^(lfc * (group[j] == "Trt")), size = 10)
    }, numeric(n_genes))
    dimnames(m) <- list(sprintf("GENE%05d", seq_len(n_genes)), sprintf("R%02d", seq_along(group)))
    subject <- rep(sprintf("D%d", seq_len(n_per_group)), 2L) # donante emparejado (sin efecto en los conteos)
    list(counts = m, samples = data.frame(sample_id = colnames(m), group = group, subject = subject), truth = lfc)
  })
}

#' Microbioma sintético: conteos de ASV con taxonomía y 10 taxones enriquecidos en Case
#'
#' @param seed Semilla.
#' @param n_per_group Muestras por grupo (Ctrl y Case).
#' @param n_taxa Número de ASV.
#' @return Lista con `counts`, `taxonomy`, `samples` y `truth` (log2 del cambio verdadero).
#' @export
oa_synthetic_microbiome <- function(seed = 20261126L, n_per_group = 6L, n_taxa = 120L) {
  with_seed(seed, {
    group <- rep(c("Ctrl", "Case"), each = n_per_group)
    phyla <- c("Firmicutes", "Bacteroidota", "Proteobacteria", "Actinobacteriota", "Verrucomicrobiota")
    genus_phylum <- sample(phyla, 30, replace = TRUE, prob = c(0.4, 0.3, 0.15, 0.1, 0.05))
    genus <- sample(30, n_taxa, replace = TRUE)
    base <- stats::rlnorm(n_taxa, 0, 1.5)
    lfc <- numeric(n_taxa)
    lfc[order(-base)[seq(3, 30, 3)]] <- 2
    lib <- round(stats::runif(length(group), 5000, 20000))
    m <- vapply(seq_along(group), function(j) {
      p <- base * 2^(lfc * (group[j] == "Case")) * stats::rgamma(n_taxa, 5, 5)
      as.numeric(stats::rmultinom(1, lib[j], p / sum(p)))
    }, numeric(n_taxa))
    ids <- sprintf("ASV%03d", seq_len(n_taxa))
    dimnames(m) <- list(ids, sprintf("M%02d", seq_along(group)))
    tax <- sprintf("d__Bacteria; p__%s; g__Genus%02d", genus_phylum[genus], genus)
    tax[seq(7, n_taxa, 25)] <- "d__Bacteria; p__Firmicutes" # sin género asignado
    list(counts = m, taxonomy = tax, samples = data.frame(sample_id = colnames(m), group = group,
                                                          subject = rep(sprintf("P%02d", seq_len(n_per_group)), 2)),
         truth = stats::setNames(lfc, ids))
  })
}
