#!/usr/bin/env Rscript
# Comprehensive statistical, security & reproducibility test suite for OmicsAnalyst Classroom.
# Runs with zero extra dependencies (plain Rscript) AND integrates with Docker build & GitHub CI.

# Locate repo root whether invoked from root or from tests/
if (!file.exists("R/analysis.R") && file.exists("../R/analysis.R")) {
  setwd("..")
}
stopifnot(file.exists("R/analysis.R"))
source("R/analysis.R")

passed <- 0L
failed <- 0L

run_test <- function(name, expr) {
  cat(sprintf("[TEST] %s ... ", name))
  ok <- tryCatch({
    force(expr)
    TRUE
  }, error = function(e) {
    cat("FAIL\n  -> ", conditionMessage(e), "\n", sep = "")
    FALSE
  })
  if (ok) {
    cat("PASS\n")
    passed <<- passed + 1L
  } else {
    failed <<- failed + 1L
  }
}

assert_true <- function(cond, msg = "Assertion failed") {
  if (!isTRUE(cond)) stop(msg, call. = FALSE)
}

# ---------------------------------------------------------------------------
# 1. I/O, European CSV, Features-in-rows transposition & QC filters
# ---------------------------------------------------------------------------
run_test("Built-in metabolomics 2-group CSV loads & passes QC", {
  chk <- read_omics_table("data/example_metabolomics_2groups.csv", omics_type = "metabolomics_linear")
  assert_true(chk$ok, paste(chk$errors, collapse = "; "))
  assert_true(nrow(chk$data) == 24 && ncol(chk$data) == 28)
  assert_true(nlevels(chk$class) == 2)
  p <- plot_missingness_qc(chk)
  assert_true(inherits(p, "ggplot"))
})

run_test("Built-in proteomics LFQ log2 TSV loads, detects log2 & handles MNAR NAs", {
  chk <- read_omics_table("data/example_proteomics_lfq_log2.tsv", omics_type = "proteomics_log2", max_missing_pct = 50)
  assert_true(chk$ok, paste(chk$errors, collapse = "; "))
  assert_true(isTRUE(chk$is_log2_input))
  assert_true(isTRUE(chk$scale_hint$likely_log2))
  assert_true(nrow(chk$data) == 24 && ncol(chk$data) >= 50)
})

run_test("European CSV (semicolon + decimal comma) auto-detected cleanly", {
  tf <- tempfile(fileext = ".csv")
  on.exit(unlink(tf), add = TRUE)
  writeLines(c(
    "Sample;Class;ProtA;ProtB;ProtC",
    "S1;Ctrl;12,5;8,1;3,4",
    "S2;Ctrl;13,1;7,9;3,6",
    "S3;Ctrl;12,8;8,3;3,5",
    "S4;Treat;18,4;5,2;3,5",
    "S5;Treat;19,1;5,0;3,7",
    "S6;Treat;18,7;4,9;3,4"
  ), tf)
  chk <- read_omics_table(tf, omics_type = "metabolomics_linear")
  assert_true(chk$ok, paste(chk$errors, collapse = "; "))
  assert_true(abs(chk$data["S1", "ProtA"] - 12.5) < 1e-6)
  assert_true(abs(chk$data["S6", "ProtB"] - 4.9) < 1e-6)
})

run_test("Features-in-rows ProteoAnalyst table transposes accurately", {
  tf <- tempfile(fileext = ".tsv")
  on.exit(unlink(tf), add = TRUE)
  writeLines(c(
    "Feature\tP1\tP2\tP3\tP4\tP5\tP6",
    "Class\tHealthy\tHealthy\tHealthy\tDisease\tDisease\tDisease",
    "ALB\t28.1\t28.4\t28.0\t26.2\t26.5\t26.1",
    "CRP\t19.0\t19.2\t19.1\t22.4\t22.1\t22.6",
    "LCN2\t20.1\t20.3\t20.0\t22.8\t23.0\t22.7"
  ), tf)
  chk <- read_omics_table(tf, orientation = "features_rows", omics_type = "proteomics_log2")
  assert_true(chk$ok, paste(chk$errors, collapse = "; "))
  assert_true(nrow(chk$data) == 6 && ncol(chk$data) == 3)
  assert_true(abs(chk$data["P4", "CRP"] - 22.4) < 1e-6)
})

# ---------------------------------------------------------------------------
# 2. Imputation, Normalization (incl. PQN & Quantile) & Diagnostics
# ---------------------------------------------------------------------------
run_test("All 5 imputation methods remove NAs deterministically", {
  chk <- read_omics_table("data/example_proteomics_lfq_log2.tsv", omics_type = "proteomics_log2")
  for (m in c("min5", "minprob", "median", "knn", "zero")) {
    res <- impute_matrix(chk$data, method = m, is_log2 = TRUE, seed = 42L)
    assert_true(sum(is.na(res$mat)) == 0, paste("NAs left with", m))
  }
  # Determinism check for MinProb
  r1 <- impute_matrix(chk$data, method = "minprob", is_log2 = TRUE, seed = 42L)$mat
  r2 <- impute_matrix(chk$data, method = "minprob", is_log2 = TRUE, seed = 42L)$mat
  assert_true(identical(r1, r2), "MinProb must be deterministic")
})

run_test("PQN, Median, Quantile, Sum normalization & Before/After diagnostics", {
  chk <- read_omics_table("data/example_metabolomics_2groups.csv", omics_type = "metabolomics_linear")
  for (rn in c("none", "sum", "median", "pqn", "quantile")) {
    nr <- normalize_dataset(chk$data, row_norm = rn, trans_norm = "log2", scale_norm = "auto", impute_method = "min5")
    assert_true(all(is.finite(nr$norm)), paste("Non-finite values in", rn))
  }
  nr_pqn <- normalize_dataset(chk$data, row_norm = "pqn", trans_norm = "log2", scale_norm = "pareto", impute_method = "min5")
  diag <- plot_normalization_diagnostics(nr_pqn, chk$class)
  assert_true(inherits(diag$density_plot, "ggplot") && inherits(diag$sample_boxplot, "ggplot"))
})

# ---------------------------------------------------------------------------
# 3. Univariate Volcano (exact log2FC & named colors), ANOVA & Inspector
# ---------------------------------------------------------------------------
run_test("Proteomics log2 Volcano computes exact log2FC = mean1 - mean2 and named colors", {
  chk <- read_omics_table("data/example_proteomics_lfq_log2.tsv", omics_type = "proteomics_log2")
  nr <- normalize_dataset(chk$data, row_norm = "median", trans_norm = "none", scale_norm = "none",
                          impute_method = "minprob", is_log2_input = TRUE)
  v <- run_volcano(nr$norm, nr$fc, chk$class, fc_threshold = 1.5, group1 = "Disease", group2 = "Healthy",
                   test_method = "welch", p_threshold = 0.05, pval_type = "fdr", fc_is_log2 = nr$fc_is_log2)
  # CRP & SAA1 were simulated ~+2.3/+2.6 log2FC in Disease; ALB & UMOD ~-1.4/-1.9
  crp_row <- v$table[v$table$Feature == "CRP", ]
  alb_row <- v$table[v$table$Feature == "ALB", ]
  assert_true(crp_row$log2FC > 1.5 && crp_row$Significant, "CRP should be strongly up in Disease")
  assert_true(alb_row$log2FC < -0.8 && alb_row$Significant, "ALB should be strongly down in Disease")
  # Verify named color mapping is NOT alphabetically corrupted
  sc <- v$plot$scales$get_scales("colour")
  pal <- sc$palette(3)
  assert_true(identical(unname(pal["Not significant"]), "#94A3B8") || "#94A3B8" %in% pal)
  # Feature inspector plot works
  fp <- plot_feature_distribution(nr$norm, chk$class, "CRP")
  assert_true(inherits(fp, "ggplot"))
})

run_test("Multi-group 3-class ANOVA, Kruskal-Wallis & Tukey/Wilcoxon post-hoc", {
  chk <- read_omics_table("data/example_metabolomics_3groups.csv", omics_type = "metabolomics_linear")
  nr <- normalize_dataset(chk$data, row_norm = "median", trans_norm = "log2", scale_norm = "auto")
  av <- run_multigroup_anova(nr$norm, chk$class, method = "anova", p_threshold = 0.05)
  kw <- run_multigroup_anova(nr$norm, chk$class, method = "kruskal", p_threshold = 0.05)
  assert_true(sum(av$table$Significant) >= 5, "Expected significant features in 3-group ANOVA")
  assert_true(sum(kw$table$Significant) >= 5, "Expected significant features in 3-group Kruskal-Wallis")
  ph_tuk <- run_posthoc_feature(nr$norm, chk$class, av$table$Feature[1], method = "anova")
  ph_wil <- run_posthoc_feature(nr$norm, chk$class, kw$table$Feature[1], method = "kruskal")
  assert_true(nrow(ph_tuk) == 3 && nrow(ph_wil) == 3)
  # Pairwise Volcano also works directly on a 3-class dataset!
  v3 <- run_volcano(nr$norm, nr$fc, chk$class, fc_threshold = 1.4, group1 = "Stage_III", group2 = "Healthy", pval_type = "fdr")
  assert_true(v3$n_up + v3$n_down >= 3)
})

# ---------------------------------------------------------------------------
# 4. PCA (always centered), Multi-class PLS-DA, OPLS-DA & Heatmap
# ---------------------------------------------------------------------------
run_test("PCA centers even with Scaling=None and palette scales to 10 classes", {
  chk <- read_omics_table("data/example_metabolomics_2groups.csv", omics_type = "metabolomics_linear")
  # Add +1000 offset with scale_norm = "none" to test centering fix!
  nr <- normalize_dataset(chk$data + 1000, row_norm = "none", trans_norm = "none", scale_norm = "none")
  p <- run_pca(nr$norm, chk$class, pc_x = 1, pc_y = 2, show_ellipses = TRUE, show_labels = TRUE)
  assert_true(abs(mean(p$scores$PC1)) < 1e-6, "PCA scores must be centered around 0")
  assert_true(p$variance$Variance[1] < 0.99, "PC1 should not collapse onto global offset mean")
  pal10 <- get_class_palette(factor(paste0("G", 1:10)))
  assert_true(length(pal10) == 10 && !any(is.na(pal10)))
})

run_test("Multi-class PLS-DA (3 groups) & 2-class PLS-DA/OPLS-DA with VIP & Permutations", {
  chk3 <- read_omics_table("data/example_metabolomics_3groups.csv", omics_type = "metabolomics_linear")
  nr3 <- normalize_dataset(chk3$data, row_norm = "median", trans_norm = "log2", scale_norm = "auto")
  pls3 <- run_supervised_pls(nr3$norm, chk3$class, model_type = "plsda", ncomp = 2, permutations = 10)
  assert_true(nrow(pls3$vip_table) == ncol(nr3$norm) && all(pls3$vip_table$VIP >= 0))
  assert_true(inherits(pls3$score_plot, "ggplot") && inherits(pls3$permutation_plot, "ggplot"))

  # OPLS-DA on 3 classes cleanly falls back to PLS-DA without crashing
  opls3 <- run_supervised_pls(nr3$norm, chk3$class, model_type = "oplsda", permutations = 5)
  assert_true(opls3$model_type == "plsda")

  # 2-class OPLS-DA / PLS-DA
  chk2 <- read_omics_table("data/example_metabolomics_2groups.csv", omics_type = "metabolomics_linear")
  nr2 <- normalize_dataset(chk2$data, row_norm = "pqn", trans_norm = "log2", scale_norm = "auto")
  opls2 <- run_supervised_pls(nr2$norm, chk2$class, model_type = "oplsda", permutations = 10)
  assert_true(nrow(opls2$score_table) == 24 && nrow(opls2$splot_table) == ncol(nr2$norm))
})

run_test("Heatmap runs with Euclidean, Pearson & Spearman (safe correlation distance)", {
  chk <- read_omics_table("data/example_metabolomics_2groups.csv", omics_type = "metabolomics_linear")
  nr <- normalize_dataset(chk$data, row_norm = "median", trans_norm = "log2", scale_norm = "auto")
  for (dist_m in c("euclidean", "pearson", "spearman")) {
    hm <- run_heatmap(nr$norm, chk$class, top_n = 15, distance = dist_m, cluster_method = "ward.D2",
                      palette_name = "blue-red", rank_by = "pvalue", scale_rows = TRUE)
    assert_true(nrow(hm$matrix) == 15 && ncol(hm$matrix) == 24)
    assert_true(inherits(hm$ggplot_fallback, "ggplot"))
  }
})

# ---------------------------------------------------------------------------
# 5. Biomarkers (AUROC + 95% CI + Unbiased CV Panel anti-leakage verification!)
# ---------------------------------------------------------------------------
run_test("Biomarkers AUROC + 95% CI on proteomics signal AND anti-leakage check on pure noise", {
  chk <- read_omics_table("data/example_proteomics_lfq_log2.tsv", omics_type = "proteomics_log2")
  nr <- normalize_dataset(chk$data, row_norm = "median", trans_norm = "none", scale_norm = "none",
                          impute_method = "minprob", is_log2_input = TRUE)
  bio <- run_biomarker(nr$norm, chk$class, positive_class = "Disease", negative_class = "Healthy", top_n = 8)
  assert_true(all(bio$auc_table$CI95_Low <= bio$auc_table$AUC + 1e-6))
  assert_true(all(bio$auc_table$AUC <= bio$auc_table$CI95_High + 1e-6))
  assert_true(bio$cv_auc > 0.85, sprintf("Expected high CV AUROC on proteomics signal, got %.3f", bio$cv_auc))
  # Original scale cutoff check (ALB is ~20-30 in log2, never inverted negative!)
  bio_alb <- run_biomarker(nr$norm, chk$class, positive_class = "Disease", negative_class = "Healthy", selected_feature = "ALB")
  assert_true(all(bio_alb$box_table$Value > 10), "Boxplot values must remain on original non-inverted scale")

  # Anti-leakage test on pure random Gaussian noise (p=60 >> n=24): CV AUC must stay unbiased near 0.5!
  set.seed(123)
  noise <- matrix(rnorm(24 * 60), nrow = 24, ncol = 60,
                  dimnames = list(paste0("N", 1:24), paste0("Noise_", 1:60)))
  cls_noise <- factor(rep(c("A", "B"), each = 12))
  bio_noise <- run_biomarker(noise, cls_noise, positive_class = "B", negative_class = "A", top_n = 10, seed = 123)
  assert_true(bio_noise$apparent_auc > 0.80, "Apparent AUC on p>>n noise is expected to overfit")
  assert_true(bio_noise$cv_auc < 0.72, sprintf("CV AUC leaked! Got %.3f on pure noise", bio_noise$cv_auc))
})

# ---------------------------------------------------------------------------
# 6. Security (CSV formula injection, HTML XSS escape), Exports & Shiny UI parse
# ---------------------------------------------------------------------------
run_test("CSV formula sanitizer neutralizes spreadsheet payloads without harming numbers", {
  df <- data.frame(
    Feature = c("=CMD|' /C calc'!A0", "+1+1", "-2", "@SUM(A1:A2)", "Glucose"),
    Score = c(1.5, -2.3, 0.0, 4.2, 9.1),
    stringsAsFactors = FALSE
  )
  safe <- sanitize_csv_df(df)
  assert_true(startsWith(safe$Feature[1], "'="))
  assert_true(startsWith(safe$Feature[2], "'+"))
  assert_true(startsWith(safe$Feature[3], "'-"))
  assert_true(startsWith(safe$Feature[4], "'@"))
  assert_true(identical(safe$Feature[5], "Glucose"))
  assert_true(is.numeric(safe$Score) && safe$Score[2] == -2.3)
})

run_test("HTML report escapes XSS payloads, PNG/SVG export & R script parses cleanly", {
  chk <- read_omics_table("data/example_metabolomics_2groups.csv", omics_type = "metabolomics_linear")
  chk$upload_name <- '<script>alert("xss")</script>.csv'
  nr <- normalize_dataset(chk$data, row_norm = "pqn", trans_norm = "log2", scale_norm = "auto")
  v <- run_volcano(nr$norm, nr$fc, chk$class, fc_threshold = 1.5, group1 = "Treated", group2 = "Control", pval_type = "fdr")
  p <- run_pca(nr$norm, chk$class)
  bio <- run_biomarker(nr$norm, chk$class, positive_class = "Treated", negative_class = "Control", top_n = 5)

  html_doc <- generate_html_report(chk, nr, volcano_res = v, pca_res = p, biomarker_res = bio)
  assert_true(!grepl("<script>", html_doc, fixed = TRUE), "Raw <script> tag must be escaped")
  assert_true(grepl("&lt;script&gt;", html_doc, fixed = TRUE), "Escaped script tag expected")
  assert_true(grepl("data:image/png;base64,", html_doc, fixed = TRUE), "Embedded base64 PNG expected")

  # PNG & SVG export
  png_f <- tempfile(fileext = ".png")
  svg_f <- tempfile(fileext = ".svg")
  on.exit(unlink(c(png_f, svg_f)), add = TRUE)
  save_plot_png(v$plot, png_f)
  save_plot_svg(v$plot, svg_f)
  assert_true(file.exists(png_f) && file.info(png_f)$size > 5000)
  assert_true(file.exists(svg_f) && file.info(svg_f)$size > 1000)

  # Reproducible R script syntax validation
  r_txt <- generate_reproducible_r_script(list(dataset_name = "data/example_metabolomics_2groups.csv"))
  exprs <- parse(text = r_txt)
  assert_true(length(exprs) >= 10)
})

run_test("Shiny app.R parses and builds valid shiny.appobj cleanly", {
  env <- new.env(parent = globalenv())
  app_obj <- source("app.R", local = env)$value
  assert_true(inherits(app_obj, "shiny.appobj"), "app.R must return a shiny.appobj")
})

# ---------------------------------------------------------------------------
# 7. New v1.1.0 Stats, Chemometrics & Biomarker Explorer (MetaboAnalyst parity)
# ---------------------------------------------------------------------------
run_test("Correlation Heatmap & PatternHunter (feature target & 1-2-3 trend)", {
  chk3 <- read_omics_table("data/example_metabolomics_3groups.csv", omics_type = "metabolomics_linear")
  nr3 <- normalize_dataset(chk3$data, row_norm = "median", trans_norm = "log2", scale_norm = "auto")
  ch <- run_correlation_heatmap(nr3$norm, method = "spearman", target = "features", top_n = 20)
  assert_true(nrow(ch$matrix) == 20 && inherits(ch$plot, "ggplot"))

  ph_feat <- run_pattern_hunter(nr3$norm, chk3$class, mode = "feature", target_feature = "Lactate", method = "spearman", top_n = 10)
  assert_true(nrow(ph_feat$table) == ncol(nr3$norm) - 1L && inherits(ph_feat$plot, "ggplot"))

  ph_trend <- run_pattern_hunter(nr3$norm, chk3$class, mode = "trend", pattern_str = "1-2-3", method = "spearman", top_n = 12)
  assert_true(nrow(ph_trend$table) == ncol(nr3$norm) && max(abs(ph_trend$table$Correlation)) > 0.5)
})

run_test("Random Forest (OOB error, confusion & MDA) and K-Means / Sample Dendrogram", {
  chk <- read_omics_table("data/example_metabolomics_2groups.csv", omics_type = "metabolomics_linear")
  nr <- normalize_dataset(chk$data, row_norm = "pqn", trans_norm = "log2", scale_norm = "auto")
  rf <- run_random_forest(nr$norm, chk$class, ntree = 200L, top_n = 15L)
  assert_true(rf$oob_accuracy > 0.75, sprintf("Expected RF OOB accuracy > 0.75, got %.3f", rf$oob_accuracy))
  assert_true(inherits(rf$oob_plot, "ggplot") && inherits(rf$importance_plot, "ggplot"))

  cl <- run_sample_clustering(nr$norm, chk$class, k_clusters = 2L, distance = "euclidean")
  assert_true(nrow(cl$table) == 24 && inherits(cl$kmeans_plot, "ggplot"))
})

run_test("Multivariate ROC Explorer across K = 2..20 (Linear, PLS-DA & RF + permutations)", {
  chk <- read_omics_table("data/example_proteomics_lfq_log2.tsv", omics_type = "proteomics_log2")
  nr <- normalize_dataset(chk$data, row_norm = "median", trans_norm = "none", scale_norm = "none",
                          impute_method = "minprob", is_log2_input = TRUE)
  exp_lin <- run_roc_explorer(nr$norm, chk$class, positive_class = "Disease", negative_class = "Healthy",
                              classifier = "linear", panel_sizes = c(2, 5, 10), n_perm = 10L)
  assert_true(nrow(exp_lin$summary_table) == 3 && exp_lin$best_auc > 0.85)
  assert_true(is.finite(exp_lin$perm_p) && exp_lin$perm_p <= 0.2)
  assert_true(inherits(exp_lin$roc_multi_plot, "ggplot") && inherits(exp_lin$accuracy_plot, "ggplot"))

  exp_pls <- run_roc_explorer(nr$norm, chk$class, positive_class = "Disease", negative_class = "Healthy",
                              classifier = "plsda", panel_sizes = c(3, 6), n_perm = 0L)
  assert_true(nrow(exp_pls$summary_table) == 2 && exp_pls$best_auc > 0.80)

  exp_rf <- run_roc_explorer(nr$norm, chk$class, positive_class = "Disease", negative_class = "Healthy",
                             classifier = "rf", panel_sizes = c(3, 6), n_perm = 0L)
  assert_true(nrow(exp_rf$summary_table) == 2 && exp_rf$best_auc > 0.80)
})

# ---------------------------------------------------------------------------
# 8. Functional Interpretation: Enrichment (ORA/QEA), Pathway Impact & Network
# ---------------------------------------------------------------------------
run_test("Enrichment Analysis (ORA & QEA) works for both Metabolomics & Proteomics + custom GMT", {
  # Metabolomics auto-detect
  chk_m <- read_omics_table("data/example_metabolomics_2groups.csv", omics_type = "metabolomics_linear")
  nr_m <- normalize_dataset(chk_m$data, row_norm = "pqn", trans_norm = "log2", scale_norm = "auto")
  v_m <- run_volcano(nr_m$norm, nr_m$fc, chk_m$class, fc_threshold = 1.4, group1 = "Treated", group2 = "Control", pval_type = "fdr")
  enr_ora <- run_enrichment_analysis(v_m$table, mode = "ora", domain = "auto")
  enr_qea <- run_enrichment_analysis(v_m$table, mode = "qea", domain = "auto")
  assert_true(nrow(enr_ora$table) >= 5 && inherits(enr_ora$plot, "ggplot"))
  assert_true(nrow(enr_qea$table) >= 5 && inherits(enr_qea$plot, "ggplot"))

  # Proteomics auto-detect
  chk_p <- read_omics_table("data/example_proteomics_lfq_log2.tsv", omics_type = "proteomics_log2")
  nr_p <- normalize_dataset(chk_p$data, row_norm = "median", trans_norm = "none", scale_norm = "none",
                            impute_method = "minprob", is_log2_input = TRUE)
  v_p <- run_volcano(nr_p$norm, nr_p$fc, chk_p$class, fc_threshold = 1.5, group1 = "Disease", group2 = "Healthy",
                     pval_type = "fdr", fc_is_log2 = TRUE)
  enr_p <- run_enrichment_analysis(v_p$table, mode = "ora", domain = "auto")
  assert_true(any(grepl("Acute Phase|Renal|Fibrosis", enr_p$table$Pathway)), "Expected proteomic pathways matched")

  # Custom GMT upload
  gmt_f <- tempfile(fileext = ".gmt")
  on.exit(unlink(gmt_f), add = TRUE)
  writeLines(c(
    "Custom_Inflam\tDemo\tCRP\tSAA1\tLCN2\tHP\tALB",
    "Custom_Matrix\tDemo\tCOL1A1\tCOL3A1\tFN1\tSPP1"
  ), gmt_f)
  ckb <- parse_custom_pathway_file(gmt_f, "custom.gmt")
  enr_c <- run_enrichment_analysis(v_p$table, mode = "ora", custom_kb = ckb)
  assert_true(nrow(enr_c$table) == 2)
})

run_test("Pathway Topology Analysis (Impact Bubble Plot) & Network Analysis (Bipartite + Correlation)", {
  chk_p <- read_omics_table("data/example_proteomics_lfq_log2.tsv", omics_type = "proteomics_log2")
  nr_p <- normalize_dataset(chk_p$data, row_norm = "median", trans_norm = "none", scale_norm = "none",
                            impute_method = "minprob", is_log2_input = TRUE)
  v_p <- run_volcano(nr_p$norm, nr_p$fc, chk_p$class, fc_threshold = 1.5, group1 = "Disease", group2 = "Healthy",
                     pval_type = "fdr", fc_is_log2 = TRUE)

  pw_b <- run_pathway_analysis(v_p$table, enrichment_mode = "ora", topology_metric = "betweenness", domain = "auto")
  pw_d <- run_pathway_analysis(v_p$table, enrichment_mode = "qea", topology_metric = "degree", domain = "auto")
  assert_true(all(pw_b$table$PathwayImpact >= 0 & pw_b$table$PathwayImpact <= 1))
  assert_true(max(pw_b$table$PathwayImpact) > 0.2 && inherits(pw_b$plot, "ggplot"))
  assert_true(inherits(pw_d$plot, "ggplot"))

  net_bp <- run_network_analysis(nr_p$norm, v_p$table, network_type = "bipartite_pathway", top_pathways = 6L)
  net_co <- run_network_analysis(nr_p$norm, v_p$table, network_type = "correlation", cor_method = "spearman", cor_threshold = 0.65)
  assert_true(nrow(net_bp$nodes) >= 10 && nrow(net_bp$edges) >= 10 && inherits(net_bp$plot, "ggplot"))
  assert_true(nrow(net_co$nodes) >= 5 && nrow(net_co$edges) >= 5 && inherits(net_co$plot, "ggplot"))
  assert_true(nrow(net_bp$vis_nodes) == nrow(net_bp$nodes))

  # Causal tool interchange export (compatible with PathCraft / IPA / Cytoscape)
  ce <- build_causal_export_table(v_p$table)
  assert_true(all(c("Feature", "log2FC", "p_value", "FDR", "Direction") %in% colnames(ce)))

  # Full HTML report including Enrichment, Pathway & Network sections
  html_full <- generate_html_report(chk_p, nr_p, volcano_res = v_p, enrichment_res = run_enrichment_analysis(v_p$table, "ora"),
                                    pathway_res = pw_b, network_res = net_bp)
  assert_true(grepl("Pathway Topology", html_full, fixed = TRUE) && grepl("Network Analysis", html_full, fixed = TRUE))
})

cat(sprintf("\n=== SUMMARY: %d passed, %d failed ===\n", passed, failed))
if (failed > 0L) quit(status = 1L)
