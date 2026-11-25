# Self-contained XSS-safe HTML Classroom Report & Reproducible R Script generator.

.escape_html <- function(x) {
  if (requireNamespace("htmltools", quietly = TRUE)) {
    return(htmltools::htmlEscape(as.character(x)))
  }
  s <- as.character(x)
  s <- gsub("&", "&amp;", s, fixed = TRUE)
  s <- gsub("<", "&lt;", s, fixed = TRUE)
  s <- gsub(">", "&gt;", s, fixed = TRUE)
  s <- gsub("\"", "&quot;", s, fixed = TRUE)
  s
}

.plot_to_data_uri <- function(plot_obj, width = 8.5, height = 5.2, dpi = 150) {
  if (is.null(plot_obj)) return(NULL)
  tf <- tempfile(fileext = ".png")
  on.exit(unlink(tf), add = TRUE)
  tryCatch({
    save_plot_png(plot_obj, tf, width = width, height = height, dpi = dpi)
    raw_bytes <- readBin(tf, what = "raw", n = file.info(tf)$size)
    if (requireNamespace("base64enc", quietly = TRUE)) {
      paste0("data:image/png;base64,", base64enc::base64encode(raw_bytes))
    } else {
      NULL
    }
  }, error = function(e) NULL)
}

.df_to_html_table <- function(df, max_rows = 20L) {
  if (is.null(df) || !nrow(df)) return("<p><em>No records available.</em></p>")
  sub <- head(as.data.frame(df, check.names = FALSE), max_rows)
  ths <- paste0("<th>", vapply(colnames(sub), .escape_html, character(1)), "</th>", collapse = "")
  rows <- vapply(seq_len(nrow(sub)), function(i) {
    tds <- vapply(seq_len(ncol(sub)), function(j) {
      val <- sub[i, j]
      txt <- if (is.numeric(val)) formatC(val, digits = 4, format = "g") else as.character(val)
      paste0("<td>", .escape_html(txt), "</td>")
    }, character(1))
    paste0("<tr>", paste(tds, collapse = ""), "</tr>")
  }, character(1))
  paste0("<table><thead><tr>", ths, "</tr></thead><tbody>", paste(rows, collapse = ""), "</tbody></table>")
}

generate_html_report <- function(
  checked,
  norm_res,
  volcano_res = NULL,
  pca_res = NULL,
  pls_res = NULL,
  heatmap_res = NULL,
  biomarker_res = NULL,
  enrichment_res = NULL,
  pathway_res = NULL,
  network_res = NULL,
  brand = get_brand_config()
) {
  img_tag <- function(plot_obj, caption, w = 8.5, h = 5.2) {
    uri <- .plot_to_data_uri(plot_obj, width = w, height = h)
    if (is.null(uri)) return("")
    sprintf("<figure><img src=\"%s\" alt=\"%s\"/><figcaption>%s</figcaption></figure>",
            uri, .escape_html(caption), .escape_html(caption))
  }

  sections <- character()
  sections <- c(sections, paste0(
    "<h2>1. Dataset QC &amp; Preprocessing</h2>",
    .df_to_html_table(checked$summary, 15),
    "<h3>Class Balance</h3>",
    .df_to_html_table(checked$class_summary, 20),
    sprintf("<p><strong>Preprocessing pipeline:</strong> Omics mode = <code>%s</code> | Imputation = <code>%s</code> | Sample norm = <code>%s</code> | Transformation = <code>%s</code> | Scaling = <code>%s</code></p>",
            .escape_html(checked$omics_type),
            .escape_html(norm_res$params$impute_method),
            .escape_html(norm_res$params$row_norm),
            .escape_html(norm_res$params$trans_norm),
            .escape_html(norm_res$params$scale_norm))
  ))

  if (!is.null(volcano_res)) {
    sections <- c(sections, paste0(
      "<h2>2. Univariate Differential Analysis (Volcano)</h2>",
      sprintf("<p>Contrast: <strong>%s vs %s</strong> | Method: <code>%s</code> | Significant: <strong>%d up</strong>, <strong>%d down</strong></p>",
              .escape_html(volcano_res$group1), .escape_html(volcano_res$group2),
              .escape_html(volcano_res$method), volcano_res$n_up, volcano_res$n_down),
      img_tag(volcano_res$plot, "Volcano Plot"),
      "<h3>Top 15 Features</h3>",
      .df_to_html_table(volcano_res$table, 15)
    ))
  }

  if (!is.null(pca_res)) {
    sections <- c(sections, paste0(
      "<h2>3. Unsupervised PCA &amp; Biplot</h2>",
      img_tag(pca_res$score_plot, "PCA Score Plot"),
      img_tag(pca_res$biplot, "PCA Biplot", w = 7.5, h = 6.5)
    ))
  }

  if (!is.null(pls_res)) {
    sections <- c(sections, paste0(
      sprintf("<h2>4. Supervised %s</h2>", .escape_html(toupper(pls_res$model_type))),
      sprintf("<p>Engine: <code>%s</code></p>", .escape_html(pls_res$engine)),
      .df_to_html_table(pls_res$overview_table, 10),
      img_tag(pls_res$score_plot, "Supervised Score Plot"),
      img_tag(pls_res$vip_plot, "VIP Feature Importance"),
      img_tag(pls_res$permutation_plot, "Permutation Validation")
    ))
  }

  if (!is.null(heatmap_res)) {
    hm_plot <- heatmap_res$pheatmap_obj %||% heatmap_res$ggplot_fallback
    sections <- c(sections, paste0(
      "<h2>5. Clustered Heatmap</h2>",
      img_tag(hm_plot, "Clustered Heatmap", w = 9.0, h = 7.0)
    ))
  }

  if (!is.null(biomarker_res)) {
    sections <- c(sections, paste0(
      "<h2>6. Biomarker Discovery (AUROC &amp; Cross-Validated Panel)</h2>",
      sprintf("<p>Contrast: <strong>%s</strong> (positive) vs <strong>%s</strong> (negative) | Selected feature: <code>%s</code> | Panel CV AUROC: <strong>%.3f</strong> (Apparent: %.3f)</p>",
              .escape_html(biomarker_res$positive_class), .escape_html(biomarker_res$negative_class),
              .escape_html(biomarker_res$selected_feature), biomarker_res$cv_auc, biomarker_res$apparent_auc),
      img_tag(biomarker_res$roc_plot, "Univariate ROC Curve", w = 7.0, h = 6.0),
      img_tag(biomarker_res$auc_plot, "Top Biomarkers by AUROC (95% CI)"),
      img_tag(biomarker_res$combined_plot, "Cross-Validated vs Apparent Panel ROC", w = 7.2, h = 6.2),
      "<h3>Top 15 Biomarkers</h3>",
      .df_to_html_table(biomarker_res$auc_table, 15)
    ))
  }

  if (!is.null(enrichment_res)) {
    sections <- c(sections, paste0(
      "<h2>7. Functional Enrichment Analysis (", toupper(.escape_html(enrichment_res$mode)), ")</h2>",
      img_tag(enrichment_res$plot, "Pathway Enrichment Plot"),
      .df_to_html_table(enrichment_res$table, 15)
    ))
  }

  if (!is.null(pathway_res)) {
    sections <- c(sections, paste0(
      "<h2>8. Pathway Topology &amp; Impact Analysis</h2>",
      img_tag(pathway_res$plot, "Pathway Analysis Overview (Impact vs -log10 p)"),
      .df_to_html_table(pathway_res$table, 15)
    ))
  }

  if (!is.null(network_res)) {
    sections <- c(sections, paste0(
      "<h2>9. Network Analysis (", .escape_html(network_res$network_type), ")</h2>",
      img_tag(network_res$plot, "Network Topology Plot", w = 8.5, h = 6.5),
      "<h3>Top Network Hubs (Degree &amp; Betweenness)</h3>",
      .df_to_html_table(network_res$nodes, 15)
    ))
  }

  paste0(
    "<!doctype html><html lang='en'><head><meta charset='utf-8'>",
    "<meta name='viewport' content='width=device-width,initial-scale=1'>",
    "<title>", .escape_html(brand$title), " — Analysis Report</title>",
    "<style>",
    "body{font-family:system-ui,-apple-system,Segoe UI,sans-serif;color:#132A3E;max-width:1040px;margin:24px auto;padding:0 20px;line-height:1.5;}",
    "header{background:", .escape_html(brand$accent_color), ";color:#fff;padding:22px 28px;border-radius:12px;margin-bottom:24px;}",
    "header h1{margin:0 0 6px;font-size:1.6rem;} header p{margin:0;opacity:0.92;}",
    "h2{color:", .escape_html(brand$accent_color), ";border-bottom:2px solid #E2E8F0;padding-bottom:6px;margin-top:30px;}",
    "h3{color:#334E68;margin-top:18px;}",
    "table{width:100%;border-collapse:collapse;margin:12px 0 18px;font-size:0.86rem;}",
    "th,td{border:1px solid #CBD5E1;padding:6px 9px;text-align:left;} th{background:#F1F5F9;font-weight:700;}",
    "figure{margin:16px 0;text-align:center;} figure img{max-width:100%;height:auto;border:1px solid #E2E8F0;border-radius:8px;}",
    "figcaption{color:#64748B;font-size:0.84rem;margin-top:6px;}",
    "code{background:#F1F5F9;padding:2px 5px;border-radius:4px;font-size:0.9em;}",
    "footer{margin-top:36px;padding-top:12px;border-top:1px solid #E2E8F0;color:#64748B;font-size:0.82rem;}",
    "</style></head><body>",
    "<header><h1>", .escape_html(brand$title), " — Reproducible Omics Report</h1>",
    "<p>", .escape_html(brand$institution), " | Dataset: <strong>", .escape_html(checked$upload_name %||% "Loaded dataset"),
    "</strong> | Generated: ", format(Sys.time(), "%Y-%m-%d %H:%M %Z"), "</p></header>",
    paste(sections, collapse = "\n"),
    "<footer>Generated locally by ", .escape_html(brand$title), " (MIT License). R version ",
    .escape_html(R.version.string), ".</footer></body></html>"
  )
}

generate_reproducible_r_script <- function(params) {
  sprintf(
'# =============================================================================
# Reproducible R Analysis Script — Generated by OmicsAnalyst Classroom
# Generated on: %s
# =============================================================================

source("R/analysis.R")

# 1. Load and validate tabular proteomics / metabolomics dataset
dataset_path <- "%s"  # Replace with path to your CSV / TSV / XLSX file
checked <- read_omics_table(
  path = dataset_path,
  orientation = "%s",
  omics_type = "%s",
  max_missing_pct = %s,
  min_valid_per_group = %s
)
stopifnot(checked$ok)
print(checked$summary)

# 2. Imputation, normalization, transformation & scaling
norm_res <- normalize_dataset(
  data = checked$data,
  row_norm = "%s",
  trans_norm = "%s",
  scale_norm = "%s",
  impute_method = "%s",
  is_log2_input = checked$is_log2_input
)

# 3. Univariate Volcano Plot
volcano_res <- run_volcano(
  norm = norm_res$norm,
  fc_mat = norm_res$fc,
  class = checked$class,
  fc_threshold = %s,
  group1 = "%s",
  group2 = "%s",
  paired = %s,
  test_method = "%s",
  p_threshold = %s,
  pval_type = "%s",
  fc_is_log2 = norm_res$fc_is_log2
)
print(head(volcano_res$table, 10))
save_plot_png(volcano_res$plot, "volcano_plot.png", dpi = 300)

# 4. Unsupervised PCA & Biplot
pca_res <- run_pca(norm_res$norm, checked$class, top_loadings = %s)
save_plot_png(pca_res$score_plot, "pca_score.png", dpi = 300)
save_plot_png(pca_res$biplot, "pca_biplot.png", dpi = 300)

# 5. Supervised PLS-DA / OPLS-DA
pls_res <- run_supervised_pls(
  norm_res$norm,
  checked$class,
  model_type = "%s",
  ncomp = %s,
  permutations = %s
)
print(pls_res$overview_table)
save_plot_png(pls_res$score_plot, "pls_score.png", dpi = 300)
save_plot_png(pls_res$vip_plot, "pls_vip.png", dpi = 300)

# 6. Clustered Heatmap
hm_res <- run_heatmap(
  norm_res$norm,
  checked$class,
  top_n = %s,
  distance = "%s",
  cluster_method = "%s",
  palette_name = "%s",
  rank_by = "%s",
  scale_rows = %s
)
save_plot_png(hm_res$pheatmap_obj %%||%% hm_res$ggplot_fallback, "heatmap.png", dpi = 300)

# 7. Biomarker Analysis (AUROC + 95%% CI + Cross-Validated Panel)
bio_res <- run_biomarker(
  norm_res$norm,
  checked$class,
  positive_class = "%s",
  negative_class = "%s",
  top_n = %s
)
print(head(bio_res$auc_table, 10))
save_plot_png(bio_res$roc_plot, "biomarker_roc.png", dpi = 300)
save_plot_png(bio_res$combined_plot, "biomarker_cv_panel.png", dpi = 300)

# 8. Enrichment, Pathway Topology & Network Analysis
enr_res <- run_enrichment_analysis(volcano_res$table, mode = "ora")
pw_res  <- run_pathway_analysis(volcano_res$table, enrichment_mode = "qea", topology_metric = "betweenness")
net_res <- run_network_analysis(norm_res$norm, volcano_res$table, network_type = "bipartite_pathway")
save_plot_png(enr_res$plot, "enrichment_plot.png", dpi = 300)
save_plot_png(pw_res$plot, "pathway_impact.png", dpi = 300)
save_plot_png(net_res$plot, "network_plot.png", dpi = 300)
',
    format(Sys.time(), "%Y-%m-%d %H:%M %Z"),
    gsub("[\"\\\\]", "", params$dataset_name %||% "data/example_metabolomics_2groups.csv"),
    params$orientation %||% "samples_rows",
    params$omics_type %||% "metabolomics_linear",
    params$max_missing_pct %||% 50,
    params$min_valid_per_group %||% 0,
    params$row_norm %||% "median",
    params$trans_norm %||% "log2",
    params$scale_norm %||% "auto",
    params$impute_method %||% "min5",
    params$fc_threshold %||% 1.5,
    params$group1 %||% "Treated",
    params$group2 %||% "Control",
    if (isTRUE(params$paired)) "TRUE" else "FALSE",
    params$test_method %||% "welch",
    params$p_threshold %||% 0.05,
    params$pval_type %||% "fdr",
    params$pca_top_loadings %||% 12,
    params$pls_model_type %||% "plsda",
    params$pls_ncomp %||% 2,
    params$pls_perm %||% 20,
    params$heatmap_top_n %||% 40,
    params$heatmap_distance %||% "euclidean",
    params$heatmap_cluster %||% "ward.D2",
    params$heatmap_palette %||% "blue-red",
    params$heatmap_rank_by %||% "pvalue",
    if (isTRUE(params$heatmap_scale_rows)) "TRUE" else "FALSE",
    params$bio_pos %||% "Treated",
    params$bio_neg %||% "Control",
    params$bio_top_n %||% 10
  )
}
