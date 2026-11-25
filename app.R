library(shiny)
library(DT)
library(ggplot2)

source("R/analysis.R")

brand <- get_brand_config()
options(shiny.maxRequestSize = brand$max_upload_mb * 1024^2)

download_csv <- function(filename, data_reactive) {
  downloadHandler(
    filename = function() filename,
    contentType = "text/csv",
    content = function(file) {
      dat <- sanitize_csv_df(data_reactive())
      utils::write.csv(dat, file, row.names = FALSE, na = "")
    }
  )
}

download_plot_png <- function(filename, plot_reactive, width = 9, height = 6, dpi = 300) {
  downloadHandler(
    filename = function() filename,
    contentType = "image/png",
    content = function(file) {
      save_plot_png(plot_reactive(), file, width = width, height = height, dpi = dpi)
    }
  )
}

download_plot_svg <- function(filename, plot_reactive, width = 9, height = 6) {
  downloadHandler(
    filename = function() filename,
    contentType = "image/svg+xml",
    content = function(file) {
      save_plot_svg(plot_reactive(), file, width = width, height = height)
    }
  )
}

step_map <- c(
  upload = "go_upload",
  normalization = "go_norm",
  univariate = "go_univariate",
  pca = "go_pca",
  pls = "go_pls",
  heatmap = "go_heatmap",
  biomarker = "go_biomarker",
  report = "go_report"
)

ui <- fluidPage(
  tags$head(
    tags$title(brand$title),
    includeCSS("www/styles.css"),
    tags$style(HTML(sprintf(
      ":root { --omics-accent: %s; --omics-accent-dark: %s; }",
      brand$accent_color, brand$accent_color
    ))),
    tags$script(HTML("
      Shiny.addCustomMessageHandler('setActiveStep', function(btnId) {
        var btns = document.querySelectorAll('.sidebar .step-btn');
        btns.forEach(function(b) { b.classList.remove('active'); });
        var target = document.getElementById(btnId);
        if (target) target.classList.add('active');
      });
    "))
  ),
  div(
    class = "app-shell",
    div(
      class = "topbar",
      div(
        class = "brand-block",
        div(
          class = "brand-logo",
          div(
            class = "brand-logo-word",
            span(class = "brand-logo-u", brand$logo_primary),
            span(class = "brand-logo-ax", brand$logo_accent)
          ),
          div(class = "brand-logo-text", brand$institution)
        ),
        div(
          div(class = "brand-title", brand$title),
          div(class = "brand-subtitle", brand$subtitle)
        )
      ),
      div(class = "topbar-meta", brand$badge)
    ),
    div(
      class = "workspace",
      div(
        class = "sidebar",
        actionButton("go_upload", "1. Upload & Data QC", class = "step-btn active"),
        actionButton("go_norm", "2. Normalization & Imputation", class = "step-btn"),
        actionButton("go_univariate", "3. Volcano & ANOVA", class = "step-btn"),
        actionButton("go_pca", "4. PCA & Biplot", class = "step-btn"),
        actionButton("go_pls", "5. PLS-DA & OPLS-DA", class = "step-btn"),
        actionButton("go_heatmap", "6. Heatmap", class = "step-btn"),
        actionButton("go_biomarker", "7. Biomarkers (AUROC)", class = "step-btn"),
        actionButton("go_report", "8. Report & R Script", class = "step-btn"),
        div(
          class = "side-note",
          tags$strong("Supported tables:"), br(),
          "CSV (comma or semicolon, dot or European decimal comma), TSV/TXT, and Excel (.xlsx).", br(), br(),
          tags$strong("Workflow:"), " Upload or load a built-in metabolomics/proteomics dataset, normalize, inspect multivariate models, validate biomarkers via cross-validation, and export an HTML lab report."
        )
      ),
      div(
        class = "content",
        tabsetPanel(
          id = "main_tabs",
          type = "hidden",

          # ---------------- 1. Upload & Data QC ----------------
          tabPanel(
            "upload",
            div(
              class = "panel",
              h2("1. Upload & Data Quality Check"),
              div(
                class = "example-bar",
                div(class = "example-bar-title", "One-Click Classroom Teaching Datasets"),
                div(
                  class = "button-row",
                  style = "margin-top: 0;",
                  actionButton("load_ex_metabo2", "Load Metabolomics (2 groups, n=24)", class = "primary-btn"),
                  actionButton("load_ex_proteo2", "Load Proteomics LFQ log2 (2 groups, n=24, MNAR)", class = "primary-btn"),
                  actionButton("load_ex_metabo3", "Load Metabolomics (3 groups ANOVA/PLS-DA, n=30)", class = "btn-default"),
                  downloadButton("download_ex_metabo2", "Download Metabolomics CSV"),
                  downloadButton("download_ex_proteo2", "Download Proteomics TSV")
                )
              ),
              fluidRow(
                column(
                  4,
                  fileInput(
                    "data_file",
                    "Upload CSV, TSV/TXT, or Excel (.xlsx)",
                    accept = c(".csv", ".tsv", ".txt", ".xlsx", ".xls", "text/csv", "text/tab-separated-values")
                  )
                ),
                column(
                  3,
                  selectInput(
                    "omics_type",
                    "Omics data type / input scale",
                    choices = c(
                      "Metabolomics (linear intensities)" = "metabolomics_linear",
                      "Proteomics (linear LFQ, 0 = NA)" = "proteomics_linear",
                      "Proteomics / Omics (already log2)" = "proteomics_log2"
                    ),
                    selected = "metabolomics_linear"
                  )
                ),
                column(
                  2,
                  selectInput(
                    "orientation",
                    "Table orientation",
                    choices = c(
                      "Samples in rows" = "samples_rows",
                      "Features in rows" = "features_rows"
                    ),
                    selected = "samples_rows"
                  )
                ),
                column(
                  3,
                  fluidRow(
                    column(6, numericInput("max_missing_pct", "Max % NA / feature", value = 50, min = 0, max = 100, step = 5)),
                    column(6, numericInput("min_valid_group", "Min valid / group", value = 0, min = 0, max = 50, step = 1))
                  )
                )
              ),
              uiOutput("check_messages"),
              fluidRow(
                column(5, div(class = "metric-card", h3("Dataset Summary"), DTOutput("summary_table"))),
                column(4, div(class = "metric-card", h3("Class Balance"), DTOutput("class_table"))),
                column(3, div(class = "metric-card", h3("QC Status"), uiOutput("status_box")))
              ),
              tabsetPanel(
                tabPanel("Data Preview", DTOutput("preview_table")),
                tabPanel("Sample Missingness QC", plotOutput("missing_qc_plot", height = 400)),
                tabPanel("Missingness by Feature", DTOutput("missing_feat_table"))
              ),
              div(class = "nav-row", actionButton("next_norm", "Next: Normalization & Imputation", class = "primary-btn"))
            )
          ),

          # ---------------- 2. Normalization & Imputation ----------------
          tabPanel(
            "normalization",
            div(
              class = "panel",
              h2("2. Missing-Value Imputation & Normalization"),
              fluidRow(
                column(
                  3,
                  selectInput(
                    "impute_method",
                    "Missing-value imputation",
                    choices = c(
                      "LoD: 1/5 min positive (MetaboAnalyst)" = "min5",
                      "MinProb down-shifted normal (Perseus / Proteomics MNAR)" = "minprob",
                      "Feature median (MCAR)" = "median",
                      "k-Nearest Neighbors (k = 5)" = "knn",
                      "Replace with zero" = "zero",
                      "Drop incomplete features" = "none"
                    ),
                    selected = "min5"
                  )
                ),
                column(
                  3,
                  selectInput(
                    "row_norm",
                    "Sample normalization",
                    choices = c(
                      "Median normalization" = "median",
                      "PQN (Probabilistic Quotient)" = "pqn",
                      "Constant sum (TIC)" = "sum",
                      "Quantile normalization" = "quantile",
                      "Reference feature" = "reference",
                      "None" = "none"
                    ),
                    selected = "median"
                  )
                ),
                column(
                  2,
                  selectInput(
                    "trans_norm",
                    "Transformation",
                    choices = c(
                      "Log2" = "log2",
                      "Log10" = "log10",
                      "None" = "none",
                      "Square root" = "sqrt",
                      "Cube root" = "cube"
                    ),
                    selected = "log2"
                  )
                ),
                column(
                  2,
                  selectInput(
                    "scale_norm",
                    "Data scaling",
                    choices = c(
                      "Autoscaling (Z-score)" = "auto",
                      "Pareto scaling" = "pareto",
                      "Mean centering" = "mean",
                      "Range scaling" = "range",
                      "None" = "none"
                    ),
                    selected = "auto"
                  )
                ),
                column(2, uiOutput("reference_feature_ui"))
              ),
              uiOutput("normalization_messages"),
              tabsetPanel(
                tabPanel(
                  "Before vs After Diagnostics",
                  plotOutput("norm_density_plot", height = 340),
                  plotOutput("norm_boxplot_plot", height = 460)
                ),
                tabPanel("Normalized Matrix Preview", DTOutput("norm_preview"))
              ),
              div(
                class = "button-row",
                downloadButton("download_norm_csv", "Download normalized CSV"),
                downloadButton("download_norm_diag_png", "Download diagnostics PNG"),
                actionButton("next_univariate", "Next: Volcano & ANOVA", class = "primary-btn")
              )
            )
          ),

          # ---------------- 3. Univariate (Volcano, ANOVA & Feature Inspector) ----------------
          tabPanel(
            "univariate",
            div(
              class = "panel",
              h2("3. Univariate Analysis: Volcano Plot, ANOVA & Feature Inspector"),
              tabsetPanel(
                tabPanel(
                  "Volcano Plot (Pairwise)",
                  uiOutput("volcano_notes"),
                  fluidRow(
                    column(2, uiOutput("volc_g1_ui")),
                    column(2, uiOutput("volc_g2_ui")),
                    column(
                      2,
                      selectInput(
                        "volc_method",
                        "Statistical test",
                        choices = c(
                          "Welch t-test" = "welch",
                          "Moderated t-test (limma)" = "limma",
                          "Student t-test (equal var)" = "student",
                          "Mann-Whitney / Wilcoxon" = "wilcoxon"
                        ),
                        selected = "welch"
                      )
                    ),
                    column(2, numericInput("fc_threshold", "FC threshold", value = 1.5, min = 1.01, step = 0.1)),
                    column(2, numericInput("p_threshold", "p / FDR threshold", value = 0.05, min = 0.0001, max = 1, step = 0.01)),
                    column(2, numericInput("volc_top_labels", "Top labels", value = 12, min = 0, max = 50, step = 2))
                  ),
                  fluidRow(
                    column(
                      4,
                      radioButtons(
                        "pval_type",
                        "Significance cutoff",
                        choices = c("FDR adjusted (BH)" = "fdr", "Raw p-value" = "raw"),
                        selected = "fdr",
                        inline = TRUE
                      )
                    ),
                    column(2, checkboxInput("paired", "Paired design", value = FALSE))
                  ),
                  plotOutput("volcano_plot", height = 500),
                  DTOutput("volcano_table"),
                  div(
                    class = "button-row",
                    downloadButton("download_volcano_csv", "Download CSV"),
                    downloadButton("download_volcano_png", "Download PNG (300 DPI)"),
                    downloadButton("download_volcano_svg", "Download SVG")
                  )
                ),
                tabPanel(
                  "Multi-group ANOVA / Kruskal",
                  fluidRow(
                    column(
                      3,
                      selectInput(
                        "anova_method",
                        "Omnibus test",
                        choices = c("One-Way ANOVA" = "anova", "Kruskal-Wallis (non-parametric)" = "kruskal"),
                        selected = "anova"
                      )
                    ),
                    column(2, numericInput("anova_p_cut", "FDR cutoff", value = 0.05, min = 0.0001, max = 1, step = 0.01)),
                    column(4, uiOutput("posthoc_feature_ui"))
                  ),
                  plotOutput("anova_plot", height = 420),
                  fluidRow(
                    column(7, h3("Omnibus Test Table"), DTOutput("anova_table")),
                    column(5, h3("Post-hoc Comparisons (Selected Feature)"), DTOutput("posthoc_table"))
                  ),
                  div(
                    class = "button-row",
                    downloadButton("download_anova_csv", "Download ANOVA CSV"),
                    downloadButton("download_anova_png", "Download ANOVA PNG")
                  )
                ),
                tabPanel(
                  "Feature Inspector",
                  uiOutput("inspector_feature_ui"),
                  plotOutput("inspector_plot", height = 480),
                  div(
                    class = "button-row",
                    downloadButton("download_inspector_png", "Download PNG"),
                    downloadButton("download_inspector_svg", "Download SVG")
                  )
                )
              ),
              div(class = "nav-row", actionButton("next_pca", "Next: PCA & Biplot", class = "primary-btn"))
            )
          ),

          # ---------------- 4. PCA & Biplot ----------------
          tabPanel(
            "pca",
            div(
              class = "panel",
              h2("4. Principal Component Analysis (PCA & Biplot)"),
              fluidRow(
                column(2, numericInput("pca_pc_x", "X-axis PC", value = 1, min = 1, max = 10, step = 1)),
                column(2, numericInput("pca_pc_y", "Y-axis PC", value = 2, min = 1, max = 10, step = 1)),
                column(2, numericInput("pca_top_loadings", "Top loadings", value = 12, min = 3, max = 30, step = 1)),
                column(3, br(), checkboxInput("pca_ellipses", "Show 95% confidence ellipses", value = TRUE)),
                column(3, br(), checkboxInput("pca_labels", "Show sample labels", value = FALSE))
              ),
              tabsetPanel(
                tabPanel("Score Plot", plotOutput("pca_score", height = 500)),
                tabPanel("Biplot", plotOutput("pca_biplot", height = 540)),
                tabPanel("Scree Plot", plotOutput("pca_scree", height = 460)),
                tabPanel("Loadings", plotOutput("pca_loadings", height = 520)),
                tabPanel("Tables", h3("Scores"), DTOutput("pca_scores_table"), h3("Loadings"), DTOutput("pca_loadings_table"))
              ),
              div(
                class = "button-row",
                downloadButton("download_pca_scores_csv", "Scores CSV"),
                downloadButton("download_pca_loadings_csv", "Loadings CSV"),
                downloadButton("download_pca_score_png", "Score PNG"),
                downloadButton("download_pca_score_svg", "Score SVG"),
                downloadButton("download_pca_biplot_png", "Biplot PNG"),
                downloadButton("download_pca_biplot_svg", "Biplot SVG"),
                downloadButton("download_pca_scree_png", "Scree PNG"),
                downloadButton("download_pca_loadings_png", "Loadings PNG"),
                actionButton("next_pls", "Next: PLS-DA & OPLS-DA", class = "primary-btn")
              )
            )
          ),

          # ---------------- 5. PLS-DA & OPLS-DA ----------------
          tabPanel(
            "pls",
            div(
              class = "panel",
              h2("5. Supervised Modeling: PLS-DA & OPLS-DA"),
              fluidRow(
                column(
                  3,
                  selectInput(
                    "pls_model_type",
                    "Supervised model",
                    choices = c(
                      "PLS-DA (2 or more classes)" = "plsda",
                      "OPLS-DA (2 classes)" = "oplsda"
                    ),
                    selected = "plsda"
                  )
                ),
                column(2, numericInput("pls_ncomp", "PLS-DA components", value = 2, min = 2, max = 5, step = 1)),
                column(2, numericInput("pls_perm", "Permutations", value = 20, min = 0, max = brand$max_permutations, step = 10)),
                column(2, br(), checkboxInput("pls_ellipses", "95% ellipses", value = TRUE)),
                column(3, br(), actionButton("run_pls", "Run / refresh model", class = "primary-btn"))
              ),
              uiOutput("pls_messages"),
              tabsetPanel(
                tabPanel("Score Plot", plotOutput("pls_score", height = 500)),
                tabPanel("VIP Scores", plotOutput("pls_vip", height = 520)),
                tabPanel("S-Plot", plotOutput("pls_splot", height = 500)),
                tabPanel("Permutation Validation", plotOutput("pls_permutation", height = 480)),
                tabPanel("Model Overview", plotOutput("pls_overview", height = 380), DTOutput("pls_overview_table")),
                tabPanel("Tables", h3("Scores"), DTOutput("pls_scores_table"), h3("VIP Table"), DTOutput("pls_vip_table"))
              ),
              div(
                class = "button-row",
                downloadButton("download_pls_scores_csv", "Scores CSV"),
                downloadButton("download_pls_vip_csv", "VIP CSV"),
                downloadButton("download_pls_splot_csv", "S-Plot CSV"),
                downloadButton("download_pls_score_png", "Score PNG"),
                downloadButton("download_pls_score_svg", "Score SVG"),
                downloadButton("download_pls_vip_png", "VIP PNG"),
                downloadButton("download_pls_splot_png", "S-Plot PNG"),
                downloadButton("download_pls_perm_png", "Permutation PNG"),
                actionButton("next_heatmap", "Next: Heatmap", class = "primary-btn")
              )
            )
          ),

          # ---------------- 6. Heatmap ----------------
          tabPanel(
            "heatmap",
            div(
              class = "panel",
              h2("6. Hierarchical Clustering Heatmap"),
              fluidRow(
                column(2, numericInput("heatmap_top_n", "Top features", value = 35, min = 5, max = 250, step = 5)),
                column(
                  2,
                  selectInput(
                    "heatmap_rank_by",
                    "Select features by",
                    choices = c(
                      "t-test / ANOVA p-value" = "pvalue",
                      "Feature variance" = "variance",
                      "Absolute log2FC" = "log2fc"
                    ),
                    selected = "pvalue"
                  )
                ),
                column(
                  2,
                  selectInput(
                    "heatmap_distance",
                    "Distance",
                    choices = c("Euclidean" = "euclidean", "Manhattan" = "manhattan", "Pearson" = "pearson", "Spearman" = "spearman")
                  )
                ),
                column(
                  2,
                  selectInput(
                    "heatmap_cluster",
                    "Clustering",
                    choices = c("Ward D2" = "ward.D2", "Complete" = "complete", "Average" = "average", "Single" = "single")
                  )
                ),
                column(
                  2,
                  selectInput(
                    "heatmap_palette",
                    "Palette",
                    choices = c("Blue-red" = "blue-red", "Viridis" = "viridis", "Navy-green" = "navy-green")
                  )
                ),
                column(2, br(), checkboxInput("heatmap_scale_rows", "Row Z-score", value = TRUE))
              ),
              plotOutput("heatmap_plot", height = 640),
              div(
                class = "button-row",
                downloadButton("download_heatmap_csv", "Heatmap matrix CSV"),
                downloadButton("download_heatmap_features_csv", "Selected features CSV"),
                downloadButton("download_heatmap_png", "Heatmap PNG (300 DPI)"),
                downloadButton("download_heatmap_svg", "Heatmap SVG"),
                actionButton("next_biomarker", "Next: Biomarkers (AUROC)", class = "primary-btn")
              )
            )
          ),

          # ---------------- 7. Biomarkers (AUROC & CV Panel) ----------------
          tabPanel(
            "biomarker",
            div(
              class = "panel",
              h2("7. Biomarker Discovery & ROC Validation (AUROC)"),
              uiOutput("biomarker_gate"),
              fluidRow(
                column(2, uiOutput("bio_pos_ui")),
                column(2, uiOutput("bio_neg_ui")),
                column(3, uiOutput("bio_feature_ui")),
                column(2, numericInput("bio_top_n", "Top biomarkers / panel K", value = 8, min = 2, max = 40, step = 1)),
                column(3, uiOutput("bio_manual_panel_ui"))
              ),
              tabsetPanel(
                tabPanel(
                  "Univariate ROC & Cutoff",
                  fluidRow(
                    column(6, plotOutput("bio_roc_plot", height = 500)),
                    column(6, plotOutput("bio_box_plot", height = 500))
                  )
                ),
                tabPanel("AUROC Ranking (95% CI)", plotOutput("bio_auc_plot", height = 540)),
                tabPanel(
                  "Cross-Validated Panel ROC",
                  div(
                    class = "alert alert-info",
                    "Teaching note: In high-dimensional omics (p >> n), apparent ROC curves overestimate accuracy due to overfitting. The solid green curve refits feature selection and weights strictly inside each stratified CV fold."
                  ),
                  fluidRow(
                    column(7, plotOutput("bio_combined_plot", height = 520)),
                    column(5, h3("CV Feature Selection Stability"), DTOutput("bio_stability_table"))
                  )
                ),
                tabPanel("Tables", h3("Univariate AUROC & Cutoffs"), DTOutput("bio_auc_table"), h3("Panel Sample Scores"), DTOutput("bio_combined_table"))
              ),
              div(
                class = "button-row",
                downloadButton("download_bio_auc_csv", "AUROC Table CSV"),
                downloadButton("download_bio_roc_csv", "ROC Curve CSV"),
                downloadButton("download_bio_combined_csv", "Panel Scores CSV"),
                downloadButton("download_bio_roc_png", "ROC PNG"),
                downloadButton("download_bio_roc_svg", "ROC SVG"),
                downloadButton("download_bio_box_png", "Cutoff Boxplot PNG"),
                downloadButton("download_bio_auc_png", "AUROC Ranking PNG"),
                downloadButton("download_bio_combined_png", "CV Panel ROC PNG"),
                actionButton("next_report", "Next: Report & R Script", class = "primary-btn")
              )
            )
          ),

          # ---------------- 8. Reproducible Report & R Script ----------------
          tabPanel(
            "report",
            div(
              class = "panel",
              h2("8. Reproducible Lab Report & R Script Export"),
              div(
                class = "alert alert-info",
                "Export a self-contained offline HTML report (with all active parameters, QC summary, differential tables, and embedded figures) suitable for university lab submissions, plus a standalone R script that reproduces the exact workflow."
              ),
              uiOutput("report_summary_ui"),
              div(
                class = "button-row",
                downloadButton("download_html_report", "Download HTML Lab Report", class = "primary-btn"),
                downloadButton("download_r_script", "Download Reproducible R Script (.R)")
              )
            )
          )
        )
      )
    )
  )
)

server <- function(input, output, session) {
  switch_tab <- function(tab_name) {
    updateTabsetPanel(session, "main_tabs", tab_name)
    session$sendCustomMessage("setActiveStep", unname(step_map[[tab_name]]))
  }

  observeEvent(input$go_upload, switch_tab("upload"))
  observeEvent(input$go_norm, switch_tab("normalization"))
  observeEvent(input$go_univariate, switch_tab("univariate"))
  observeEvent(input$go_pca, switch_tab("pca"))
  observeEvent(input$go_pls, switch_tab("pls"))
  observeEvent(input$go_heatmap, switch_tab("heatmap"))
  observeEvent(input$go_biomarker, switch_tab("biomarker"))
  observeEvent(input$go_report, switch_tab("report"))

  observeEvent(input$next_norm, switch_tab("normalization"))
  observeEvent(input$next_univariate, switch_tab("univariate"))
  observeEvent(input$next_pca, switch_tab("pca"))
  observeEvent(input$next_pls, switch_tab("pls"))
  observeEvent(input$next_heatmap, switch_tab("heatmap"))
  observeEvent(input$next_biomarker, switch_tab("biomarker"))
  observeEvent(input$next_report, switch_tab("report"))

  # Active dataset source (either user upload or built-in classroom dataset)
  source_spec <- reactiveVal(NULL)

  observeEvent(input$data_file, {
    req(input$data_file)
    source_spec(list(
      path = input$data_file$datapath,
      name = input$data_file$name,
      size = input$data_file$size
    ))
  })

  observeEvent(input$load_ex_metabo2, {
    p <- "data/example_metabolomics_2groups.csv"
    updateSelectInput(session, "omics_type", selected = "metabolomics_linear")
    updateSelectInput(session, "orientation", selected = "samples_rows")
    updateSelectInput(session, "impute_method", selected = "min5")
    updateSelectInput(session, "row_norm", selected = "pqn")
    updateSelectInput(session, "trans_norm", selected = "log2")
    updateSelectInput(session, "scale_norm", selected = "auto")
    updateSelectInput(session, "volc_method", selected = "welch")
    updateNumericInput(session, "fc_threshold", value = 1.5)
    source_spec(list(path = p, name = basename(p), size = file.info(p)$size))
  })

  observeEvent(input$load_ex_proteo2, {
    p <- "data/example_proteomics_lfq_log2.tsv"
    updateSelectInput(session, "omics_type", selected = "proteomics_log2")
    updateSelectInput(session, "orientation", selected = "samples_rows")
    updateSelectInput(session, "impute_method", selected = "minprob")
    updateSelectInput(session, "row_norm", selected = "median")
    updateSelectInput(session, "trans_norm", selected = "none")
    updateSelectInput(session, "scale_norm", selected = "none")
    updateSelectInput(session, "volc_method", selected = "limma")
    updateNumericInput(session, "fc_threshold", value = 1.5)
    source_spec(list(path = p, name = basename(p), size = file.info(p)$size))
  })

  observeEvent(input$load_ex_metabo3, {
    p <- "data/example_metabolomics_3groups.csv"
    updateSelectInput(session, "omics_type", selected = "metabolomics_linear")
    updateSelectInput(session, "orientation", selected = "samples_rows")
    updateSelectInput(session, "impute_method", selected = "min5")
    updateSelectInput(session, "row_norm", selected = "median")
    updateSelectInput(session, "trans_norm", selected = "log2")
    updateSelectInput(session, "scale_norm", selected = "auto")
    updateSelectInput(session, "pls_model_type", selected = "plsda")
    source_spec(list(path = p, name = basename(p), size = file.info(p)$size))
  })

  checked <- reactive({
    sp <- source_spec()
    req(sp, file.exists(sp$path))
    tryCatch(
      {
        parsed <- read_omics_table(
          path = sp$path,
          filename = sp$name,
          orientation = input$orientation %||% "samples_rows",
          omics_type = input$omics_type %||% "metabolomics_linear",
          max_missing_pct = input$max_missing_pct %||% 50,
          min_valid_per_group = input$min_valid_group %||% 0,
          limits = brand
        )
        parsed$upload_name <- sp$name
        parsed$upload_size <- sp$size
        parsed
      },
      error = function(e) {
        list(
          ok = FALSE,
          errors = paste("Could not parse dataset:", conditionMessage(e)),
          warnings = character(),
          info = character(),
          raw = data.frame(),
          data = NULL,
          class = factor(),
          class_summary = data.frame(),
          summary = data.frame(Metric = "File", Value = sp$name, check.names = FALSE),
          missing_by_sample = data.frame(),
          missing_by_feature = data.frame(),
          upload_name = sp$name,
          upload_size = sp$size,
          is_log2_input = FALSE,
          omics_type = input$omics_type
        )
      }
    )
  })

  normalized <- reactive({
    chk <- checked()
    req(chk$ok)
    normalize_dataset(
      data = chk$data,
      row_norm = input$row_norm,
      trans_norm = input$trans_norm,
      scale_norm = input$scale_norm,
      reference_feature = input$reference_feature,
      impute_method = input$impute_method,
      is_log2_input = chk$is_log2_input
    )
  })

  norm_diag <- reactive({
    plot_normalization_diagnostics(normalized(), checked()$class)
  })

  volcano_res <- reactive({
    chk <- checked()
    norm <- normalized()
    req(chk$ok, nlevels(chk$class) >= 2)
    lv <- levels(chk$class)
    g1 <- input$volc_g1 %||% lv[2]
    g2 <- input$volc_g2 %||% lv[1]
    if (!g1 %in% lv) g1 <- lv[2]
    if (!g2 %in% lv || g2 == g1) g2 <- lv[lv != g1][1]
    run_volcano(
      norm = norm$norm,
      fc_mat = norm$fc,
      class = chk$class,
      fc_threshold = input$fc_threshold %||% 1.5,
      group1 = g1,
      group2 = g2,
      paired = isTRUE(input$paired),
      test_method = input$volc_method %||% "welch",
      p_threshold = input$p_threshold %||% 0.05,
      pval_type = input$pval_type %||% "fdr",
      fc_is_log2 = norm$fc_is_log2,
      top_labels = input$volc_top_labels %||% 12L
    )
  })

  anova_res <- reactive({
    chk <- checked()
    norm <- normalized()
    req(chk$ok)
    run_multigroup_anova(norm$norm, chk$class, method = input$anova_method %||% "anova", p_threshold = input$anova_p_cut %||% 0.05)
  })

  pca_res <- reactive({
    chk <- checked()
    norm <- normalized()
    req(chk$ok)
    run_pca(
      norm$norm,
      chk$class,
      top_loadings = input$pca_top_loadings %||% 12L,
      pc_x = input$pca_pc_x %||% 1L,
      pc_y = input$pca_pc_y %||% 2L,
      show_ellipses = isTRUE(input$pca_ellipses),
      show_labels = isTRUE(input$pca_labels)
    )
  })

  pls_res <- eventReactive(list(input$run_pls, normalized(), input$pls_model_type, input$pls_ncomp, input$pls_ellipses), {
    chk <- checked()
    norm <- normalized()
    req(chk$ok)
    run_supervised_pls(
      norm$norm,
      chk$class,
      model_type = input$pls_model_type %||% "plsda",
      ncomp = input$pls_ncomp %||% 2L,
      permutations = input$pls_perm %||% 20L,
      show_ellipses = isTRUE(input$pls_ellipses)
    )
  }, ignoreNULL = FALSE)

  heatmap_res <- reactive({
    chk <- checked()
    norm <- normalized()
    req(chk$ok)
    run_heatmap(
      norm$norm,
      chk$class,
      top_n = input$heatmap_top_n %||% 35L,
      distance = input$heatmap_distance %||% "euclidean",
      cluster_method = input$heatmap_cluster %||% "ward.D2",
      palette_name = input$heatmap_palette %||% "blue-red",
      rank_by = input$heatmap_rank_by %||% "pvalue",
      scale_rows = isTRUE(input$heatmap_scale_rows),
      fc_mat = norm$fc,
      fc_is_log2 = norm$fc_is_log2
    )
  })

  biomarker_res <- reactive({
    chk <- checked()
    norm <- normalized()
    req(chk$ok, nlevels(chk$class) >= 2)
    lv <- levels(chk$class)
    pos <- input$bio_pos %||% lv[2]
    neg <- input$bio_neg %||% lv[1]
    if (!pos %in% lv) pos <- lv[2]
    if (!neg %in% lv || neg == pos) neg <- lv[lv != pos][1]
    run_biomarker(
      norm$norm,
      chk$class,
      positive_class = pos,
      negative_class = neg,
      selected_feature = input$bio_feature,
      top_n = input$bio_top_n %||% 8L,
      panel_features = input$bio_manual_panel
    )
  })

  # ---------------- Download built-in examples ----------------
  output$download_ex_metabo2 <- downloadHandler(
    filename = function() "example_metabolomics_2groups.csv",
    content = function(file) file.copy("data/example_metabolomics_2groups.csv", file, overwrite = TRUE)
  )
  output$download_ex_proteo2 <- downloadHandler(
    filename = function() "example_proteomics_lfq_log2.tsv",
    content = function(file) file.copy("data/example_proteomics_lfq_log2.tsv", file, overwrite = TRUE)
  )

  # ---------------- Step 1 Outputs ----------------
  output$check_messages <- renderUI({
    if (is.null(source_spec())) {
      return(div(class = "alert alert-info", "Upload a CSV/TSV/XLSX table or click one of the classroom example buttons above to begin."))
    }
    chk <- checked()
    tags$div(
      class = "message-stack",
      div(
        class = "alert alert-info",
        sprintf("Loaded: %s (%s bytes%s)",
                chk$upload_name %||% "Dataset",
                format(chk$upload_size %||% 0, big.mark = ","),
                if (!is.null(chk$format_note)) paste0(" · ", chk$format_note) else "")
      ),
      if (length(chk$errors)) lapply(chk$errors, function(x) div(class = "alert alert-danger", x)),
      if (length(chk$warnings)) lapply(chk$warnings, function(x) div(class = "alert alert-warning", x)),
      if (length(chk$info)) lapply(chk$info, function(x) div(class = "alert alert-info", x)),
      if (isTRUE(chk$ok)) div(class = "alert alert-success", "Data QC passed. Proceed to Normalization & Imputation.")
    )
  })

  output$status_box <- renderUI({
    if (is.null(source_spec())) return(div(class = "status pending", "Waiting for data"))
    chk <- checked()
    if (isTRUE(chk$ok)) div(class = "status ok", "QC Ready") else div(class = "status fail", "Needs attention")
  })

  output$summary_table <- renderDT({
    datatable(checked()$summary, options = list(dom = "t", paging = FALSE), rownames = FALSE)
  })
  output$class_table <- renderDT({
    datatable(checked()$class_summary, options = list(dom = "t", paging = FALSE), rownames = FALSE)
  })
  output$preview_table <- renderDT({
    datatable(head(checked()$raw, 25), options = list(scrollX = TRUE, pageLength = 8), rownames = FALSE)
  })
  output$missing_qc_plot <- renderPlot({
    req(checked()$ok)
    plot_missingness_qc(checked())
  })
  output$missing_feat_table <- renderDT({
    req(checked()$ok)
    datatable(checked()$missing_by_feature, options = list(pageLength = 10), rownames = FALSE)
  })

  # ---------------- Step 2 Outputs ----------------
  output$reference_feature_ui <- renderUI({
    if (!identical(input$row_norm, "reference")) {
      return(div(class = "control-placeholder", "Reference feature not needed."))
    }
    req(checked()$data)
    selectInput("reference_feature", "Reference feature", choices = colnames(checked()$data))
  })

  output$normalization_messages <- renderUI({
    norm <- normalized()
    tags$div(
      class = "message-stack",
      lapply(norm$messages, function(x) div(class = "alert alert-info", x))
    )
  })

  output$norm_density_plot <- renderPlot(norm_diag()$density_plot)
  output$norm_boxplot_plot <- renderPlot(norm_diag()$sample_boxplot)
  output$norm_preview <- renderDT({
    norm <- normalized()
    tbl <- data.frame(Sample = rownames(norm$norm), round(norm$norm, 4), check.names = FALSE)
    datatable(head(tbl, 25), options = list(scrollX = TRUE, pageLength = 8), rownames = FALSE)
  })
  output$download_norm_csv <- download_csv("normalized_matrix.csv", function() {
    norm <- normalized()
    data.frame(Sample = rownames(norm$norm), Class = as.character(checked()$class), round(norm$norm, 6), check.names = FALSE)
  })
  output$download_norm_diag_png <- download_plot_png("normalization_diagnostics.png", function() norm_diag()$sample_boxplot, width = 10, height = 7)

  # ---------------- Step 3 Outputs ----------------
  output$volc_g1_ui <- renderUI({
    req(checked()$ok)
    lv <- levels(checked()$class)
    selectInput("volc_g1", "Group 1 (numerator)", choices = lv, selected = lv[min(2, length(lv))])
  })
  output$volc_g2_ui <- renderUI({
    req(checked()$ok)
    lv <- levels(checked()$class)
    selectInput("volc_g2", "Group 2 (reference)", choices = lv, selected = lv[1])
  })
  output$volcano_notes <- renderUI({
    v <- volcano_res()
    if (!length(v$notes)) return(NULL)
    tags$div(class = "message-stack", lapply(v$notes, function(x) div(class = "alert alert-info", x)))
  })
  output$volcano_plot <- renderPlot(volcano_res()$plot)
  output$volcano_table <- renderDT({
    datatable(volcano_res()$table, options = list(scrollX = TRUE, pageLength = 10), rownames = FALSE)
  })
  output$download_volcano_csv <- download_csv("volcano_results.csv", function() volcano_res()$table)
  output$download_volcano_png <- download_plot_png("volcano_plot.png", function() volcano_res()$plot)
  output$download_volcano_svg <- download_plot_svg("volcano_plot.svg", function() volcano_res()$plot)

  output$posthoc_feature_ui <- renderUI({
    req(checked()$ok)
    av <- anova_res()
    selectInput("posthoc_feature", "Inspect post-hoc for feature", choices = av$table$Feature, selected = av$table$Feature[1])
  })
  output$anova_plot <- renderPlot(anova_res()$plot)
  output$anova_table <- renderDT({
    datatable(anova_res()$table, options = list(scrollX = TRUE, pageLength = 10), rownames = FALSE)
  })
  output$posthoc_table <- renderDT({
    req(input$posthoc_feature)
    ph <- run_posthoc_feature(normalized()$norm, checked()$class, input$posthoc_feature, method = input$anova_method %||% "anova")
    datatable(ph, options = list(dom = "t", paging = FALSE), rownames = FALSE)
  })
  output$download_anova_csv <- download_csv("anova_results.csv", function() anova_res()$table)
  output$download_anova_png <- download_plot_png("anova_overview.png", function() anova_res()$plot)

  output$inspector_feature_ui <- renderUI({
    req(checked()$ok)
    feats <- colnames(normalized()$norm)
    selectInput("inspector_feature", "Select metabolite / protein", choices = feats, selected = feats[1])
  })
  inspector_plot_obj <- reactive({
    req(input$inspector_feature)
    plot_feature_distribution(normalized()$norm, checked()$class, input$inspector_feature)
  })
  output$inspector_plot <- renderPlot(inspector_plot_obj())
  output$download_inspector_png <- download_plot_png("feature_distribution.png", inspector_plot_obj)
  output$download_inspector_svg <- download_plot_svg("feature_distribution.svg", inspector_plot_obj)

  # ---------------- Step 4 Outputs (PCA) ----------------
  output$pca_score <- renderPlot(pca_res()$score_plot)
  output$pca_biplot <- renderPlot(pca_res()$biplot)
  output$pca_scree <- renderPlot(pca_res()$scree_plot)
  output$pca_loadings <- renderPlot(pca_res()$loading_plot)
  output$pca_scores_table <- renderDT(datatable(pca_res()$scores, options = list(scrollX = TRUE, pageLength = 8), rownames = FALSE))
  output$pca_loadings_table <- renderDT(datatable(pca_res()$loadings, options = list(scrollX = TRUE, pageLength = 8), rownames = FALSE))

  output$download_pca_scores_csv <- download_csv("pca_scores.csv", function() pca_res()$scores)
  output$download_pca_loadings_csv <- download_csv("pca_loadings.csv", function() pca_res()$loadings)
  output$download_pca_score_png <- download_plot_png("pca_score_plot.png", function() pca_res()$score_plot)
  output$download_pca_score_svg <- download_plot_svg("pca_score_plot.svg", function() pca_res()$score_plot)
  output$download_pca_biplot_png <- download_plot_png("pca_biplot.png", function() pca_res()$biplot, width = 8, height = 7)
  output$download_pca_biplot_svg <- download_plot_svg("pca_biplot.svg", function() pca_res()$biplot, width = 8, height = 7)
  output$download_pca_scree_png <- download_plot_png("pca_scree.png", function() pca_res()$scree_plot)
  output$download_pca_loadings_png <- download_plot_png("pca_loadings.png", function() pca_res()$loading_plot)

  # ---------------- Step 5 Outputs (PLS-DA / OPLS-DA) ----------------
  output$pls_messages <- renderUI({
    res <- pls_res()
    tags$div(
      class = "message-stack",
      div(class = "alert alert-info", sprintf("Active engine: %s", res$engine)),
      if (length(res$notes)) lapply(res$notes, function(x) div(class = "alert alert-warning", x))
    )
  })
  output$pls_score <- renderPlot(pls_res()$score_plot)
  output$pls_vip <- renderPlot(pls_res()$vip_plot)
  output$pls_splot <- renderPlot(pls_res()$splot)
  output$pls_permutation <- renderPlot(pls_res()$permutation_plot)
  output$pls_overview <- renderPlot(pls_res()$overview_plot)
  output$pls_overview_table <- renderDT(datatable(pls_res()$overview_table, options = list(dom = "t", paging = FALSE), rownames = FALSE))
  output$pls_scores_table <- renderDT(datatable(pls_res()$score_table, options = list(scrollX = TRUE, pageLength = 8), rownames = FALSE))
  output$pls_vip_table <- renderDT(datatable(pls_res()$vip_table, options = list(scrollX = TRUE, pageLength = 10), rownames = FALSE))

  output$download_pls_scores_csv <- download_csv("plsda_scores.csv", function() pls_res()$score_table)
  output$download_pls_vip_csv <- download_csv("plsda_vip.csv", function() pls_res()$vip_table)
  output$download_pls_splot_csv <- download_csv("plsda_splot.csv", function() pls_res()$splot_table)
  output$download_pls_score_png <- download_plot_png("plsda_score_plot.png", function() pls_res()$score_plot)
  output$download_pls_score_svg <- download_plot_svg("plsda_score_plot.svg", function() pls_res()$score_plot)
  output$download_pls_vip_png <- download_plot_png("plsda_vip.png", function() pls_res()$vip_plot)
  output$download_pls_splot_png <- download_plot_png("plsda_splot.png", function() pls_res()$splot)
  output$download_pls_perm_png <- download_plot_png("plsda_permutation.png", function() pls_res()$permutation_plot)

  # ---------------- Step 6 Outputs (Heatmap) ----------------
  output$heatmap_plot <- renderPlot({
    hm <- heatmap_res()
    if (!is.null(hm$pheatmap_obj)) {
      grid::grid.newpage()
      grid::grid.draw(hm$pheatmap_obj$gtable)
    } else {
      print(hm$ggplot_fallback)
    }
  })
  output$download_heatmap_csv <- download_csv("heatmap_matrix.csv", function() {
    hm <- heatmap_res()
    data.frame(Feature = rownames(hm$matrix), round(hm$matrix, 5), check.names = FALSE)
  })
  output$download_heatmap_features_csv <- download_csv("heatmap_selected_features.csv", function() heatmap_res()$feature_table)
  output$download_heatmap_png <- download_plot_png("heatmap.png", function() heatmap_res()$pheatmap_obj %||% heatmap_res()$ggplot_fallback, width = 10, height = 8)
  output$download_heatmap_svg <- download_plot_svg("heatmap.svg", function() heatmap_res()$pheatmap_obj %||% heatmap_res()$ggplot_fallback, width = 10, height = 8)

  # ---------------- Step 7 Outputs (Biomarkers AUROC) ----------------
  output$biomarker_gate <- renderUI({
    chk <- checked()
    if (!isTRUE(chk$ok)) return(div(class = "alert alert-warning", "Upload a valid dataset first."))
    div(class = "alert alert-info", "ROC/AUROC with 95% confidence intervals and stratified cross-validated biomarker panels run on the selected pair of classes.")
  })
  output$bio_pos_ui <- renderUI({
    req(checked()$ok)
    lv <- levels(checked()$class)
    selectInput("bio_pos", "Positive class", choices = lv, selected = lv[min(2, length(lv))])
  })
  output$bio_neg_ui <- renderUI({
    req(checked()$ok)
    lv <- levels(checked()$class)
    selectInput("bio_neg", "Reference (negative)", choices = lv, selected = lv[1])
  })
  output$bio_feature_ui <- renderUI({
    req(checked()$ok)
    feats <- colnames(normalized()$norm)
    selectInput("bio_feature", "Inspect ROC for feature", choices = feats, selected = feats[1])
  })
  output$bio_manual_panel_ui <- renderUI({
    req(checked()$ok)
    feats <- colnames(normalized()$norm)
    selectizeInput("bio_manual_panel", "Optional manual panel (>= 2)", choices = feats, multiple = TRUE, options = list(placeholder = "Auto top-K inside CV folds"))
  })

  output$bio_roc_plot <- renderPlot(biomarker_res()$roc_plot)
  output$bio_box_plot <- renderPlot(biomarker_res()$box_plot)
  output$bio_auc_plot <- renderPlot(biomarker_res()$auc_plot)
  output$bio_combined_plot <- renderPlot(biomarker_res()$combined_plot)
  output$bio_stability_table <- renderDT(datatable(biomarker_res()$panel_stability, options = list(pageLength = 10), rownames = FALSE))
  output$bio_auc_table <- renderDT(datatable(biomarker_res()$auc_table, options = list(scrollX = TRUE, pageLength = 10), rownames = FALSE))
  output$bio_combined_table <- renderDT(datatable(biomarker_res()$combined_table, options = list(scrollX = TRUE, pageLength = 10), rownames = FALSE))

  output$download_bio_auc_csv <- download_csv("biomarker_auroc_table.csv", function() biomarker_res()$auc_table)
  output$download_bio_roc_csv <- download_csv("biomarker_roc_curve.csv", function() biomarker_res()$roc_table)
  output$download_bio_combined_csv <- download_csv("biomarker_cv_panel_scores.csv", function() biomarker_res()$combined_table)
  output$download_bio_roc_png <- download_plot_png("biomarker_roc.png", function() biomarker_res()$roc_plot, width = 7, height = 6)
  output$download_bio_roc_svg <- download_plot_svg("biomarker_roc.svg", function() biomarker_res()$roc_plot, width = 7, height = 6)
  output$download_bio_box_png <- download_plot_png("biomarker_cutoff_boxplot.png", function() biomarker_res()$box_plot, width = 7, height = 6)
  output$download_bio_auc_png <- download_plot_png("biomarker_auc_ranking.png", function() biomarker_res()$auc_plot, width = 9, height = 7)
  output$download_bio_combined_png <- download_plot_png("biomarker_cv_panel_roc.png", function() biomarker_res()$combined_plot, width = 7.5, height = 6.5)

  # ---------------- Step 8 Outputs (Report & Reproducible R Script) ----------------
  output$report_summary_ui <- renderUI({
    chk <- checked()
    req(chk$ok)
    norm <- normalized()
    tags$div(
      class = "metric-card",
      h3("Active Analysis Configuration"),
      tags$ul(
        tags$li(tags$strong("Dataset: "), chk$upload_name %||% "Loaded table"),
        tags$li(tags$strong("Omics mode: "), chk$omics_type),
        tags$li(tags$strong("Dimensions after QC: "), sprintf("%d samples x %d features (%d classes)", nrow(chk$data), ncol(chk$data), nlevels(chk$class))),
        tags$li(tags$strong("Preprocessing: "), sprintf("impute=%s, norm=%s, transform=%s, scale=%s",
                                                        norm$params$impute_method, norm$params$row_norm,
                                                        norm$params$trans_norm, norm$params$scale_norm))
      )
    )
  })

  output$download_html_report <- downloadHandler(
    filename = function() sprintf("omics_report_%s.html", format(Sys.Date(), "%Y%m%d")),
    contentType = "text/html",
    content = function(file) {
      chk <- checked()
      norm <- normalized()
      html_txt <- generate_html_report(
        checked = chk,
        norm_res = norm,
        volcano_res = tryCatch(volcano_res(), error = function(e) NULL),
        pca_res = tryCatch(pca_res(), error = function(e) NULL),
        pls_res = tryCatch(pls_res(), error = function(e) NULL),
        heatmap_res = tryCatch(heatmap_res(), error = function(e) NULL),
        biomarker_res = tryCatch(biomarker_res(), error = function(e) NULL),
        brand = brand
      )
      writeLines(html_txt, con = file, useBytes = TRUE)
    }
  )

  output$download_r_script <- downloadHandler(
    filename = function() sprintf("omics_reproducible_%s.R", format(Sys.Date(), "%Y%m%d")),
    contentType = "text/plain",
    content = function(file) {
      chk <- checked()
      lv <- levels(chk$class)
      txt <- generate_reproducible_r_script(list(
        dataset_name = chk$upload_name,
        orientation = input$orientation,
        omics_type = input$omics_type,
        max_missing_pct = input$max_missing_pct,
        min_valid_per_group = input$min_valid_group,
        row_norm = input$row_norm,
        trans_norm = input$trans_norm,
        scale_norm = input$scale_norm,
        impute_method = input$impute_method,
        fc_threshold = input$fc_threshold,
        group1 = input$volc_g1 %||% lv[min(2, length(lv))],
        group2 = input$volc_g2 %||% lv[1],
        paired = input$paired,
        test_method = input$volc_method,
        p_threshold = input$p_threshold,
        pval_type = input$pval_type,
        pca_top_loadings = input$pca_top_loadings,
        pls_model_type = input$pls_model_type,
        pls_ncomp = input$pls_ncomp,
        pls_perm = input$pls_perm,
        heatmap_top_n = input$heatmap_top_n,
        heatmap_distance = input$heatmap_distance,
        heatmap_cluster = input$heatmap_cluster,
        heatmap_palette = input$heatmap_palette,
        heatmap_rank_by = input$heatmap_rank_by,
        heatmap_scale_rows = input$heatmap_scale_rows,
        bio_pos = input$bio_pos %||% lv[min(2, length(lv))],
        bio_neg = input$bio_neg %||% lv[1],
        bio_top_n = input$bio_top_n
      ))
      writeLines(txt, con = file, useBytes = TRUE)
    }
  )
}

shinyApp(ui, server)
