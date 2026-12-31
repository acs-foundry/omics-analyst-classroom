import type { AnalysisSpec } from "../components/AnalysisPage";

const PTYPE: [string, string][] = [["true", "FDR"], ["false", "Raw"]];

export const SPECS: Record<string, AnalysisSpec> = {
  foldchange: {
    title: "Fold Change Analysis",
    help: "Compara la media de dos grupos (B / A). En datos en escala log se calcula como diferencia de medias. Las features que superan el umbral se marcan como significativas.",
    stepId: "foldchange", module: "fold_change", result: "fc", view: "index", y: "log2fc", yLabel: "log2(FC)", figure: "fold_change",
    fields: [
      { key: "group_a", label: "Group A (reference)", type: "group", defaultIndex: 0 },
      { key: "group_b", label: "Group B", type: "group", defaultIndex: 1 },
      { key: "threshold", label: "Fold change threshold", type: "number", default: 2, step: 0.1, min: 1 },
    ],
    tableColumns: ["feature_id", "fc", "log2fc"], sortBy: "log2fc", sortDesc: true,
  },
  ttest: {
    title: "T-tests",
    help: "Contraste de dos grupos para cada feature. Welch no asume varianzas iguales; Wilcoxon es la alternativa no paramétrica. Los p se ajustan por FDR (Benjamini-Hochberg).",
    stepId: "ttest", module: "ttest", result: "ttest", view: "index", y: "log10p", yLabel: "-log10(p)", figure: "ttest",
    fields: [
      { key: "group_a", label: "Group A", type: "group", defaultIndex: 0 },
      { key: "group_b", label: "Group B", type: "group", defaultIndex: 1 },
      { key: "method", label: "Analysis type", type: "select", options: [["welch", "Welch's t-test (unequal variance)"], ["student", "Student's t-test (equal variance)"], ["wilcoxon", "Wilcoxon rank-sum (non-parametric)"]], default: "welch" },
      { key: "threshold", label: "P-value threshold", type: "number", default: 0.05, step: 0.01, min: 0.0001, max: 1 },
      { key: "use_fdr", label: "Use FDR", type: "checkbox", default: true },
    ],
    tableColumns: ["feature_id", "statistic", "p.value", "fdr", "log10p"], sortBy: "p.value",
  },
  anova: {
    title: "One-way Analysis of Variance (ANOVA)",
    help: "Para tres o más grupos. ANOVA con post-hoc de Tukey HSD o Fisher LSD, o Kruskal-Wallis (no paramétrico) con Wilcoxon por pares. Las QC y los blancos no entran.",
    stepId: "anova", module: "anova", result: "anova", view: "index", y: "log10p", yLabel: "-log10(p)", figure: "anova",
    fields: [
      { key: "method", label: "Analysis type", type: "select", options: [["anova", "Parametric (ANOVA)"], ["kruskal", "Non-parametric (Kruskal-Wallis)"]], default: "anova" },
      { key: "posthoc", label: "Post-hoc analysis", type: "select", options: [["tukey", "Tukey's HSD"], ["fisher", "Fisher's LSD"]], default: "tukey" },
      { key: "threshold", label: "Adjusted p-value (FDR) cutoff", type: "number", default: 0.05, step: 0.01, min: 0.0001, max: 1 },
      { key: "top_boxplots", label: "Top post-hoc boxplots", type: "number", default: 6, step: 1, min: 0, max: 12 },
    ],
    tableColumns: ["feature_id", "statistic", "p.value", "fdr", "posthoc"], sortBy: "p.value",
  },
  ebamsam: {
    title: "SAM & EBAM (Significance Analysis / Empirical Bayes)",
    help: "Significance Analysis of Microarrays (SAM, permutaciones con delta) y Empirical Bayes Analysis (EBAM, probabilidad posterior) mediante siggenes. Compatible con 2 o más grupos.",
    stepId: "ebamsam", module: "ebam_sam", result: "results", summary: "summary", view: "static", figure: "sam_ebam",
    fields: [
      { key: "method", label: "Method", type: "select", options: [["sam", "SAM (Significance Analysis)"], ["ebam", "EBAM (Empirical Bayes)"]], default: "sam" },
      { key: "delta", label: "Delta (SAM, 0 = auto) or Posterior cutoff (EBAM)", type: "number", default: 0.5, step: 0.1, min: 0, max: 10 },
      { key: "n_perm", label: "Permutations", type: "number", default: 100, step: 50, min: 10, max: 1000 },
      { key: "top_n", label: "Top features plotted", type: "number", default: 20, step: 5, min: 5, max: 50 },
    ],
    tableColumns: ["feature_id", "stat", "p_value", "q_value", "posterior", "significant"], sortBy: "stat", sortDesc: true,
  },
  twofactor: {
    title: "Two-Factor / Time-Series Interaction (limma)",
    help: "Ajusta un modelo factorial ~ factor1 * factor2 (p. ej. tratamiento × tiempo o genotipo × dieta) con soporte opcional de medidas repetidas por sujeto (duplicateCorrelation) y gráficos de trayectorias.",
    stepId: "twofactor", module: "twofactor_timeseries", result: "interaction", view: "static", figure: "trajectories",
    fields: [
      { key: "factor1", label: "Factor 1 (primary)", type: "text", default: "group", placeholder: "group" },
      { key: "factor2", label: "Factor 2 / Time (empty = auto)", type: "text", default: "", placeholder: "time, sex, batch" },
      { key: "subject_col", label: "Subject / Pairing column (optional)", type: "text", default: "", placeholder: "subject_id" },
      { key: "fdr", label: "FDR cutoff", type: "number", default: 0.05, step: 0.01, min: 0.001, max: 1 },
      { key: "top_n", label: "Top trajectories plotted", type: "number", default: 6, step: 1, min: 1, max: 16 },
    ],
    tableColumns: ["feature_id", "F_interaction", "P.Value", "adj.P.Val", "max_abs_lfc", "significant"], sortBy: "P.Value",
  },
  multiomics: {
    title: "Multi-Omics Integration (DIABLO / MOFA2)",
    help: "Integra 2 o más bloques ómicos del proyecto sobre las muestras comunes mediante mixOmics DIABLO (supervisado) o MOFA2 / SVD multi-bloque (no supervisado).",
    stepId: "multiomics", module: "multiomics_integrate", result: "loadings", summary: "summary", view: "static", figure: "integration_scores", omitBlock: true, noFeatureView: true,
    fields: [
      { key: "method", label: "Integration method", type: "select", options: [["diablo", "DIABLO (mixOmics::block.splsda)"], ["mofa2", "MOFA2 / Multi-Block Latent Factors"]], default: "diablo" },
      { key: "n_comp", label: "Components / Factors", type: "number", default: 2, step: 1, min: 2, max: 5 },
      { key: "keep_x", label: "Features per block (DIABLO)", type: "number", default: 15, step: 5, min: 3, max: 100 },
      { key: "design_corr", label: "Cross-block design weight", type: "number", default: 0.1, step: 0.1, min: 0, max: 1 },
    ],
    tableColumns: ["block", "feature_id", "comp1", "comp2", "abs_comp1"], sortBy: "abs_comp1", sortDesc: true,
  },
  metaboanalystr: {
    title: "MetaboAnalystR 4.3 Local Cross-Check",
    help: "Ejecuta MetaboAnalystR 4.3 en un subproceso R aislado y compara p-valores univariantes y varianza PCA contra Omics Analyst para verificar concordancia.",
    stepId: "metaboanalystr", module: "metaboanalystr_crosscheck", result: "comparison", view: "static", figure: "concordance", noFeatureView: true,
    fields: [
      { key: "norm_scale", label: "Scaling compared", type: "select", options: [["AutoNorm", "Auto-scaling (z-score)"], ["ParetoNorm", "Pareto scaling"], ["NULL", "None"]], default: "AutoNorm" },
    ],
    tableColumns: ["metric", "omics_analyst", "metaboanalystr", "spearman_r", "max_abs_diff", "status"], sortBy: "max_abs_diff",
  },
  correlations: {
    title: "Correlation Analysis",
    help: "Mapa de calor de correlaciones entre las features más variables (o entre muestras), ordenado por clustering jerárquico.",
    stepId: "correlations", module: "correlations", result: "correlation", view: "heatmap", figure: "correlation",
    fields: [
      { key: "target", label: "Correlations between", type: "select", options: [["features", "Features"], ["samples", "Samples"]], default: "features" },
      { key: "method", label: "Distance measure", type: "select", options: [["pearson", "Pearson r"], ["spearman", "Spearman rank correlation"], ["kendall", "Kendall rank correlation"]], default: "pearson" },
      { key: "top_n", label: "Top features (IQR)", type: "number", default: 100, step: 1, min: 2, max: 500 },
    ],
    tableColumns: ["feature_id", "other", "r"], sortBy: "r", sortDesc: true,
  },
  patternhunter: {
    title: "PatternHunter",
    help: "Busca las features que más se correlacionan con una feature de interés o con un patrón por grupos (p. ej. A:1,B:2,C:3 para una tendencia creciente). Vacío = orden de los grupos.",
    stepId: "patternhunter", module: "pattern_hunter", result: "pattern", view: "bars", figure: "pattern",
    fields: [
      { key: "feature", label: "Feature of interest", type: "text", default: "", placeholder: "vacío = usar patrón" },
      { key: "pattern", label: "Predefined pattern", type: "text", default: "", placeholder: "A:1,B:2,C:3" },
      { key: "method", label: "Distance measure", type: "select", options: [["pearson", "Pearson r"], ["spearman", "Spearman rank correlation"], ["kendall", "Kendall rank correlation"]], default: "pearson" },
      { key: "top_n", label: "Top features", type: "number", default: 25, step: 1, min: 5, max: 200 },
    ],
    tableColumns: ["feature_id", "r", "p.value", "fdr"], sortBy: "r", sortDesc: true,
  },
  dendrogram: {
    title: "Hierarchical Clustering: Dendrogram",
    help: "Agrupa las muestras por similitud. Las muestras de un mismo grupo deberían quedar juntas; las QC, apiñadas.",
    stepId: "dendrogram", module: "dendrogram", result: "tree", view: "static", figure: "dendrogram", noFeatureView: true,
    fields: [
      { key: "distance", label: "Distance measure", type: "select", options: [["euclidean", "Euclidean"], ["pearson", "Pearson"], ["spearman", "Spearman"]], default: "euclidean" },
      { key: "method", label: "Clustering algorithm", type: "select", options: [["ward.D2", "Ward"], ["average", "Average"], ["complete", "Complete"], ["single", "Single"]], default: "ward.D2" },
    ],
    tableColumns: ["sample_id", "group", "order"], sortBy: "order",
  },
  heatmap: {
    title: "Hierarchical Clustering: Heatmaps",
    help: "Mapa de calor de las features más significativas (ANOVA), con clustering de muestras y features. La figura de publicación (ComplexHeatmap) está en las descargas.",
    stepId: "heatmap", module: "heatmap", result: "heatmap", view: "matrix", figure: "heatmap",
    fields: [
      { key: "top_n", label: "Top features (ANOVA)", type: "number", default: 50, step: 1, min: 5, max: 2000 },
      { key: "distance", label: "Distance measure", type: "select", options: [["euclidean", "Euclidean"], ["pearson", "Pearson"], ["spearman", "Spearman"]], default: "euclidean" },
      { key: "method", label: "Clustering algorithm", type: "select", options: [["ward.D2", "Ward"], ["average", "Average"], ["complete", "Complete"], ["single", "Single"]], default: "ward.D2" },
      { key: "scale_rows", label: "Standardize features (z-score)", type: "checkbox", default: true },
      { key: "cluster_samples", label: "Cluster samples", type: "checkbox", default: true },
    ],
    tableColumns: [], sortBy: "value",
  },
  kmeans: {
    title: "K-means Clustering",
    help: "Agrupa las features en k patrones de variación entre muestras. Cada panel muestra el perfil mediano del clúster con las muestras ordenadas por grupo.",
    stepId: "kmeans", module: "kmeans", result: "clusters", view: "static", figure: "kmeans",
    fields: [{ key: "k", label: "Number of clusters", type: "number", default: 3, step: 1, min: 2, max: 20 }],
    tableColumns: ["feature_id", "cluster"], sortBy: "cluster",
  },
  som: {
    title: "Self Organizing Map (SOM)",
    help: "Red neuronal no supervisada que organiza las features en una rejilla de patrones (x × y).",
    stepId: "som", module: "som", result: "clusters", view: "static", figure: "som",
    fields: [
      { key: "xdim", label: "X dimension", type: "number", default: 3, step: 1, min: 1, max: 6 },
      { key: "ydim", label: "Y dimension", type: "number", default: 3, step: 1, min: 1, max: 6 },
    ],
    tableColumns: ["feature_id", "cluster"], sortBy: "cluster",
  },
  randomforest: {
    title: "Random Forest",
    help: "Clasificador por consenso de árboles. El error OOB (out-of-bag) estima el error con muestras no usadas en cada árbol; la importancia es la pérdida de precisión al permutar cada feature.",
    stepId: "randomforest", module: "random_forest", result: "importance", view: "static", figure: "rf_importance", summary: "summary",
    fields: [
      { key: "ntree", label: "Number of trees", type: "number", default: 500, step: 50, min: 50, max: 5000 },
      { key: "mtry", label: "Predictors per split (0 = auto)", type: "number", default: 0, step: 1, min: 0, max: 1000 },
    ],
    tableColumns: ["feature_id", "MeanDecreaseAccuracy"], sortBy: "MeanDecreaseAccuracy", sortDesc: true,
  },
  svm: {
    title: "Support Vector Machine (SVM)",
    help: "SVM lineal con validación cruzada repetida y estratificada. El autoescalado y la selección de features (top k) se ajustan dentro de cada pliegue, para que la accuracy y la AUC no estén infladas.",
    stepId: "svm", module: "svm", result: "importance", view: "static", figure: "svm_importance", summary: "summary",
    fields: [
      { key: "folds", label: "CV folds", type: "number", default: 5, step: 1, min: 2, max: 20 },
      { key: "repeats", label: "Repeats", type: "number", default: 3, step: 1, min: 1, max: 50 },
      { key: "top_k", label: "Top features per fold (0 = all)", type: "number", default: 0, step: 1, min: 0, max: 5000 },
    ],
    tableColumns: ["feature_id", "importance"], sortBy: "importance", sortDesc: true,
  },
  elasticnet: {
    title: "Elastic Net",
    help: "Regresión logística penalizada (alpha 0 = ridge, 1 = lasso) con validación cruzada anidada: lambda se elige dentro de cada pliegue de entrenamiento.",
    stepId: "elasticnet", module: "elastic_net", result: "importance", view: "static", figure: "enet_importance", summary: "summary",
    fields: [
      { key: "alpha", label: "Alpha", type: "number", default: 0.5, step: 0.1, min: 0, max: 1 },
      { key: "folds", label: "CV folds", type: "number", default: 5, step: 1, min: 2, max: 20 },
      { key: "repeats", label: "Repeats", type: "number", default: 3, step: 1, min: 1, max: 50 },
      { key: "top_k", label: "Top features per fold (0 = all)", type: "number", default: 0, step: 1, min: 0, max: 5000 },
    ],
    tableColumns: ["feature_id", "importance"], sortBy: "importance", sortDesc: true,
  },
  libqc: {
    title: "Library size and quality",
    help: "Tamaño de librería y genes detectados por muestra, y MDS (distancias entre muestras con los genes más variables). Una muestra con librería muy pequeña o alejada en el MDS merece revisión.",
    stepId: "libqc", module: "library_qc", result: "libraries", view: "static", figure: "mds", noFeatureView: true,
    fields: [{ key: "top_mds", label: "Top genes for MDS", type: "number", default: 500, step: 50, min: 50, max: 5000 }],
    tableColumns: ["sample_id", "group", "library_size", "detected"], sortBy: "library_size",
  },
  mbfilter: {
    title: "Data filtering",
    help: "Como en MicrobiomeAnalyst: quita los taxones con pocos conteos (conteo mínimo en una fracción de muestras, o media/mediana) y, opcionalmente, los de menor varianza. Los conteos se conservan alineados para los métodos de abundancia diferencial.",
    stepId: "filter", module: "filter_prevalence", result: "kept", view: "static", figure: "", noFeatureView: true,
    fields: [
      { key: "method", label: "Low count filter", type: "select", options: [["prevalence", "Prevalence in samples"], ["mean", "Mean abundance"], ["median", "Median abundance"]], default: "prevalence" },
      { key: "min_count", label: "Minimum count", type: "number", default: 4, step: 1, min: 0 },
      { key: "prevalence", label: "Prevalence (fraction of samples)", type: "number", default: 0.2, step: 0.05, min: 0, max: 1 },
      { key: "variance", label: "Low variance filter", type: "select", options: [["iqr", "Inter-quartile range"], ["sd", "Standard deviation"], ["cv", "Coefficient of variation"], ["none", "None"]], default: "iqr" },
      { key: "variance_pct", label: "Percentage to remove", type: "number", default: 10, step: 5, min: 0, max: 90 },
    ],
    tableColumns: ["feature_id", "kept", "reason"], sortBy: "reason", sortDesc: true,
  },
  mbnorm: {
    title: "Data normalization",
    help: "Rarefacción (con la semilla del paso), escalado TSS (abundancia relativa) y transformación CLR o log. La diversidad alfa usa los conteos (rarefactados si eliges rarefacción); ANCOM-BC2, MaAsLin 3, ALDEx2 y LEfSe usan siempre los conteos originales.",
    stepId: "norm", module: "norm_microbiome", result: "libraries", view: "static", figure: "", noFeatureView: true,
    fields: [
      { key: "rarefy", label: "Rarefy to the minimum library size", type: "checkbox", default: false },
      { key: "scaling", label: "Data scaling", type: "select", options: [["none", "None"], ["tss", "Total sum scaling (relative abundance)"]], default: "none" },
      { key: "transform", label: "Data transformation", type: "select", options: [["none", "None"], ["clr", "Centered log-ratio (CLR)"], ["log", "log2(x + 1)"]], default: "none" },
    ],
    tableColumns: ["sample_id", "library_size", "kept"], sortBy: "library_size",
  },
  stackedbar: {
    title: "Stacked bar / area plot",
    help: "Composición taxonómica relativa por muestra o por grupo en el rango elegido; los taxones menos abundantes se agrupan en Other.",
    stepId: "stackedbar", module: "taxa_composition", result: "composition", view: "static", figure: "stacked", noFeatureView: true,
    fields: [
      { key: "rank", label: "Taxonomic level", type: "select", options: [["Phylum", "Phylum"], ["Class", "Class"], ["Order", "Order"], ["Family", "Family"], ["Genus", "Genus"], ["Species", "Species"], ["feature", "Feature (ASV/OTU)"]], default: "Phylum" },
      { key: "top_n", label: "Top taxa shown", type: "number", default: 10, step: 1, min: 3, max: 30 },
      { key: "by", label: "Merge samples", type: "select", options: [["sample", "Per sample"], ["group", "By group (mean)"]], default: "sample" },
    ],
    tableColumns: ["unit", "group", "taxon", "abundance"], sortBy: "abundance", sortDesc: true,
  },
  rarefaction: {
    title: "Rarefaction curves",
    help: "Riqueza observada frente a la profundidad de secuenciación por muestra. Una curva que no llega a meseta indica que la muestra está poco secuenciada.",
    stepId: "rarefaction", module: "qc_depth_rarefaction", result: "depth", view: "static", figure: "rarefaction", noFeatureView: true,
    fields: [],
    tableColumns: ["sample_id", "group", "library_size", "observed"], sortBy: "library_size",
  },
  alpha: {
    title: "Alpha diversity",
    help: "Riqueza y diversidad dentro de cada muestra (Observed, Chao1, Shannon, Simpson) con el contraste entre grupos (Wilcoxon con dos grupos, Kruskal-Wallis con más). Usa conteos; si rarefactaste, los rarefactados.",
    stepId: "alpha", module: "div_alpha", result: "tests", view: "static", figure: "alpha", noFeatureView: true,
    fields: [
      { key: "test", label: "Statistical test", type: "select", options: [["auto", "Automatic"], ["kruskal", "Kruskal-Wallis"], ["wilcoxon", "Wilcoxon (2 groups)"], ["anova", "ANOVA"]], default: "auto" },
    ],
    tableColumns: ["measure", "test", "statistic", "p", "q"], sortBy: "p",
  },
  beta: {
    title: "Beta diversity",
    help: "Distancias entre muestras (Bray-Curtis, Jaccard o Aitchison) en PCoA o NMDS, con PERMANOVA para el grupo y betadisper para comprobar que la dispersión es parecida.",
    stepId: "beta", module: "div_beta", result: "permanova", view: "static", figure: "ordination", noFeatureView: true,
    fields: [
      { key: "distance", label: "Distance", type: "select", options: [["bray", "Bray-Curtis"], ["jaccard", "Jaccard"], ["aitchison", "Aitchison (CLR)"]], default: "bray" },
      { key: "ordination", label: "Ordination", type: "select", options: [["pcoa", "PCoA"], ["nmds", "NMDS"]], default: "pcoa" },
      { key: "permutations", label: "Permutations", type: "number", default: 999, step: 100, min: 99, max: 99999 },
    ],
    tableColumns: ["term", "Df", "R2", "F", "p"], sortBy: "p",
  },
  ancombc2: {
    title: "ANCOM-BC2",
    help: "Abundancia diferencial con corrección del sesgo composicional (ANCOM-BC2). Compara cada grupo con la referencia; los taxones que no superan el análisis de sensibilidad al pseudoconteo se marcan.",
    stepId: "ancombc2", module: "da_ancombc2", result: "de", view: "static", figure: "volcano",
    fields: [
      { key: "reference", label: "Reference group (empty = first)", type: "text", default: "", placeholder: "Ctrl" },
      { key: "prv_cut", label: "Prevalence cut-off", type: "number", default: 0.1, step: 0.05, min: 0, max: 1 },
      { key: "pseudo_sens", label: "Pseudo-count sensitivity analysis", type: "checkbox", default: true },
    ],
    tableColumns: ["feature_id", "contrast", "logFC", "P.Value", "adj.P.Val", "passed_ss"], sortBy: "P.Value",
  },
  maaslin3: {
    title: "MaAsLin 3",
    help: "Modelos de abundancia (TSS + log) y de prevalencia por separado (MaAsLin 3). Aquí se muestra la abundancia; la prevalencia se descarga en CSV.",
    stepId: "maaslin3", module: "da_maaslin3", result: "de", view: "static", figure: "volcano",
    fields: [
      { key: "reference", label: "Reference group (empty = first)", type: "text", default: "", placeholder: "Ctrl" },
      { key: "normalization", label: "Normalization", type: "select", options: [["TSS", "TSS"], ["CLR", "CLR"], ["NONE", "None"]], default: "TSS" },
    ],
    tableColumns: ["feature_id", "contrast", "logFC", "P.Value", "adj.P.Val"], sortBy: "P.Value",
  },
  aldex2: {
    title: "ALDEx2",
    help: "Diferencias en CLR estimadas por Monte Carlo (ALDEx2): Welch y Wilcoxon con su FDR y tamaño del efecto. Compara cada grupo con la referencia.",
    stepId: "aldex2", module: "da_aldex2", result: "de", view: "static", figure: "volcano",
    fields: [
      { key: "reference", label: "Reference group (empty = first)", type: "text", default: "", placeholder: "Ctrl" },
      { key: "mc_samples", label: "Monte Carlo samples", type: "number", default: 128, step: 64, min: 16, max: 1024 },
    ],
    tableColumns: ["feature_id", "contrast", "logFC", "effect", "P.Value", "adj.P.Val"], sortBy: "P.Value",
  },
  lefse: {
    title: "LEfSe",
    help: "Biomarcadores por Kruskal-Wallis, Wilcoxon y análisis discriminante lineal (LDA). Las barras indican en qué grupo está enriquecido cada taxón.",
    stepId: "lefse", module: "da_lefser", result: "lefse", view: "static", figure: "lda",
    fields: [
      { key: "reference", label: "Reference group (empty = first)", type: "text", default: "", placeholder: "Ctrl" },
      { key: "lda_threshold", label: "LDA score threshold", type: "number", default: 2, step: 0.5, min: 0 },
    ],
    tableColumns: ["feature_id", "contrast", "lda"], sortBy: "lda", sortDesc: true,
  },
  mlnested: {
    title: "Classification models with nested cross-validation",
    help: "Modelos de clasificación (glmnet, Random Forest, SVM o xgboost) evaluados con validación cruzada anidada: la CV interna elige los hiperparámetros y la externa mide el rendimiento sin optimismo. El escalado y la selección de variables se aprenden dentro de cada pliegue. Al final se ajusta el modelo con todas las muestras para explicarlo con SHAP.",
    stepId: "mlnested", module: "ml_nested_cv", result: "importance", summary: "summary", view: "static", figure: "roc",
    fields: [
      { key: "group_a", label: "Group A (reference)", type: "group", defaultIndex: 0 },
      { key: "group_b", label: "Group B (positive class)", type: "group", defaultIndex: 1 },
      { key: "model", label: "Model", type: "select", options: [["glmnet", "Elastic net (glmnet)"], ["ranger", "Random Forest (ranger)"], ["svm", "SVM (RBF kernel)"], ["xgboost", "Gradient boosting (xgboost)"]], default: "glmnet" },
      { key: "outer_folds", label: "Outer folds", type: "number", default: 5, step: 1, min: 2, max: 20 },
      { key: "outer_repeats", label: "Outer repeats", type: "number", default: 1, step: 1, min: 1, max: 50 },
      { key: "inner_folds", label: "Inner folds (tuning)", type: "number", default: 5, step: 1, min: 2, max: 20 },
      { key: "grid_size", label: "Hyperparameter grid size", type: "number", default: 10, step: 1, min: 1, max: 100 },
      { key: "top_k", label: "Features selected per fold (0 = all)", type: "number", default: 50, step: 10, min: 0 },
    ],
    tableColumns: ["feature_id", "selection_freq", "importance"], sortBy: "selection_freq", sortDesc: true,
  },
  mlshap: {
    title: "Model explanation (SHAP)",
    help: "Contribución de cada variable a la predicción de cada muestra en el modelo final (SHAP). TreeSHAP exacto para xgboost (escala log-odds) y Kernel SHAP para el resto (escala de probabilidad). Necesita antes «Nested CV models».",
    stepId: "mlshap", module: "ml_shap", result: "importance", summary: "summary", view: "static", figure: "beeswarm", parent: "mlnested",
    fields: [
      { key: "bg_n", label: "Background samples (Kernel SHAP)", type: "number", default: 50, step: 10, min: 10, max: 500 },
      { key: "top_n", label: "Features shown", type: "number", default: 15, step: 1, min: 5, max: 50 },
    ],
    tableColumns: ["feature_id", "mean_abs_shap"], sortBy: "mean_abs_shap", sortDesc: true,
  },
  mldiag: {
    title: "Calibration and learning curve",
    help: "Calibración de las probabilidades fuera de pliegue (pendiente 1 e intercepto 0 = bien calibrado; Brier) y curva de aprendizaje: rendimiento al entrenar con fracciones crecientes de las muestras. Necesita antes «Nested CV models».",
    stepId: "mldiag", module: "ml_diagnostics", result: "calibration", summary: "calibration_summary", view: "static", figure: "calibration", parent: "mlnested", noFeatureView: true,
    fields: [
      { key: "bins", label: "Calibration bins", type: "number", default: 5, step: 1, min: 3, max: 20 },
      { key: "repeats", label: "Learning-curve repeats", type: "number", default: 5, step: 1, min: 1, max: 50 },
    ],
    tableColumns: ["bin", "mean_predicted", "observed", "n"], sortBy: "bin",
  },
  power: {
    title: "Power analysis",
    help: "Potencia media y número esperado de hallazgos frente al tamaño de cada grupo, controlando la FDR. Con efectos observados se usan las g de Hedges entre dos grupos de tus datos (en estudios pequeños suelen estar infladas); con efectos supuestos, el tamaño del efecto y la proporción de variables con efecto.",
    stepId: "power", module: "ml_power", result: "curve", view: "static", figure: "power", noFeatureView: true,
    fields: [
      { key: "mode", label: "Effect sizes", type: "select", options: [["observed", "Observed in these data"], ["assumed", "Assumed"]], default: "observed" },
      { key: "group_a", label: "Group A", type: "group", defaultIndex: 0 },
      { key: "group_b", label: "Group B", type: "group", defaultIndex: 1 },
      { key: "d_min", label: "Minimum |g| counted as a true effect", type: "number", default: 0.5, step: 0.1, min: 0 },
      { key: "effect", label: "Assumed effect size (Cohen's d)", type: "number", default: 1, step: 0.1, min: 0.1 },
      { key: "prop_true", label: "Assumed proportion of true effects", type: "number", default: 0.05, step: 0.01, min: 0, max: 1 },
      { key: "fdr", label: "FDR", type: "number", default: 0.05, step: 0.01, min: 0.001, max: 0.5 },
      { key: "n_max", label: "Maximum samples per group", type: "number", default: 30, step: 5, min: 3 },
    ],
    tableColumns: ["n_per_group", "alpha", "avg_power", "expected_discoveries", "n_true"], sortBy: "n_per_group",
  },
  assoc: {
    title: "Omics-clinical association",
    help: "Correlación (Spearman o Pearson) entre puntuaciones de paneles o features y variables clínicas, opcionalmente parcial (ajustada por covariables), con IC por bootstrap y FDR. Un panel es la media de las z de sus proteínas o genes (una feature por gen). Escribe los paneles como «Nombre: Gen1, Gen2, Gen3» separados por punto y coma.",
    stepId: "assoc", module: "assoc_clinical", result: "association", view: "static", figure: "heatmap", noFeatureView: true,
    fields: [
      { key: "panels", label: "Panels (Name: gene, gene; Name2: gene, …)", type: "text", default: "", placeholder: "Lipogenesis: Fasn, Acaca, Scd1; Iron: Fth1, Ftl1" },
      { key: "features", label: "Single features (comma separated)", type: "text", default: "" },
      { key: "variables", label: "Clinical variables (comma separated; empty = all numeric)", type: "text", default: "" },
      { key: "covariates", label: "Adjust for (comma separated)", type: "text", default: "" },
      { key: "method", label: "Correlation", type: "select", options: [["spearman", "Spearman"], ["pearson", "Pearson"]], default: "spearman" },
      { key: "n_boot", label: "Bootstrap resamples (0 = no CI)", type: "number", default: 2000, step: 500, min: 0, max: 10000 },
    ],
    toParams: (v) => {
      const list = (s: unknown) => String(s ?? "").split(",").map((x) => x.trim()).filter(Boolean);
      const panels: Record<string, string[]> = {};
      String(v.panels ?? "").split(";").map((x) => x.trim()).filter(Boolean).forEach((p) => {
        const [name, genes] = p.split(":");
        if (name && genes) panels[name.trim()] = list(genes);
      });
      return { panels, features: list(v.features), variables: list(v.variables), covariates: list(v.covariates), method: v.method, n_boot: v.n_boot };
    },
    tableColumns: ["trait", "variable", "n", "rho", "ci_low", "ci_high", "p", "q"], sortBy: "p",
  },
  decontinuous: {
    title: "Continuous exposure model (limma)",
    help: "Asocia cada feature (en escala log) con una variable continua de clínica o diseño (p. ej. fibrosis %, eGFR, concentración, puntuación), ajustando por covariables y opcionalmente bloqueando medidas repetidas (duplicateCorrelation).",
    stepId: "decontinuous", module: "de_continuous", result: "de", summary: "model", view: "static", figure: "volcano",
    fields: [
      { key: "exposure", label: "Continuous exposure column", type: "text", default: "", placeholder: "ej. eGFR, fibrosis_pct" },
      { key: "scale", label: "Effect scale", type: "select", options: [["sd", "Per 1 SD of exposure"], ["unit", "Per 1 unit of exposure"]], default: "sd" },
      { key: "covariates", label: "Covariates (comma separated)", type: "text", default: "", placeholder: "edad, sexo" },
      { key: "block_by", label: "Blocking factor (optional)", type: "text", default: "", placeholder: "pairing" },
      { key: "fdr", label: "FDR cutoff", type: "number", default: 0.05, step: 0.01, min: 0.001, max: 1 },
    ],
    toParams: (v) => ({
      exposure: String(v.exposure ?? "").trim(),
      scale: v.scale,
      covariates: String(v.covariates ?? "").split(",").map((x) => x.trim()).filter(Boolean),
      block_by: String(v.block_by ?? "").trim(),
      fdr: Number(v.fdr ?? 0.05),
    }),
    tableColumns: ["feature_id", "logFC", "CI.L", "CI.R", "t", "P.Value", "adj.P.Val"], sortBy: "P.Value",
  },
  mladded: {
    title: "Added value over clinical model (Nested CV)",
    help: "Evalúa si la ómica aporta mejora real de AUC (ΔAUC + IC bootstrap por paciente) sobre un modelo clínico basal, entrenando ambos en exactamente las mismas particiones anidadas y sin penalizar las variables clínicas.",
    stepId: "mladded", module: "ml_added_value", result: "by_repeat", summary: "summary", view: "static", figure: "", noFeatureView: true,
    fields: [
      { key: "clinical", label: "Clinical variables (comma separated)", type: "text", default: "", placeholder: "edad, sexo, creatinina" },
      { key: "group_a", label: "Group A (reference)", type: "group", defaultIndex: 0 },
      { key: "group_b", label: "Group B (positive class)", type: "group", defaultIndex: 1 },
      { key: "alpha", label: "Elastic Net alpha (1 = lasso)", type: "number", default: 0.5, step: 0.1, min: 0, max: 1 },
      { key: "outer_folds", label: "Outer folds", type: "number", default: 5, step: 1, min: 2, max: 20 },
      { key: "outer_repeats", label: "Outer repeats", type: "number", default: 5, step: 1, min: 1, max: 50 },
      { key: "n_boot", label: "Bootstrap resamples", type: "number", default: 2000, step: 500, min: 100, max: 10000 },
    ],
    toParams: (v) => ({
      clinical: String(v.clinical ?? "").split(",").map((x) => x.trim()).filter(Boolean),
      group_a: String(v.group_a ?? ""),
      group_b: String(v.group_b ?? ""),
      alpha: Number(v.alpha ?? 0.5),
      outer_folds: Number(v.outer_folds ?? 5),
      outer_repeats: Number(v.outer_repeats ?? 5),
      n_boot: Number(v.n_boot ?? 2000),
    }),
    tableColumns: ["repeat", "auc_base", "auc_full", "delta_auc"], sortBy: "repeat",
  },
};
void PTYPE;
