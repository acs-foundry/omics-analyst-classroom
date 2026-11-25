# OmicsAnalyst Classroom

**Open-source, Dockerized R/Shiny teaching platform for tabular proteomics and metabolomics statistical analysis.**

[![License: MIT](https://img.shields.io/badge/License-MIT-0F5C78.svg)](LICENSE)
[![R Shiny](https://img.shields.io/badge/R-Shiny%20%2B%20Bioconductor-0072B2.svg)](Dockerfile)
[![100% Offline Local](https://img.shields.io/badge/Privacy-100%25%20Offline%20Docker-009E73.svg)](#security--privacy)

Inspired by the guided workflows of **MetaboAnalyst** and **ProteoAnalyst**, **OmicsAnalyst Classroom** runs **100 % locally or on a university server** inside Docker with zero external font/CDN dependencies, zero data leaving the campus, and publication-ready PNG (300 DPI), SVG, CSV, reproducible HTML report, and standalone R script exports.

---

## Feature Coverage (Metabolomics & Proteomics)

| Module | Capabilities |
| :--- | :--- |
| **1. Upload & Data QC** | CSV (`,` or `;` auto-detected, dot or European decimal comma `,`), TSV/TXT (MaxQuant/Perseus/DIA-NN), Excel `.xlsx`; **Samples-in-rows** (MetaboAnalyst) or **Features-in-rows** (ProteoAnalyst) orientation; automatic linear vs `log2` scale detector; configurable `% NA` and per-group valid-value filters; Sample Missingness QC chart; 3 built-in one-click classroom datasets. |
| **2. Imputation & Normalization** | **5 imputation methods** (`1/5 min positive LoD`, **Perseus/ProteoAnalyst MinProb MNAR**, `median`, `kNN k=5`, `zero`); **6 sample normalizations** (`Median`, **PQN Dieterle 2006**, `Sum/TIC`, `Quantile`, `Reference feature`, `None`); transformations (`Log2`, `Log10`, `Sqrt`, `Cube root`); scalings (`Autoscaling`, `Pareto`, `Mean centering`, `Range`, `None`); **Before vs After** density & sample boxplot diagnostics. |
| **3. Univariate (Volcano & ANOVA)** | Pairwise **Volcano Plot** for 2-class or any selected pair in ≥3-class datasets; **Welch t-test**, **Student t-test**, **limma Empirical Bayes moderated t-test**, and **Mann-Whitney/Wilcoxon** (unpaired or paired); exact `log2FC` handling for both linear and pre-log2 proteomics inputs; multi-group **One-Way ANOVA / Kruskal-Wallis** with **Tukey HSD / Pairwise Wilcoxon** post-hoc; individual **Feature Inspector** (violin + boxplot + jitter). |
| **4. PCA & Biplot** | Always-centered PCA (`prcomp(center = TRUE)`), selectable PC axes (`PC1` vs `PC2`, `PC1` vs `PC3`, etc.), 95 % ellipses, optional sample labels, **Scree Plot with cumulative variance**, signed Loadings plot, and `ggrepel` Biplot. |
| **5. PLS-DA & OPLS-DA** | Multi-class **PLS-DA** (2+ groups) and 2-class **OPLS-DA** via Bioconductor `ropls` (with an exact pure-R NIPALS PLS-DA engine + Chong & Jun VIP + K-fold $Q^2$ + permutation test fallback); Score Plot, VIP plot (`VIP = 1.0` reference line), `ggrepel` S-Plot, ggplot2 Permutation Validation (`pR2Y`, `pQ2`), and model quality overview (`R2X`, `R2Y`, `Q2`). |
| **6. Clustered Heatmap** | Top-N feature selection by `t-test/ANOVA p-value`, `Variance`, or `|log2FC|`; Euclidean, Manhattan, Pearson, or Spearman distance; Ward D2, Complete, Average, or Single linkage; synchronized Okabe-Ito colorblind-safe class palette; optional row Z-scoring; PNG 300 DPI & SVG exports. |
| **7. Biomarkers (AUROC)** | Univariate **ROC / AUROC with 95 % CI** (DeLong via `pROC` / stratified bootstrap), Youden optimal cutoff displayed on the **original non-inverted scale**, Sensitivity/Specificity/PPV/NPV, AUC Ranking with 95 % CI error bars, and **Multivariate Biomarker Panel ROC with Stratified Cross-Validation** (refitting selection and weights strictly inside each fold to teach overfitting vs unbiased CV performance). |
| **8. Reproducible Exports** | One-click **Self-Contained Offline HTML Lab Report** (parameters, QC, tables, embedded figures) and **Standalone Reproducible R Script (`.R`)**, plus formula-injection-safe CSVs and 300 DPI PNG / vectorial SVG plots. |

---

## Quick Start (Local Laptop with Docker)

```bash
git clone https://github.com/acs-foundry/omics-analyst-classroom.git
cd omics-analyst-classroom
docker compose up --build
```

Open **`http://127.0.0.1:3838`** in your browser. Click any of the three built-in classroom datasets on Step 1 (**Metabolomics 2-group**, **Proteomics LFQ log2 with MNAR missingness**, or **Metabolomics 3-group**) to test the entire pipeline immediately.

---

## University Classroom Server Deployment (Multi-Student Concurrency)

A single R Shiny process is single-threaded. For a lab class of 30–60 simultaneous students, deploy the multi-worker Nginx stack included in [`docker-compose.university.yml`](docker-compose.university.yml):

```bash
cp .env.uax.example .env    # customize APP_TITLE, APP_INSTITUTION, APP_ACCENT_COLOR, UNIVERSITY_PORT
docker compose -f docker-compose.university.yml up -d --build
```

This starts **3 isolated non-root `shiny` worker containers** behind an Nginx reverse proxy with `ip_hash` sticky WebSocket routing, HTTP security headers, and resource limits (`mem_limit: 2g` per worker). For larger campuses (> 100 concurrent students), the same container image (`USER shiny`, port `3838`, built-in `HEALTHCHECK`) drops directly into **ShinyProxy**.

---

## Input Data Format

Two layouts are supported out of the box (CSV, TSV/TXT, or `.xlsx`):

1. **Samples in rows** *(MetaboAnalyst style, default)*:
   ```csv
   Sample,Class,Lactate,Alanine,Glucose
   S01,Control,12.1,8.2,94.1
   S02,Treated,18.4,10.9,76.4
   ```
2. **Features in rows** *(ProteoAnalyst / Perseus style)*:
   ```tsv
   Feature	P01	P02	P03	P04
   Class	Healthy	Healthy	Disease	Disease
   ALB	28.4	28.1	26.9	26.5
   CRP	19.2	19.5	22.1	21.8
   ```

European CSVs saved from Spanish/European Excel (semicolon `;` delimiter and decimal comma `,`) are detected and parsed automatically.

---

## Local Development & Automated Tests

```bash
# Run full statistical & security unit test suite
Rscript tests/run_tests.R

# Run Shiny app locally (without Docker)
Rscript -e "shiny::runApp('.', host='127.0.0.1', port=3838)"
```

The same test suite is also executed automatically during `docker build` and in GitHub Actions CI ([`.github/workflows/ci.yml`](.github/workflows/ci.yml)).

---

## Security & Privacy

- Runs **100 % offline** inside the container (zero Google Fonts, zero analytics, zero third-party network calls).
- Container executes as non-root **`USER shiny`** with `no-new-privileges:true` and configurable resource caps (`APP_MAX_UPLOAD_MB`, `APP_MAX_SAMPLES`, `APP_MAX_FEATURES`, `APP_MAX_PERMUTATIONS`).
- All CSV exports are sanitized against spreadsheet formula injection (`=`, `+`, `-`, `@`), and HTML reports escape all user-supplied labels via `htmltools::htmlEscape()`.
- Designed for **teaching and exploratory research**; clinical biomarker cutoffs require independent external validation.

## License

MIT License — see [`LICENSE`](LICENSE).
