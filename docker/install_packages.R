options(
  repos = c(CRAN = "https://cloud.r-project.org"),
  timeout = 1200
)

install_cran <- function(pkgs) {
  missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) {
    install.packages(missing, dependencies = c("Depends", "Imports", "LinkingTo"))
  }
}

install_bioc <- function(pkgs) {
  if (!requireNamespace("BiocManager", quietly = TRUE)) {
    install.packages("BiocManager")
  }
  options(repos = BiocManager::repositories())
  BiocManager::install(
    pkgs,
    ask = FALSE,
    update = FALSE,
    dependencies = c("Depends", "Imports", "LinkingTo")
  )
}

cran_pkgs <- c(
  "shiny",
  "DT",
  "ggplot2",
  "ggrepel",
  "pheatmap",
  "pROC",
  "readxl",
  "scales",
  "svglite",
  "htmltools",
  "base64enc",
  "jsonlite",
  "MASS",
  "igraph",
  "randomForest",
  "visNetwork",
  "testthat",
  "BiocManager"
)
install_cran(cran_pkgs)

bioc_pkgs <- c("preprocessCore", "limma", "ropls")
for (pkg in bioc_pkgs) {
  ok <- tryCatch({
    install_bioc(pkg)
    requireNamespace(pkg, quietly = TRUE)
  }, error = function(e) {
    message(sprintf("BiocManager install failed for %s: %s", pkg, conditionMessage(e)))
    FALSE
  })
  if (!ok) {
    message(sprintf("WARNING: Optional Bioconductor package '%s' unavailable; pure-R fallback will be used.", pkg))
  }
}

# Verify core packages are present (fail build early if missing)
core_required <- c("shiny", "DT", "ggplot2", "ggrepel", "pheatmap", "pROC", "readxl", "svglite")
missing_core <- core_required[!vapply(core_required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_core)) {
  stop("Core R packages failed to install: ", paste(missing_core, collapse = ", "))
}
cat("All core R packages installed successfully.\n")
