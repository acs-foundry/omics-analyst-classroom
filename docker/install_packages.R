# Use the CRAN repository configured by the base image (rocker/shiny:4.4.2 ships a
# frozen Posit Package Manager snapshot with Ubuntu binaries): fast and reproducible.
# Do not point it at cloud.r-project.org (source builds, moving versions).
options(timeout = 1200)

# Detect installed packages WITHOUT loading them: requireNamespace() would load the
# image's old dependency versions (rlang, lifecycle...) into this session and the
# newly installed ones would then clash with them.
is_installed <- function(pkgs) pkgs %in% rownames(installed.packages())

install_cran <- function(pkgs) {
  missing <- pkgs[!is_installed(pkgs)]
  if (length(missing)) {
    install.packages(missing, dependencies = c("Depends", "Imports", "LinkingTo"))
  }
}

install_bioc <- function(pkgs) {
  if (!is_installed("BiocManager")) {
    install.packages("BiocManager")
  }
  # Keep the image's CRAN snapshot; only add the Bioconductor repositories.
  options(repos = BiocManager::repositories(site_repository = character()))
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
    is_installed(pkg)
  }, error = function(e) {
    message(sprintf("BiocManager install failed for %s: %s", pkg, conditionMessage(e)))
    FALSE
  })
  if (!ok) {
    message(sprintf("WARNING: Optional Bioconductor package '%s' unavailable; pure-R fallback will be used.", pkg))
  }
}

# Verify core packages in a FRESH R process (fail build early if missing), printing the
# real load error of each package.
core_required <- c("shiny", "DT", "ggplot2", "ggrepel", "pheatmap", "pROC", "readxl", "svglite")
check_code <- paste0(
  "pkgs <- c(", paste(sprintf("'%s'", core_required), collapse = ","), "); ",
  "bad <- 0L; for (p in pkgs) { r <- tryCatch({ loadNamespace(p); NULL }, error = function(e) conditionMessage(e)); ",
  "if (!is.null(r)) { bad <- bad + 1L; cat(sprintf('FAILED %s: %s\\n', p, r)) } }; ",
  "quit(status = if (bad) 1L else 0L)"
)
status <- system2(file.path(R.home("bin"), "Rscript"), c("-e", shQuote(check_code)))
if (status != 0L) {
  stop("Core R packages failed to install or load (see errors above).")
}
cat("All core R packages installed successfully.\n")
