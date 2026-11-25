# Entrypoint loader for the modular OmicsAnalyst Classroom analysis engine.
# Resolves paths relative to the project root so tests, scripts, and Shiny share one codebase.

.omics_source_dir <- function() {
  if (dir.exists("R")) return("R")
  if (dir.exists("../R")) return("../R")
  if (dir.exists("../../R")) return("../../R")
  stop("Could not locate 'R/' directory.")
}

local({
  r_dir <- .omics_source_dir()
  modules <- c(
    "utils.R",
    "io_validation.R",
    "preprocessing.R",
    "univariate.R",
    "multivariate.R",
    "biomarkers.R",
    "functional.R",
    "reporting.R"
  )
  for (m in modules) {
    source(file.path(r_dir, m), local = FALSE)
  }
})
