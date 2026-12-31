OA_LAYERS <- c("proteomica", "metabolomica", "transcriptomica", "microbioma",
               "bioensayo", "clinica", "imagen", "single_cell")
OA_DOMAINS <- c("oa", "la", "ma")
OA_ORGANISMS <- c(
  human = "human", humano = "human", homo_sapiens = "human",
  mouse = "mouse", raton = "mouse", "rat\u00f3n" = "mouse", mus_musculus = "mouse",
  pig = "pig", cerdo = "pig", porcine = "pig", sus_scrofa = "pig",
  rat = "rat", rata = "rat", rattus_norvegicus = "rat",
  other = "other", otro = "other"
)
OA_DATA_TIERS <- c("public_repository_l1", "internal_preclinical", "clinical_anon_l2")

#' Crea un proyecto de la familia Analyst (oa, la, ma)
#'
#' @param path Carpeta del proyecto (no debe contener ya un `project.yaml`).
#' @param organism `human`, `mouse`, `pig`, `rat` u `other` (y equivalentes en espanol).
#' @param sensitivity `internal` o `clinical`. Si es `NULL`, en proyectos `ma` es `clinical`; en otros se infiere
#'   de `data_tier` o de la capsula FW mas cercana (`public` se hereda como `internal`; un valor desconocido o
#'   ausente, como `clinical`).
#' @param data_tier Nivel de datos alineado con CraftBio KB v3 (`public_repository_l1`, `internal_preclinical` o
#'   `clinical_anon_l2`); opcional.
#' @param domain Dominio de la familia Analyst: `oa` (Omics), `la` (Lab/Preclinica) o `ma` (Med/Clinica).
#' @param kind `analysis` (por defecto) o `synthesis`: proyecto sin bloques que combina contrastes de otros proyectos
#'   (M9). Un proyecto de sintesis es siempre `oa` e `internal`; pedir `clinical` es un error.
#' @return Ruta normalizada del proyecto (invisible).
#' @export
oa_project_init <- function(path, organism, sensitivity = NULL, data_tier = NULL, domain = "oa",
                            kind = "analysis") {
  kind <- tolower(kind %||% "analysis")
  if (!kind %in% c("analysis", "synthesis")) {
    stop("kind no admitido: usa analysis o synthesis.", call. = FALSE)
  }
  if (identical(kind, "synthesis")) {
    if (identical(sensitivity, "clinical") || identical(data_tier, "clinical_anon_l2")) {
      stop("Un proyecto de s\u00edntesis es internal: no admite sensibilidad clinical (M9-20).", call. = FALSE)
    }
    sensitivity <- "internal"
    domain <- "oa"
  }
  org <- unname(OA_ORGANISMS[tolower(organism)])
  if (length(org) != 1L || is.na(org)) {
    stop("Organismo no admitido: usa human, mouse, pig, rat u other.", call. = FALSE)
  }
  domain <- match.arg(tolower(domain %||% "oa"), OA_DOMAINS)
  if (file.exists(file.path(path, "project.yaml"))) {
    stop("El proyecto ya existe: ", path, call. = FALSE)
  }
  if (!is.null(data_tier) && nzchar(data_tier)) {
    data_tier <- match.arg(data_tier, OA_DATA_TIERS)
    if (is.null(sensitivity)) {
      sensitivity <- if (identical(data_tier, "clinical_anon_l2")) "clinical" else "internal"
    }
  }
  if (is.null(sensitivity)) {
    sensitivity <- if (identical(domain, "ma")) "clinical" else inherit_sensitivity(path)
  }
  sensitivity <- match.arg(sensitivity, c("internal", "clinical"))
  if (is.null(data_tier) || !nzchar(data_tier)) {
    data_tier <- if (identical(sensitivity, "clinical")) "clinical_anon_l2" else "internal_preclinical"
  }
  for (d in c("inputs", "data", "metadata", "runs")) {
    dir.create(file.path(path, d), recursive = TRUE, showWarnings = FALSE)
  }
  project <- list(
    omics_analyst = 1L, domain = domain, organism = org, sensitivity = sensitivity, data_tier = data_tier,
    created = format(Sys.Date()), blocks = structure(list(), names = character(0))
  )
  if (identical(kind, "synthesis")) project$kind <- "synthesis"
  write_project(path, project)
  write_yaml_strict(list(seed = 20261126L, steps = list()), file.path(path, "recipe.yaml"))
  invisible(normalizePath(path))
}

#' Lee el `project.yaml` de un proyecto
#' @param path Carpeta del proyecto.
#' @return Lista con el contenido.
#' @export
oa_read_project <- function(path) {
  f <- file.path(path, "project.yaml")
  if (!file.exists(f)) stop("No es un proyecto de Omics-analyst (falta project.yaml): ", path, call. = FALSE)
  y <- read_yaml_strict(f)
  if (is.null(y$blocks)) y$blocks <- structure(list(), names = character(0))
  y
}

write_project <- function(path, project) {
  tmp <- tempfile(tmpdir = path, fileext = ".yaml")
  write_yaml_strict(project, tmp)
  file.rename(tmp, file.path(path, "project.yaml"))
}

inherit_sensitivity <- function(path) {
  dir <- normalizePath(dirname(path), mustWork = FALSE)
  repeat {
    f <- file.path(dir, "project.json")
    if (file.exists(f)) {
      s <- tryCatch(jsonlite::read_json(f)$sensitivity, error = function(e) NULL)
      if (identical(s, "internal") || identical(s, "clinical")) return(s)
      if (identical(s, "public")) return("internal") # oa tiene dos niveles: public cabe en internal
      return("clinical")
    }
    parent <- dirname(dir)
    if (identical(parent, dir)) return("clinical")
    dir <- parent
  }
}

# YAML 1.1 lee y/n/yes/no/on/off como booleanos ("n" como id de paso se volvía FALSE). Aquí y, n, on y off son
# texto; true/false y yes/no (lo que escribían versiones anteriores del motor) siguen siendo booleanos.
read_yaml_strict <- function(path) {
  keep <- function(x) {
    lx <- tolower(x)
    if (lx %in% c("true", "yes")) TRUE else if (lx %in% c("false", "no")) FALSE else x
  }
  yaml::read_yaml(path, handlers = list("bool#yes" = keep, "bool#no" = keep))
}

# Escribe YAML con booleanos true/false (el paquete yaml escribe yes/no por defecto).
write_yaml_strict <- function(x, file) {
  tf <- function(v) {
    out <- ifelse(v, "true", "false")
    class(out) <- "verbatim"
    out
  }
  yaml::write_yaml(x, file, handlers = list(logical = tf))
}
