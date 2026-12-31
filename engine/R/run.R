# Ejecutor de recetas. Las funciones `core_*` son autocontenidas (solo base R y paquetes llamados con `::`): se
# copian tal cual en `commands.R` para que un run se reproduzca sin Omics-analyst (regla 14 de la SPEC).

# Sube cuando cambia lo que el núcleo guarda en el estado de cada paso (invalida la caché).
CORE_KEY_VERSION <- "core-3"

CORE_FUNCTIONS <- c("core_read_dataset", "core_exec_step", "core_write_results", "core_sort_keys",
                    "core_canonical_json", "core_step_seed", "read_yaml_strict")

#' Ejecuta la receta de un proyecto y crea un run inmutable
#'
#' @param project Carpeta del proyecto.
#' @param recipe Ruta de la receta (por defecto, `recipe.yaml` del proyecto).
#' @param motivo Texto obligatorio si la receta está congelada y ha cambiado.
#' @param allow_direct_web Solo para la API web local (`oa serve`): permite ejecutar proyectos clínicos sin
#'   `FW_RESULTS`. La CLI y el MCP mantienen `FALSE`.
#' @return Ruta del run creado.
#' @export
oa_run_recipe <- function(project, recipe = file.path(project, "recipe.yaml"), motivo = NULL,
                          allow_direct_web = FALSE) {
  project <- normalizePath(project)
  proj <- oa_read_project(project)
  has_fw <- nzchar(Sys.getenv("FW_RESULTS"))
  entry_point <- if (isTRUE(allow_direct_web)) "web" else if (has_fw) "fw_run" else "direct"
  if (identical(proj$sensitivity, "clinical") && !isTRUE(allow_direct_web) && !has_fw) {
    stop("Proyecto con datos cl\u00ednicos: ejec\u00fatalo dentro de fw run.", call. = FALSE)
  }
  rec <- read_yaml_strict(recipe)
  recipe_sha <- digest::digest(file = recipe, algo = "sha256")
  confirmatory <- FALSE
  if (!is.null(proj$frozen)) {
    if (identical(proj$frozen$sha256, recipe_sha)) {
      confirmatory <- TRUE
    } else if (is.null(motivo) || !nzchar(motivo)) {
      stop("La receta est\u00e1 congelada y ha cambiado: indica un motivo (--motivo) para ejecutarla.", call. = FALSE)
    }
  }
  plan <- plan_recipe(rec)
  kb <- NULL
  if (any(vapply(plan, function(st) isTRUE(st$module$uses_kb), logical(1)))) {
    kb <- oa_kb_info(file.path(project, ".oa_cache"))
    if (identical(kb$version, "classroom-1.1.0")) {
      old_cl_kb <- getOption("oac.classroom_kb")
      options(oac.classroom_kb = kb$path)
      on.exit(options(oac.classroom_kb = old_cl_kb), add = TRUE)
    }
    for (i in seq_along(plan)) {
      # solo la huella: la semilla y la caché no dependen de dónde esté la KB (la ruta va al manifiesto)
      if (isTRUE(plan[[i]]$module$uses_kb)) plan[[i]]$params$kb <- list(sha256 = kb$sha256)
    }
  }
  for (i in seq_along(plan)) {
    # T55: la huella del fichero de conjuntos locales entra en la clave y la semilla del paso (como la de la KB)
    gf <- plan[[i]]$params$gene_sets_file
    if (is.character(gf) && length(gf) == 1L && nzchar(trimws(gf)) && basename(trimws(gf)) == trimws(gf)) {
      gf_path <- file.path(project, "inputs", trimws(gf))
      if (file.exists(gf_path)) plan[[i]]$params$gene_sets_sha256 <- digest::digest(file = gf_path, algo = "sha256")
    }
  }
  style <- resolve_style(rec$style)
  v <- oa_validate(project)
  if (!v$valid) {
    types <- vapply(v$issues, `[[`, "", "type")
    detail <- vapply(v$issues[startsWith(types, "synthesis_")], `[[`, "", "message") # M9: dice qu\u00e9 fila falla
    stop("El proyecto no es v\u00e1lido; ejecuta oa validate: ", paste(unique(types), collapse = ", "),
         if (length(detail)) paste0(" (", paste(detail, collapse = " "), ")"), call. = FALSE)
  }
  seed <- as.integer(rec$seed %||% 20261126L)
  # M9-19: en un proyecto de s\u00edntesis la clave incluye inputs/ y la huella de los runs de origen
  external <- if (identical(proj$kind, "synthesis")) synth_external_inputs(project, rec) else NULL
  # T60: cada paso meta_de recibe la huella de sus fuentes calculada ahora y para si el parquet cambia entre medias
  for (i in seq_along(plan)) {
    if (!is.null(external) && identical(plan[[i]]$module$id, "meta_de")) {
      mf <- plan[[i]]$params$manifest_file %||% OA_SYNTH_DEFAULT_MANIFEST
      src <- Filter(function(s) identical(s$manifest, mf) && is.null(s$module), external$sources)
      plan[[i]]$params$sources_sha256 <- stats::setNames(lapply(src, `[[`, "sha256"),
                                                         vapply(src, `[[`, "", "contrast_id"))
    }
    # T68: la huella de las tablas, del project.yaml y del run de cada celda entra en la clave del paso
    if (!is.null(external) && identical(plan[[i]]$module$id, "evidence_matrix")) {
      cf <- plan[[i]]$params$cells_file %||% OA_EVID_DEFAULT_CELLS
      src <- Filter(function(s) identical(s$manifest, cf) && identical(s$module, "evidence_matrix"), external$sources)
      cell_sha <- function(s) {
        list(genes = s$sha256_genes, per_cohort = s$sha256_per_cohort, provenance = s$sha256_provenance,
             project_yaml = s$sha256_project_yaml, run_manifest = s$sha256_run_manifest)
      }
      plan[[i]]$params$sources_sha256 <- stats::setNames(lapply(src, cell_sha), vapply(src, `[[`, "", "cell_id"))
    }
  }
  data_key <- data_sha256(project, proj, external)
  started <- Sys.time()
  run_id <- paste0(format(started, "%Y%m%d-%H%M%S"), "-", substr(digest::digest(list(recipe_sha, data_key,
                                                                                    as.numeric(started))), 1, 6))
  run_dir <- file.path(project, "runs", run_id)
  dir.create(file.path(run_dir, "results"), recursive = TRUE)
  file.copy(recipe, file.path(run_dir, "recipe.yaml"))
  if (!is.null(kb$provenance)) file.copy(kb$provenance, file.path(run_dir, "kb_provenance.json"))
  cache_dir <- file.path(project, ".oa_cache")
  dir.create(cache_dir, showWarnings = FALSE)
  log_con <- file(file.path(run_dir, "log.jsonl"), open = "w")
  on.exit(close(log_con), add = TRUE)
  log_line <- function(...) {
    writeLines(jsonlite::toJSON(list(time = format(Sys.time(), "%FT%T"), ...), auto_unbox = TRUE), log_con)
  }
  notify_progress(event = "run_start", run_id = run_id, total = length(plan))
  dataset <- core_read_dataset(project)
  states <- list(dataset = list(ds = dataset, key = data_key))
  steps_out <- list()
  local_sets <- list()
  packages <- c("nanoparquet", "yaml", "jsonlite", "digest")
  for (st in plan) {
    t0 <- Sys.time()
    input <- states[[st$input]]
    key <- digest::digest(list(st$module$id, st$module$version, st$module$run_sha256, st$params, input$key, seed,
                               CORE_KEY_VERSION), algo = "sha256")
    step_seed <- core_step_seed(seed, st$module$id, st$params, input$key)
    cache_file <- file.path(cache_dir, paste0(key, ".rds"))
    cached <- file.exists(cache_file)
    if (cached) {
      res <- readRDS(cache_file)
    } else {
      res <- core_exec_step(st$module$run, input$ds, st$params, step_seed, st$id, st$module$id)
      saveRDS(res, cache_file)
    }
    if (!is.null(res$local_sets)) local_sets[[st$id]] <- res$local_sets
    outputs <- core_write_results(res$results, file.path(run_dir, "results"), st$id)
    figures <- render_figures(st$module, res$results, st$params,
                              c(style, list(clinical = !identical(proj$sensitivity, "internal"))), run_dir, st$id)
    if (length(res$extra_figures)) {
      fig_dir <- file.path(run_dir, "figures")
      dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)
      for (ef_name in names(res$extra_figures)) {
        safe_nm <- gsub("[^A-Za-z0-9_.-]", "_", basename(ef_name))
        dest_nm <- paste0(st$id, "__", safe_nm)
        writeBin(res$extra_figures[[ef_name]], file.path(fig_dir, dest_nm))
        key_nm <- sub("\\.[^.]+$", "", safe_nm)
        figures[[key_nm]] <- unique(c(figures[[key_nm]], file.path("figures", dest_nm)))
      }
    }
    artifacts <- list()
    if (length(res$artifacts)) {
      art_dir <- file.path(run_dir, "artifacts")
      dir.create(art_dir, recursive = TRUE, showWarnings = FALSE)
      for (ar_name in names(res$artifacts)) {
        safe_nm <- gsub("[^A-Za-z0-9_.-]", "_", basename(ar_name))
        dest_nm <- paste0(st$id, "__", safe_nm)
        writeBin(res$artifacts[[ar_name]], file.path(art_dir, dest_nm))
        artifacts[[ar_name]] <- file.path("artifacts", dest_nm)
      }
    }
    states[[st$id]] <- list(ds = res$ds, key = key)
    if (!identical(st$module$runtime, "python")) {
      packages <- union(packages, unlist(st$module$packages))
    }
    steps_out[[length(steps_out) + 1L]] <- list(
      id = st$id, module = st$module$id, version = st$module$version,
      validation = st$module$validation$status %||% "",
      input = st$input, params = st$params,
      seed = step_seed, cache_key = key, cached = cached, warnings = I(as.character(res$warnings)),
      duration_s = round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 3), outputs = outputs,
      figures = figures, artifacts = artifacts
    )
    log_line(step = st$id, module = st$module$id, cached = cached, warnings = length(res$warnings))
    notify_progress(event = "step_done", step = st$id, module = st$module$id, index = length(steps_out),
                    total = length(plan), cached = cached)
  }
  # T79/T78 (M11-13, M11-14): procedencia de Galaxy de los bloques importados desde salmon o galaxy_rma
  galaxy <- lapply(Filter(function(b) !is.null(b$galaxy), proj$blocks), `[[`, "galaxy")
  prep <- lapply(Filter(function(b) !is.null(b$prep), proj$blocks), `[[`, "prep") # T85 (M13-4): DADA2
  # T55 (M9-11): huella de los conjuntos locales, junto a la de la KB
  if (length(local_sets) || length(galaxy) || length(prep)) {
    pf <- file.path(run_dir, "kb_provenance.json")
    prov <- if (file.exists(pf)) jsonlite::read_json(pf) else list()
    if (length(local_sets)) prov$local_sets <- local_sets
    if (length(galaxy)) prov$galaxy <- galaxy
    if (length(prep)) prov$prep <- prep
    writeLines(jsonlite::toJSON(prov, auto_unbox = TRUE, pretty = TRUE, null = "null", digits = NA), pf)
  }
  manifest <- list(
    run_id = run_id, created = format(started, "%FT%T%z"), entry = entry_point,
    omics_analyst = as.character(utils::packageVersion("omicsanalyst")),
    recipe_sha256 = recipe_sha, data_sha256 = data_key,
    inputs = lapply(stats::setNames(proj$blocks, NULL), function(b) {
      c(list(source = b$source, sha256 = b$sha256), if (!is.null(b$validation)) list(validation = b$validation))
    }),
    seed = seed, style = style, confirmatory = confirmatory, motivo = motivo,
    kb = if (is.null(kb)) NULL else kb[c("path", "sha256", "version", "built_utc")],
    packages = package_versions(c("omicsanalyst", packages)), steps = steps_out
  )
  if (!is.null(external)) manifest$external_inputs <- external
  writeLines(jsonlite::toJSON(manifest, auto_unbox = TRUE, pretty = TRUE, null = "null", digits = NA),
             file.path(run_dir, "manifest.json"))
  write_commands(run_dir, plan, seed, data_key)
  log_line(event = "done", run = run_id)
  notify_progress(event = "run_done", run_id = run_id)
  run_dir
}

#' Congela la receta del proyecto (equivale a congelar el SAP del análisis)
#'
#' @param project Carpeta del proyecto.
#' @param recipe Ruta de la receta.
#' @return Hash SHA-256 congelado (invisible).
#' @export
oa_freeze <- function(project, recipe = file.path(project, "recipe.yaml")) {
  proj <- oa_read_project(project)
  plan_recipe(read_yaml_strict(recipe)) # una receta inválida no se congela
  sha <- digest::digest(file = recipe, algo = "sha256")
  history <- c(proj$frozen_history, list(list(sha256 = sha, date = format(Sys.time(), "%FT%T%z"))))
  proj$frozen <- list(sha256 = sha, date = format(Sys.time(), "%FT%T%z"))
  proj$frozen_history <- history
  write_project(project, proj)
  invisible(sha)
}

# Comprueba la receta y devuelve los pasos con módulo cargado y parámetros efectivos, en orden ejecutable.
plan_recipe <- function(rec) {
  steps <- rec$steps %||% list()
  if (!length(steps)) stop("La receta no tiene pasos.", call. = FALSE)
  ids <- vapply(steps, function(s) s$id %||% "", "")
  if (any(!grepl("^[A-Za-z][A-Za-z0-9_]*$", ids))) stop("Cada paso necesita un id alfanum\u00e9rico.", call. = FALSE)
  check_unique(ids, "ids de paso")
  known <- "dataset"
  out <- list()
  for (s in steps) {
    input <- s$input %||% "dataset"
    if (!input %in% known) {
      stop("El paso '", s$id, "' usa la entrada '", input, "', que no es un paso anterior.", call. = FALSE)
    }
    mod <- oa_module(s$module %||% "")
    out[[length(out) + 1L]] <- list(id = s$id, module = mod, input = input,
                                    params = oa_effective_params(mod, s$params))
    known <- c(known, s$id)
  }
  out
}

data_sha256 <- function(project, proj, external = NULL) {
  files <- sort(list.files(file.path(project, "data"), recursive = TRUE, full.names = TRUE))
  hashes <- vapply(files, digest::digest, "", file = TRUE, algo = "sha256")
  states <- lapply(proj$blocks, function(b) b$prior_state$proposed)
  key <- list(unname(hashes), basename(files), states)
  if (!is.null(external)) {
    key <- c(key, list(external)) # solo proyectos de s\u00edntesis (M9-19)
  } else {
    extra <- extra_inputs(project, proj)
    if (length(extra)) key <- c(key, list(list(inputs = extra))) # T64; sin extras la clave no cambia
  }
  digest::digest(key, algo = "sha256")
}

# T64: ficheros de inputs/ que no son el original de una importaci\u00f3n (los leen m\u00f3dulos la_/ma_ o llegan con
# add_input). Los originales importados no cuentan: lo que entra en la clave es data/, derivado de ellos.
extra_inputs <- function(project, proj) {
  in_dir <- file.path(project, "inputs")
  if (!dir.exists(in_dir)) return(list())
  v <- unlist(proj, use.names = TRUE)
  imported <- basename(as.character(v[grepl("(^|\\.)source$", names(v))]))
  rel <- sort(list.files(in_dir, recursive = TRUE))
  rel <- rel[!sub("/.*$", "", rel) %in% imported]
  lapply(rel, function(f) list(file = f, sha256 = digest::digest(file = file.path(in_dir, f), algo = "sha256")))
}

package_versions <- function(pkgs) {
  pkgs <- setdiff(unique(pkgs), c("base", "stats", "utils", "methods"))
  v <- lapply(pkgs, function(p) as.character(utils::packageVersion(p)))
  c(list(R = paste(R.version$major, R.version$minor, sep = ".")), stats::setNames(v, pkgs))
}

write_commands <- function(run_dir, plan, seed, data_key) {
  fun_src <- unlist(lapply(CORE_FUNCTIONS, function(f) {
    c(paste0(f, " <- ", paste(deparse(get(f, envir = asNamespace("omicsanalyst")), control = "useSource"),
                               collapse = "\n")), "")
  }))
  step_src <- unlist(lapply(plan, function(st) {
    if (identical(st$module$runtime, "python")) {
      return(c(sprintf("# --- paso %s (m\u00f3dulo Python %s %s; reproducir con oa run)", st$id, st$module$id,
                       st$module$version), ""))
    }
    c(sprintf("# --- paso %s (m\u00f3dulo %s %s)", st$id, st$module$id, st$module$version),
      sprintf("run_%s <- local({", st$id), st$module$run_source, "run", "})",
      sprintf("params <- %s", paste(deparse(st$params, control = c("keepNA", "keepInteger", "niceNames")),
                                     collapse = "\n")),
      sprintf("seed <- core_step_seed(%dL, %s, params, keys[[%s]])", seed, encodeString(st$module$id, quote = "\""),
              encodeString(st$input, quote = "\"")),
      sprintf("res <- core_exec_step(run_%s, states[[%s]], params, seed, %s, %s)", st$id,
              encodeString(st$input, quote = "\""), encodeString(st$id, quote = "\""),
              encodeString(st$module$id, quote = "\"")),
      sprintf("core_write_results(res$results, out, %s)", encodeString(st$id, quote = "\"")),
      sprintf("states[[%s]] <- res$ds", encodeString(st$id, quote = "\"")),
      sprintf("keys[[%s]] <- digest::digest(list(%s, %s, %s, params, keys[[%s]], %dL, %s), algo = \"sha256\")",
              encodeString(st$id, quote = "\""), encodeString(st$module$id, quote = "\""),
              encodeString(st$module$version, quote = "\""), encodeString(st$module$run_sha256, quote = "\""),
              encodeString(st$input, quote = "\""), seed, encodeString(CORE_KEY_VERSION, quote = "\"")),
      "")
  }))
  header <- c(
    "# commands.R: reproduce este run sin Omics-analyst. Requiere los paquetes R del manifiesto.",
    "# Uso: Rscript commands.R [carpeta_de_salida]   (por defecto, results_regen/ junto a este fichero)",
    "args <- commandArgs(trailingOnly = TRUE)",
    "here <- dirname(normalizePath(sub(\"^--file=\", \"\", grep(\"^--file=\", commandArgs(FALSE), value = TRUE)[1])))",
    "project <- normalizePath(file.path(here, \"..\", \"..\"))",
    "out <- if (length(args)) args[[1]] else file.path(here, \"results_regen\")",
    "dir.create(out, showWarnings = FALSE, recursive = TRUE)",
    ""
  )
  body <- c("states <- list(dataset = core_read_dataset(project))",
            sprintf("keys <- list(dataset = %s)", encodeString(data_key, quote = "\"")), "")
  writeLines(c(header, fun_src, body, step_src, "cat(\"Run reproducido en\", out, \"\\n\")"),
             file.path(run_dir, "commands.R"))
}

# ------------------------------------------------------------------ núcleo autocontenido (se copia en commands.R)

core_read_dataset <- function(project) {
  proj <- read_yaml_strict(file.path(project, "project.yaml"))
  rd <- function(f) as.data.frame(nanoparquet::read_parquet(f), stringsAsFactors = FALSE)
  blocks <- list()
  for (b in names(proj$blocks)) {
    dir <- file.path(project, "data", b)
    a <- rd(file.path(dir, "assay.parquet"))
    m <- as.matrix(a[-1])
    rownames(m) <- a$feature_id
    blocks[[b]] <- list(assay = m, features = rd(file.path(dir, "features.parquet")),
                        samples = rd(file.path(dir, "samples.parquet")), layer = proj$blocks[[b]]$layer,
                        prior_state = proj$blocks[[b]]$prior_state$proposed)
  }
  side <- function(n) {
    f <- file.path(project, "data", paste0(n, ".parquet"))
    if (file.exists(f)) rd(f) else NULL
  }
  in_dir <- file.path(project, "inputs")
  in_files <- if (dir.exists(in_dir)) sort(list.files(in_dir, full.names = TRUE)) else character(0)
  list(blocks = blocks, design = side("design"), clinical = side("clinical"), organism = proj$organism,
       domain = proj$domain %||% "oa", project_dir = project, inputs = in_files)
}

core_exec_step <- function(run_fn, ds, params, seed, step_id, module_id) {
  RNGkind("Mersenne-Twister", "Inversion", "Rejection")
  set.seed(seed)
  warnings <- character(0)
  ctx <- list(seed = seed, step_id = step_id, module_id = module_id,
              warn = function(msg) warnings <<- c(warnings, msg)) # nolint: undesirable_operator_linter.
  res <- run_fn(ds, params, ctx)
  out_ds <- if (is.null(res$ds)) ds else res$ds
  # las tablas con estadístico por feature (diferencial) quedan en el estado para los pasos siguientes
  for (name in names(res$results)) {
    df <- res$results[[name]]
    pcol <- intersect(c("P.Value", "p.value", "pvalue"), names(df))
    if (is.data.frame(df) && "feature_id" %in% names(df) && length(pcol)) {
      keep <- intersect(c("feature_id", "contrast", "logFC", "log2fc", "AveExpr", "t", "stat", "statistic", pcol[1],
                          "adj.P.Val", "FDR", "fdr"), names(df))
      out_ds$stats[[step_id]][[name]] <- df[keep]
    }
  }
  list(ds = out_ds, results = res$results, warnings = warnings,
       extra_figures = res$extra_figures, artifacts = res$artifacts, local_sets = res$local_sets)
}

core_write_results <- function(results, dir, step_id) {
  out <- list()
  for (name in names(results)) {
    df <- as.data.frame(results[[name]], stringsAsFactors = FALSE)
    keys <- intersect(c("feature_id", "contrast"), names(df))
    if (length(keys)) df <- df[do.call(order, unname(as.list(df[keys]))), , drop = FALSE]
    rownames(df) <- NULL
    f <- file.path(dir, paste0(step_id, "__", name, ".parquet"))
    nanoparquet::write_parquet(df, f)
    out[[name]] <- list(file = file.path("results", basename(f)), sha256 = digest::digest(file = f, algo = "sha256"))
  }
  out
}

core_sort_keys <- function(x) {
  if (is.list(x)) {
    if (!is.null(names(x))) x <- x[order(names(x))]
    x <- lapply(x, core_sort_keys)
  }
  x
}

core_canonical_json <- function(x) {
  as.character(jsonlite::toJSON(core_sort_keys(x), auto_unbox = TRUE, digits = NA, null = "null"))
}

core_step_seed <- function(global_seed, module_id, params, input_key) {
  h <- digest::digest(paste(global_seed, module_id, core_canonical_json(params), input_key, sep = "|"),
                      algo = "sha256", serialize = FALSE)
  strtoi(substr(h, 1, 7), base = 16L)
}

#' Feature view: valores de una feature por muestra, originales y tras el procesado
#'
#' @param project Carpeta del proyecto.
#' @param run_id Run del que se toma el estado procesado (el último paso de procesado del run).
#' @param feature_id Feature.
#' @return data.frame con `sample_id`, `group`, `original` y `normalized` (`NA` si no hay paso de procesado).
#' @export
oa_feature_view <- function(project, run_id, feature_id) {
  if (!grepl("^[0-9]{8}-[0-9]{6}-[0-9a-f]{6}$", run_id)) stop("Run no v\u00e1lido.", call. = FALSE)
  raw <- core_read_dataset(project)
  blk <- Filter(function(b) feature_id %in% rownames(b$assay), raw$blocks)
  if (!length(blk)) stop("No existe la feature ", feature_id, call. = FALSE)
  bname <- names(blk)[1]
  orig <- blk[[1]]$assay[feature_id, ]
  man <- jsonlite::read_json(file.path(project, "runs", run_id, "manifest.json"))
  proc <- Filter(function(s) s$id %in% c("edit", "filter", "mfilter", "missing", "norm"), man$steps)
  norm <- stats::setNames(rep(NA_real_, length(orig)), names(orig))
  if (length(proc)) {
    st <- readRDS(file.path(project, ".oa_cache", paste0(proc[[length(proc)]]$cache_key, ".rds")))$ds
    a <- st$blocks[[bname]]$assay
    if (feature_id %in% rownames(a)) norm[colnames(a)] <- a[feature_id, ]
  }
  g <- rep("", length(orig))
  if (!is.null(raw$design$group)) g <- raw$design$group[match(names(orig), raw$design$sample_id)]
  data.frame(sample_id = names(orig), group = g, original = unname(orig), normalized = unname(norm),
             stringsAsFactors = FALSE)
}

# ------------------------------------------------------------------ KB de PathCraft (solo lectura)

#' Localiza la KB de PathCraft y su procedencia
#'
#' @param cache_dir Carpeta donde guardar la huella calculada (para no recalcularla en cada run).
#' @return Lista con `path`, `sha256`, `version`, `built_utc` y `provenance` (ruta del JSON o NULL).
#' @export
oa_kb_info <- function(cache_dir = tempdir()) {
  prof <- oa_active_profile()
  if (!is.null(prof) && identical(prof$id, "classroom")) {
    env_kb <- trimws(Sys.getenv("OA_CLASSROOM_KB", ""))
    path <- if (nzchar(env_kb)) env_kb else system.file("classroom", "classroom_kb.sqlite", package = "omicsanalyst")
    if (!nzchar(path) || !file.exists(path)) {
      stop("No encuentro classroom_kb.sqlite (ejecuta scripts/build_classroom_kb.py).", call. = FALSE)
    }
    path <- normalizePath(path)
    sha <- digest::digest(file = path, algo = "sha256")
    return(list(path = path, sha256 = sha, provenance = NULL, version = "classroom-1.1.0", built_utc = NA_character_))
  }
  stop("En Classroom solo se usa classroom_kb.sqlite (OA_PROFILE=classroom).", call. = FALSE)
}

#' Comprueba una receta sin ejecutarla
#'
#' @param recipe Receta como lista (seed, style, steps) o ruta de un `recipe.yaml`.
#' @return Lista de pasos con su módulo, entrada y parámetros efectivos (con los valores por defecto).
#' @export
oa_check_recipe <- function(recipe) {
  rec <- if (is.character(recipe)) read_yaml_strict(recipe) else recipe
  plan <- plan_recipe(rec)
  resolve_style(rec$style)
  lapply(plan, function(st) list(id = st$id, module = st$module$id, input = st$input, params = st$params))
}
