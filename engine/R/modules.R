modules_dir <- function() {
  d <- system.file("modules", package = "omicsanalyst")
  if (!nzchar(d)) stop("No encuentro la carpeta de m\u00f3dulos del paquete.", call. = FALSE)
  d
}

py_runner_path <- function() {
  p <- system.file("py", "oa_py_runner.py", package = "omicsanalyst")
  if (!nzchar(p) || !file.exists(p)) {
    stop("No encuentro oa_py_runner.py dentro del paquete omicsanalyst.", call. = FALSE)
  }
  p
}

python_sci_bin <- function() {
  env_py <- Sys.getenv("OA_PYTHON_SCI", "")
  if (nzchar(env_py) && file.exists(env_py)) return(env_py)
  rt_base <- file.path(path.expand("~"), "Projects", "research", ".local", "runtimes")
  if (dir.exists(rt_base)) {
    cands <- sort(Sys.glob(file.path(rt_base, "python-scientific-*", "bin", "python")), decreasing = TRUE)
    cands <- cands[file.exists(cands)]
    if (length(cands)) return(cands[1])
  }
  py <- Sys.which("python3")
  if (!nzchar(py)) stop("No encuentro un int\u00e9rprete python3 para ejecutar m\u00f3dulos Python.", call. = FALSE)
  py
}

python_vision_bin <- function() {
  env_py <- Sys.getenv("OA_PYTHON_VISION", "")
  if (nzchar(env_py) && file.exists(env_py)) return(env_py)
  rt_base <- file.path(path.expand("~"), "Projects", "research", ".local", "runtimes")
  cand <- file.path(rt_base, "la-vision", "bin", "python")
  if (file.exists(cand)) return(cand)
  python_sci_bin()
}

vision_models_dir <- function() {
  env_d <- Sys.getenv("LA_VISION_MODELS_DIR", "")
  if (nzchar(env_d)) return(env_d)
  craft <- Sys.getenv("CRAFT_DATA_DIR", "")
  if (nzchar(craft)) return(file.path(craft, "models", "histology"))
  file.path(tempdir(), "la_vision_models")
}

# Carpetas de busqueda de modulos por precedencia: rutas externas > $CRAFT_DATA_DIR/analyst-modules > built-in.
# Con perfil activo solo existen los modulos del paquete (M16-1, M16-2).
module_search_dirs <- function() {
  if (!is.null(oa_active_profile())) return(modules_dir())
  dirs <- character(0)
  for (ev in c("ANALYST_MODULE_PATHS", "OA_MODULE_PATHS")) {
    raw <- Sys.getenv(ev, "")
    if (nzchar(raw)) dirs <- c(dirs, strsplit(raw, .Platform$path.sep, fixed = TRUE)[[1]])
  }
  craft <- Sys.getenv("CRAFT_DATA_DIR", "")
  if (nzchar(craft)) {
    base <- file.path(craft, "analyst-modules")
    dirs <- c(dirs, base, file.path(base, c("oa", "la", "ma")))
  }
  dirs <- c(dirs, modules_dir())
  dirs <- unique(dirs[nzchar(dirs) & dir.exists(dirs)])
  dirs
}

discover_module_dirs <- function() {
  builtin <- normalizePath(modules_dir(), mustWork = FALSE)
  found <- list()
  for (root in module_search_dirs()) {
    subs <- sort(list.dirs(root, full.names = FALSE, recursive = FALSE))
    subs <- subs[!startsWith(subs, "_") & !startsWith(subs, ".")]
    for (id in subs) {
      if (id %in% names(found)) next
      d <- file.path(root, id)
      if (file.exists(file.path(d, "module.yaml"))) {
        src <- if (identical(normalizePath(root, mustWork = FALSE), builtin)) "builtin" else "local"
        found[[id]] <- list(dir = d, source = src)
      }
    }
  }
  found[sort(names(found))]
}

normalize_module_meta <- function(y, dir, source = "builtin") {
  y$domain <- as.character(unlist(y$domain %||% "oa"))
  y$runtime <- tolower(as.character(y$runtime %||% "r"))
  y$python_env <- tolower(as.character(y$python_env %||% "default"))
  y$lifecycle <- tolower(as.character(y$lifecycle %||% "active"))
  if (is.null(y$validation)) {
    y$validation <- list(status = "", reference = "", report = "", date = "")
  } else {
    if (!is.list(y$validation) || is.null(names(y$validation))) {
      stop("Campo validation no v\u00e1lido en ", y$id %||% basename(dir),
           ": debe ser un mapeo con status (experimental|validated).", call. = FALSE)
    }
    raw_status <- y$validation$status
    if (!is.character(raw_status) || length(raw_status) != 1L || !nzchar(trimws(raw_status))) {
      stop("Estado de validaci\u00f3n no v\u00e1lido en ", y$id %||% basename(dir),
           ": status debe ser una cadena \u00fanica (experimental|validated).", call. = FALSE)
    }
    v_status <- tolower(trimws(raw_status))
    if (!v_status %in% c("experimental", "validated")) {
      stop("Estado de validaci\u00f3n no v\u00e1lido en ", y$id %||% basename(dir), ": ", v_status, call. = FALSE)
    }
    y$validation <- list(
      status = v_status,
      reference = as.character(y$validation$reference %||% ""),
      report = as.character(y$validation$report %||% ""),
      date = as.character(y$validation$date %||% "")
    )
  }
  y$replaced_by <- as.character(y$replaced_by %||% "")
  y$ui <- y$ui %||% list()
  y$dir <- dir
  y$source <- source
  y
}

#' Lista los modulos disponibles
#'
#' @param include_hidden Incluir modulos ocultos (de demostracion o pruebas).
#' @param domain Filtrar por dominio (`oa`, `la`, `ma`); vacio = todos.
#' @param include_experimental Incluir modulos con `lifecycle: experimental`.
#' @param include_deprecated Incluir modulos con `lifecycle: deprecated` o `retired`.
#' @return data.frame con `id`, `version`, `title`, `layers`, `domains`, `runtime`, `lifecycle`, `validation`,
#'   `replaced_by`, `section` y `source`.
#' @export
oa_modules <- function(include_hidden = FALSE, domain = "", include_experimental = FALSE,
                       include_deprecated = FALSE) {
  prof <- oa_active_profile()
  found <- discover_module_dirs()
  rows <- lapply(names(found), function(id) {
    if (!is.null(prof) && !(id %in% prof$modules)) return(NULL)
    info <- found[[id]]
    y <- normalize_module_meta(read_yaml_strict(file.path(info$dir, "module.yaml")), info$dir, info$source)
    if (isTRUE(y$hidden) && !include_hidden) return(NULL)
    if (nzchar(domain) && !(tolower(domain) %in% tolower(y$domain))) return(NULL)
    if (identical(y$lifecycle, "experimental") && !include_experimental) return(NULL)
    if (y$lifecycle %in% c("deprecated", "retired") && !include_deprecated) return(NULL)
    data.frame(
      id = y$id, version = y$version, title = y$title,
      layers = paste(unlist(y$layers), collapse = ","),
      domains = paste(y$domain, collapse = ","),
      runtime = y$runtime, lifecycle = y$lifecycle, validation = y$validation$status,
      replaced_by = y$replaced_by, section = as.character(y$ui$section %||% ""), source = y$source,
      stringsAsFactors = FALSE
    )
  })
  rows <- Filter(Negate(is.null), rows)
  if (!length(rows)) {
    return(data.frame(
      id = character(0), version = character(0), title = character(0), layers = character(0),
      domains = character(0), runtime = character(0), lifecycle = character(0), validation = character(0),
      replaced_by = character(0), section = character(0), source = character(0), stringsAsFactors = FALSE
    ))
  }
  do.call(rbind, rows)
}

exec_python_module <- function(mod_dir, mod_id, ds, params, ctx, python_env = "default") {
  td <- tempfile(paste0("oa_py_", mod_id, "_"))
  dir.create(file.path(td, "blocks"), recursive = TRUE)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)
  if (length(ds$blocks)) {
    for (b in names(ds$blocks)) {
      m <- ds$blocks[[b]]$assay
      df <- data.frame(feature_id = rownames(m), as.data.frame(m, check.names = FALSE), check.names = FALSE)
      utils::write.csv(df, file.path(td, "blocks", paste0(b, ".csv")), row.names = FALSE, na = "")
    }
  }
  if (is.data.frame(ds$design)) {
    utils::write.csv(ds$design, file.path(td, "design.csv"), row.names = FALSE, na = "")
  }
  if (is.data.frame(ds$clinical)) {
    utils::write.csv(ds$clinical, file.path(td, "clinical.csv"), row.names = FALSE, na = "")
  }
  meta <- list(
    organism = ds$organism %||% "human",
    domain = ds$domain %||% "oa",
    project_dir = ds$project_dir %||% "",
    inputs = as.character(ds$inputs %||% character(0))
  )
  writeLines(jsonlite::toJSON(meta, auto_unbox = TRUE, null = "null"), file.path(td, "dataset_meta.json"))
  models_d <- vision_models_dir()
  req <- list(
    seed = ctx$seed %||% 1L,
    step_id = ctx$step_id %||% mod_id,
    module_id = mod_id,
    project_dir = ds$project_dir %||% "",
    craft_data_dir = Sys.getenv("CRAFT_DATA_DIR", ""),
    models_dir = models_d,
    params = params
  )
  writeLines(jsonlite::toJSON(req, auto_unbox = TRUE, null = "null", digits = NA), file.path(td, "request.json"))
  py <- if (identical(python_env, "vision")) python_vision_bin() else python_sci_bin()
  runner <- py_runner_path()
  log_file <- file.path(td, "py.log")
  status <- suppressWarnings(system2(
    py,
    c(shQuote(runner), "--mode", "run", "--module-dir", shQuote(mod_dir), "--workdir", shQuote(td)),
    stdout = log_file, stderr = log_file
  ))
  resp_path <- file.path(td, "response.json")
  if (!file.exists(resp_path)) {
    err_txt <- if (file.exists(log_file)) {
      paste(utils::tail(readLines(log_file, warn = FALSE), 8), collapse = " ")
    } else {
      ""
    }
    stop("El m\u00f3dulo Python '", mod_id, "' fall\u00f3 (c\u00f3digo ", status, "): ", err_txt, call. = FALSE)
  }
  resp <- jsonlite::read_json(resp_path, simplifyVector = FALSE)
  if (!isTRUE(resp$ok)) {
    stop("Error en m\u00f3dulo Python '", mod_id, "': ", resp$error %||% "desconocido", call. = FALSE)
  }
  for (w in unlist(resp$warnings)) {
    if (nzchar(w)) ctx$warn(w)
  }
  res_tables <- list()
  for (nm in names(resp$results)) {
    f <- as.character(resp$results[[nm]])
    if (file.exists(f)) {
      res_tables[[nm]] <- utils::read.csv(f, stringsAsFactors = FALSE, check.names = FALSE)
    }
  }
  read_raw_map <- function(items) {
    out <- list()
    for (nm in names(items)) {
      f <- as.character(items[[nm]])
      if (file.exists(f)) {
        sz <- file.info(f)$size
        if (!is.na(sz) && sz > 0) out[[nm]] <- readBin(f, what = "raw", n = sz)
      }
    }
    out
  }
  extra_figs <- read_raw_map(resp$extra_figures %||% list())
  artifacts <- read_raw_map(resp$artifacts %||% list())
  list(ds = ds, results = res_tables, extra_figures = extra_figs, artifacts = artifacts)
}

#' Carga el contrato de un modulo (R o Python, built-in o local)
#'
#' @param id Identificador del modulo.
#' @return Lista con el contenido de `module.yaml`, `run` (la funcion), `run_source` y `run_sha256`.
#' @export
oa_module <- function(id) {
  if (!grepl("^[a-z][a-z0-9_]*$", id)) stop("Identificador de m\u00f3dulo no v\u00e1lido: ", id, call. = FALSE)
  profile_check_module(id)
  found <- discover_module_dirs()
  if (!id %in% names(found)) stop("No existe el m\u00f3dulo: ", id, call. = FALSE)
  dir <- found[[id]]$dir
  m <- normalize_module_meta(read_yaml_strict(file.path(dir, "module.yaml")), dir, found[[id]]$source)
  if (identical(m$lifecycle, "retired")) {
    rep_msg <- if (nzchar(m$replaced_by)) paste0(" Usa '", m$replaced_by, "' en su lugar.") else ""
    stop("El m\u00f3dulo '", id, "' est\u00e1 retirado (retired).", rep_msg, call. = FALSE)
  }
  dep_note <- if (identical(m$lifecycle, "deprecated")) {
    paste0("El modulo '", id, "' esta marcado como obsoleto (deprecated)",
           if (nzchar(m$replaced_by)) paste0("; sustituyelo por '", m$replaced_by, "'.") else ".")
  } else {
    ""
  }
  if (identical(m$runtime, "python")) {
    py_file <- file.path(dir, "run.py")
    if (!file.exists(py_file)) stop("El m\u00f3dulo Python ", id, " no tiene run.py.", call. = FALSE)
    src <- readLines(py_file, warn = FALSE)
    plot_py <- file.path(dir, "plot.py")
    hash_src <- if (file.exists(plot_py)) c(src, "# plot.py", readLines(plot_py, warn = FALSE)) else src
    m$run_source <- src
    m$run_sha256 <- digest::digest(paste(hash_src, collapse = "\n"), algo = "sha256", serialize = FALSE)
    mod_dir <- dir
    mod_id <- id
    py_env <- m$python_env %||% "default"
    m$run <- function(ds, params, ctx) {
      if (nzchar(dep_note)) ctx$warn(dep_note)
      exec_python_module(mod_dir, mod_id, ds, params, ctx, python_env = py_env)
    }
    return(m)
  }
  helper_files <- sort(list.files(file.path(modules_dir(), "_shared", "helpers"), pattern = "\\.R$", full.names = TRUE))
  helpers <- unlist(lapply(helper_files, readLines, warn = FALSE), use.names = FALSE)
  src <- c(helpers, "", readLines(file.path(dir, "run.R"), warn = FALSE))
  env <- new.env(parent = baseenv())
  eval(parse(text = src), envir = env)
  if (!is.function(env$run)) stop("El m\u00f3dulo ", id, " no define run().", call. = FALSE)
  raw_run <- env$run
  m$run <- if (nzchar(dep_note)) {
    function(ds, params, ctx) {
      ctx$warn(dep_note)
      raw_run(ds, params, ctx)
    }
  } else {
    raw_run
  }
  m$run_source <- src
  m$run_sha256 <- digest::digest(paste(src, collapse = "\n"), algo = "sha256", serialize = FALSE)
  m
}

#' Parametros efectivos de un paso: valida contra el JSON Schema del modulo y rellena los valores por defecto
#'
#' @param module Resultado de [oa_module()].
#' @param params Lista de parametros del paso.
#' @return Lista de parametros efectivos con las claves ordenadas.
#' @export
oa_effective_params <- function(module, params) {
  prof <- oa_active_profile()
  params <- params %||% list()
  params <- profile_apply_defaults(module$id, params, prof)
  schema <- module$params
  boxed <- params
  for (p in names(boxed)) {
    if (identical(schema$properties[[p]]$type, "array")) {
      v <- unlist(boxed[[p]])
      boxed[[p]] <- I(if (is.null(v)) character(0) else v) # una lista vacía sigue siendo un array
    }
  }
  json <- if (length(boxed)) jsonlite::toJSON(boxed, auto_unbox = TRUE, digits = NA) else "{}"
  validator <- jsonvalidate::json_validator(schema_json(schema), engine = "ajv")
  ok <- validator(json, verbose = TRUE)
  if (!ok) {
    errs <- attr(ok, "errors")
    extra <- errs$params$additionalProperty %||% rep(NA_character_, nrow(errs))
    detail <- paste0(ifelse(nzchar(errs$instancePath), paste0(errs$instancePath, " "), ""), errs$message,
                     ifelse(is.na(extra), "", paste0(" (", extra, ")")))
    stop("Par\u00e1metros no v\u00e1lidos para ", module$id, ": ", paste(detail, collapse = "; "), call. = FALSE)
  }
  for (p in names(schema$properties)) {
    if (is.null(params[[p]]) && !is.null(schema$properties[[p]]$default)) params[[p]] <- schema$properties[[p]]$default
  }
  profile_check_params(module$id, params, prof)
  params[order(names(params))]
}

# JSON del esquema conservando como arrays las claves que JSON Schema exige como tales (aunque tengan un elemento).
schema_json <- function(schema) {
  keep_arrays <- function(x) {
    if (!is.list(x)) return(x)
    if (is.null(names(x))) return(lapply(x, keep_arrays)) # oneOf, anyOf, allOf: lista de esquemas (M15-2)
    for (k in names(x)) {
      if (k %in% c("required", "enum", "type") && is.null(names(x[[k]])) && length(x[[k]]) > 1L ||
            k %in% c("required", "enum")) {
        x[[k]] <- I(unlist(x[[k]]))
      } else {
        x[[k]] <- keep_arrays(x[[k]])
      }
    }
    x
  }
  jsonlite::toJSON(keep_arrays(schema), auto_unbox = TRUE, digits = NA)
}

#' Contrato publico de un modulo (sin su codigo), para la web y el MCP
#'
#' @param id Identificador del modulo.
#' @return Lista con `id`, `version`, `title`, `layers`, `domain`, `runtime`, `lifecycle`, `validation`,
#'   `replaced_by`, `ui`, `params` (JSON Schema), `outputs`, `preconditions`, `citations` y `source`.
#' @export
oa_module_info <- function(id) {
  m <- oa_module(id)
  info <- m[c("id", "version", "title", "layers", "domain", "runtime", "lifecycle", "validation", "replaced_by", "ui",
              "params", "outputs", "preconditions", "citations", "source")]
  info$params <- profile_patch_schema(id, info$params)
  # Una sola cita llega del YAML como vector de longitud 1 y, al serializar con auto_unbox, saldria como cadena
  # suelta: la web (citations.join) y el MCP esperan siempre una lista.
  info$citations <- as.list(as.character(unlist(m$citations)))
  info
}

#' Catalogo completo de modulos para construir UI dinamica (Schema-Driven)
#'
#' @inheritParams oa_modules
#' @return Lista de contratos de modulo (`oa_module_info`).
#' @export
oa_catalog <- function(domain = "", include_experimental = FALSE, include_deprecated = FALSE) {
  tbl <- oa_modules(include_hidden = FALSE, domain = domain, include_experimental = include_experimental,
                    include_deprecated = include_deprecated)
  if (!nrow(tbl)) return(list())
  lapply(tbl$id, oa_module_info)
}

#' Recetas plantilla incluidas en el paquete
#'
#' @return data.frame con `id` y `title` (primera linea de comentario de la receta).
#' @export
oa_recipe_templates <- function() {
  prof <- oa_active_profile()
  files <- sort(list.files(system.file("recipes", package = "omicsanalyst"), pattern = "\\.yaml$", full.names = TRUE))
  if (!is.null(prof)) {
    files <- Filter(function(f) profile_recipe_ok(read_yaml_strict(f), prof), files)
  }
  if (!length(files)) {
    return(data.frame(id = character(0), title = character(0), stringsAsFactors = FALSE))
  }
  title <- vapply(files, function(f) sub("^#\\s*", "", readLines(f, n = 1L, warn = FALSE)), "")
  data.frame(id = sub("\\.yaml$", "", basename(files)), title = unname(title), stringsAsFactors = FALSE)
}

#' Lee una receta plantilla
#'
#' @param id Identificador (nombre del fichero sin `.yaml`).
#' @return La receta como lista.
#' @export
oa_recipe_template <- function(id) {
  prof <- oa_active_profile()
  if (!grepl("^[a-z][a-z0-9_]*$", id)) stop("Identificador de receta no v\u00e1lido: ", id, call. = FALSE)
  f <- system.file("recipes", paste0(id, ".yaml"), package = "omicsanalyst")
  if (!nzchar(f)) stop("No existe la receta plantilla: ", id, call. = FALSE)
  rec <- read_yaml_strict(f)
  if (!profile_recipe_ok(rec, prof)) {
    stop(sprintf("Receta fuera del perfil %s: %s", prof$id, id), call. = FALSE)
  }
  rec
}

#' Ruta del fichero de una receta plantilla
#'
#' @param id Identificador (nombre del fichero sin `.yaml`).
#' @return Ruta del `.yaml` (para leerlo sin pasar por JSON, que aplana las listas de un elemento).
#' @export
oa_recipe_template_file <- function(id) {
  oa_recipe_template(id)
  system.file("recipes", paste0(id, ".yaml"), package = "omicsanalyst")
}
