# Perfiles de ejecucion (M16-1, M16-2): se activan solo al arrancar via OA_PROFILE.

oa_profile_name <- function() {
  val <- tolower(trimws(Sys.getenv("OA_PROFILE", "")))
  if (!nzchar(val)) return(NULL)
  val
}

oa_active_profile <- function() {
  nm <- oa_profile_name()
  if (is.null(nm)) return(NULL)
  if (!grepl("^[a-z][a-z0-9_]*$", nm)) {
    stop("Perfil desconocido: ", nm, call. = FALSE)
  }
  path <- system.file("profiles", paste0(nm, ".yaml"), package = "omicsanalyst")
  if (!nzchar(path) || !file.exists(path)) {
    stop("Perfil desconocido: ", nm, call. = FALSE)
  }
  p <- read_yaml_strict(path)
  p$id <- as.character(p$id %||% nm)
  p$title <- as.character(p$title %||% p$id)
  p$modules <- as.character(unlist(p$modules %||% character(0)))
  p$formats <- as.character(unlist(p$formats %||% character(0)))
  p$layers <- as.character(unlist(p$layers %||% character(0)))
  p$limits <- p$limits %||% list()
  p$param_limits <- p$param_limits %||% list()
  p
}

profile_kb_meta <- function() {
  env_kb <- trimws(Sys.getenv("OA_CLASSROOM_KB", ""))
  path <- if (nzchar(env_kb)) env_kb else system.file("classroom", "classroom_kb.sqlite", package = "omicsanalyst")
  if (!nzchar(path) || !file.exists(path)) {
    return(list(available = FALSE, reason = "KB de Classroom pendiente (R3).", collections = list()))
  }
  con <- DBI::dbConnect(RSQLite::SQLite(), path, flags = RSQLite::SQLITE_RO)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  rows <- DBI::dbGetQuery(
    con,
    "SELECT source_db AS id, COUNT(DISTINCT pathway_id) AS n FROM pathways GROUP BY source_db ORDER BY n DESC"
  )
  colls <- lapply(seq_len(nrow(rows)), function(i) list(id = as.character(rows$id[[i]]), n = as.integer(rows$n[[i]])))
  edge_dbs <- tryCatch(
    as.character(DBI::dbGetQuery(con, "SELECT DISTINCT source_db FROM edges ORDER BY source_db")$source_db),
    error = function(e) character(0)
  )
  list(available = TRUE, collections = colls, edge_sources = as.list(edge_dbs))
}

#' Devuelve la configuracion del perfil activo (o inactivo si OA_PROFILE no esta definida)
#'
#' @return Lista con `active`, `id`, `title` y, si esta activo, `modules`, `formats`, `layers`,
#'   `limits`, `param_limits` y `kb`.
#' @export
oa_profile_info <- function() {
  p <- oa_active_profile()
  if (is.null(p)) {
    return(list(active = FALSE, id = NULL, title = "Omics Analyst"))
  }
  limits <- p$limits
  if (!is.null(limits$allowed_extensions)) {
    limits$allowed_extensions <- as.list(as.character(unlist(limits$allowed_extensions)))
  }
  list(
    active = TRUE,
    id = p$id,
    title = p$title,
    modules = as.list(p$modules),
    formats = as.list(p$formats),
    layers = as.list(p$layers),
    limits = limits,
    param_limits = p$param_limits,
    kb = profile_kb_meta()
  )
}

profile_check_module <- function(id, prof = oa_active_profile()) {
  if (!is.null(prof) && !(id %in% prof$modules)) {
    stop(sprintf("M\u00f3dulo fuera del perfil %s: %s", prof$id, id), call. = FALSE)
  }
  invisible(TRUE)
}

profile_check_import <- function(layer, format, prof = oa_active_profile()) {
  if (is.null(prof)) return(invisible(TRUE))
  if (!(layer %in% prof$layers)) {
    stop(sprintf("Capa fuera del perfil %s: %s", prof$id, layer), call. = FALSE)
  }
  if (!(format %in% prof$formats)) {
    stop(sprintf("Formato fuera del perfil %s: %s", prof$id, format), call. = FALSE)
  }
  invisible(TRUE)
}

profile_apply_defaults <- function(mod_id, params, prof = oa_active_profile()) {
  if (is.null(prof)) return(params)
  lims <- prof$param_limits[[mod_id]]
  if (is.null(lims)) return(params)
  for (p in names(lims)) {
    if (is.null(params[[p]]) && !is.null(lims[[p]][["default"]])) {
      params[[p]] <- lims[[p]][["default"]]
    }
  }
  params
}

profile_check_params <- function(mod_id, params, prof = oa_active_profile()) {
  if (is.null(prof)) return(invisible(TRUE))
  lims <- prof$param_limits[[mod_id]]
  if (is.null(lims)) return(invisible(TRUE))
  for (p in names(lims)) {
    val <- params[[p]]
    if (is.null(val)) next
    rule <- lims[[p]]
    if (!is.null(rule[["max"]]) && is.numeric(val) && length(val) == 1L && val > rule[["max"]]) {
      stop(sprintf("Par\u00e1metro %s.%s (%s) supera el m\u00e1ximo del perfil %s (%s).",
                   mod_id, p, val, prof$id, rule[["max"]]), call. = FALSE)
    }
    if (!is.null(rule[["max_items"]]) && length(unlist(val, use.names = FALSE)) > rule[["max_items"]]) {
      stop(sprintf("Par\u00e1metro %s.%s tiene %d elementos; m\u00e1ximo del perfil %s: %d.",
                   mod_id, p, length(unlist(val, use.names = FALSE)), prof$id, rule[["max_items"]]), call. = FALSE)
    }
    if (!is.null(rule[["max_value"]])) {
      nums <- suppressWarnings(as.numeric(unlist(val, use.names = FALSE)))
      if (any(is.finite(nums) & nums > rule[["max_value"]])) {
        stop(sprintf("Par\u00e1metro %s.%s supera el valor m\u00e1ximo del perfil %s (%s).",
                     mod_id, p, prof$id, rule[["max_value"]]), call. = FALSE)
      }
    }
  }
  invisible(TRUE)
}

profile_patch_schema <- function(mod_id, schema, prof = oa_active_profile()) {
  if (is.null(prof)) return(schema)
  lims <- prof$param_limits[[mod_id]]
  if (is.null(lims) || is.null(schema$properties)) return(schema)
  for (p in names(lims)) {
    if (is.null(schema$properties[[p]])) next
    rule <- lims[[p]]
    if (!is.null(rule[["max"]])) {
      cur <- schema$properties[[p]][["maximum"]]
      new_max <- if (is.null(cur)) rule[["max"]] else min(cur, rule[["max"]])
      schema$properties[[p]][["maximum"]] <- new_max
      if (is.null(rule[["default"]]) && !is.null(schema$properties[[p]][["default"]]) &&
            is.numeric(schema$properties[[p]][["default"]]) &&
            schema$properties[[p]][["default"]] > new_max) {
        schema$properties[[p]][["default"]] <- new_max
      }
    }
    if (!is.null(rule[["max_items"]])) {
      cur_mi <- schema$properties[[p]][["maxItems"]]
      new_mi <- if (is.null(cur_mi)) rule[["max_items"]] else min(cur_mi, rule[["max_items"]])
      schema$properties[[p]][["maxItems"]] <- new_mi
      if (is.null(rule[["default"]]) && !is.null(schema$properties[[p]][["default"]])) {
        dv <- unlist(schema$properties[[p]][["default"]], use.names = FALSE)
        if (length(dv) > new_mi) schema$properties[[p]][["default"]] <- dv[seq_len(new_mi)]
      }
    }
    if (!is.null(rule[["max_value"]]) && !is.null(schema$properties[[p]][["items"]])) {
      cur_mv <- schema$properties[[p]][["items"]][["maximum"]]
      new_mv <- if (is.null(cur_mv)) rule[["max_value"]] else min(cur_mv, rule[["max_value"]])
      schema$properties[[p]][["items"]][["maximum"]] <- new_mv
      if (is.null(rule[["default"]]) && !is.null(schema$properties[[p]][["default"]])) {
        dv <- suppressWarnings(as.numeric(unlist(schema$properties[[p]][["default"]], use.names = FALSE)))
        if (any(is.finite(dv) & dv > new_mv)) {
          schema$properties[[p]][["default"]] <- pmin(dv, new_mv)
        }
      }
    }
    if (!is.null(rule[["default"]])) {
      schema$properties[[p]][["default"]] <- rule[["default"]]
    }
  }
  schema
}

profile_recipe_ok <- function(rec, prof = oa_active_profile()) {
  if (is.null(prof)) return(TRUE)
  steps <- rec$steps %||% list()
  all(vapply(steps, function(s) (s$module %||% "") %in% prof$modules, logical(1)))
}
