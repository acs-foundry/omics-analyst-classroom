OA_LAYER_PREFIX <- c(proteomica = "prot", metabolomica = "met", transcriptomica = "rna", microbioma = "mb")
OA_DESIGN_ROLES <- c("group", "batch", "pairing", "time")
OA_CLINICAL_ROLES <- c("covariate", "outcome")

# Patrones de identificadores ómicos conocidos (columna -> capa probable).
OA_ID_PATTERNS <- c(
  "^ENS[A-Z]*G[0-9]{6,}" = "transcriptomica",
  "^([OPQ][0-9][A-Z0-9]{3}[0-9]|[A-NR-Z][0-9]([A-Z][A-Z0-9]{2}[0-9]){1,2})(-[0-9]+)?$" = "proteomica",
  "^HMDB[0-9]{5,}" = "metabolomica",
  "^C[0-9]{5}$" = "metabolomica",
  "^CHEBI:[0-9]+" = "metabolomica"
)

OA_DESIGN_VOCAB <- list(
  group = "^(group|grupo|condition|condicion|treatment|tratamiento|class|clase|label|etiqueta)$",
  batch = "^(batch|lote|run|plate|placa)$",
  pairing = "^(animal|subject|sujeto|patient|paciente|pair|pairing|pareja|unit|unidad|donor|donante)(_?id)?$",
  time = "^(time|tiempo|timepoint|week|semana|day|dia|visit|visita)$"
)
OA_CLINICAL_VOCAB <- paste0(
  "^(age|edad|sex|sexo|gender|genero|bmi|imc|weight|peso|height|talla|glucose|glucosa|egfr|fge|creatinine|",
  "creatinina|hba1c|sbp|dbp|tas|tad|smoker|fumador|diabetes|hta)([_ .].*)?$"
)
OA_SAMPLE_VOCAB <- "^(sample|sample_id|muestra|id|sampleid|sample\\.id)$"

valid_role <- function(role) {
  parts <- strsplit(role, ":", fixed = TRUE)[[1]]
  if (role %in% c("sample_id", "unit_id", "ignore")) return(TRUE)
  if (length(parts) != 2L) return(FALSE)
  switch(parts[[1]],
    design = parts[[2]] %in% OA_DESIGN_ROLES,
    clinical = parts[[2]] %in% OA_CLINICAL_ROLES,
    assay = parts[[2]] %in% OA_LAYERS,
    FALSE
  )
}

# Propone un rol por columna para una tabla con muestras en filas.
propose_roles <- function(df, layer) {
  cols <- names(df)
  numeric <- vapply(df, is_numeric_like, logical(1))
  role <- rep(NA_character_, length(cols))
  lc <- tolower(cols)
  explicit <- c(prot = "assay:proteomica", met = "assay:metabolomica", rna = "assay:transcriptomica",
                mb = "assay:microbioma", clin = "clinical:covariate")
  pref <- sub(":.*$", "", lc)
  has_pref <- grepl(":", lc) & pref %in% names(explicit)
  role[has_pref] <- explicit[pref[has_pref]]
  sid <- which(is.na(role) & grepl(OA_SAMPLE_VOCAB, lc))
  # Sin columna de muestra y con la de paciente en primer lugar, es una tabla por paciente (T48)
  role[if (length(sid)) sid[[1]] else 1L] <- if (!length(sid) && grepl(OA_DESIGN_VOCAB$pairing, lc[[1]]) &&
                                                  !any(has_pref)) "unit_id" else "sample_id"
  for (r in names(OA_DESIGN_VOCAB)) {
    hit <- is.na(role) & grepl(OA_DESIGN_VOCAB[[r]], lc)
    role[hit] <- paste0("design:", r)
  }
  for (pat in names(OA_ID_PATTERNS)) {
    hit <- is.na(role) & numeric & grepl(pat, cols, perl = TRUE)
    role[hit] <- paste0("assay:", layer)
  }
  rest_num <- is.na(role) & numeric & !grepl(OA_CLINICAL_VOCAB, lc)
  if (sum(rest_num) > 50L && !"unit_id" %in% role) {
    # Muchas columnas numéricas: la ómica son las que comparten la «forma» de nombre mayoritaria (P00001 -> a99999);
    # si ninguna forma domina, el tramo contiguo más largo.
    shape <- gsub("[0-9]", "9", gsub("[A-Za-z]", "a", cols))
    tab <- sort(table(shape[rest_num]), decreasing = TRUE)
    if (tab[[1]] >= 0.5 * sum(rest_num)) {
      role[rest_num & shape == names(tab)[[1]]] <- paste0("assay:", layer)
    } else {
      idx <- which(rest_num)
      runs <- split(idx, cumsum(c(1L, diff(idx) != 1L)))
      role[runs[[which.max(lengths(runs))]]] <- paste0("assay:", layer)
    }
  }
  role[is.na(role)] <- "clinical:covariate"
  stats::setNames(role, cols)
}

# Convierte el vector columna -> rol al formato de project.yaml.
roles_to_yaml <- function(role, block_of) {
  out <- list()
  for (r in unique(role)) {
    cols <- names(role)[role == r]
    if (startsWith(r, "assay:")) {
      out[[r]] <- list(n = length(cols), block = block_of[[r]], columns = cols)
    } else {
      out[[r]] <- cols
    }
  }
  out
}

roles_from_yaml <- function(y) {
  role <- character(0)
  for (r in names(y)) {
    cols <- if (startsWith(r, "assay:")) unlist(y[[r]]$columns) else unlist(y[[r]])
    role[cols] <- r
  }
  role
}

# Importa una tabla con muestras en filas y roles por columna (ómica + clínica + diseño, o solo parte).
import_mixed <- function(project, file, layer, block, sheet, metaboanalyst = FALSE, orientation = "auto") {
  proj <- oa_read_project(project)
  orient <- if (metaboanalyst) detect_ma_orientation(file, sheet, orientation) else "samples_rows"
  df <- read_mixed_table(file, orient, sheet)
  role <- propose_roles(df, layer)
  if (metaboanalyst) {
    role[[1]] <- "sample_id"
    role[[2]] <- "design:group" # en el formato de MetaboAnalyst la clase va justo detrás del nombre
    rest <- seq_along(role)[-(1:2)] # y todo lo demás son features
    role[rest] <- ifelse(vapply(df[rest], is_numeric_like, logical(1)), paste0("assay:", layer), "ignore")
  }
  if (any(startsWith(role, "assay:")) && !is.null(proj$blocks[[block]])) {
    stop("El bloque '", block, "' ya existe en el proyecto; usa otro nombre con block.", call. = FALSE)
  }
  dest <- copy_to_inputs(project, file)
  block_of <- list()
  block_of[[paste0("assay:", layer)]] <- block
  entry <- list(source = dest, sha256 = digest::digest(file = file, algo = "sha256"), confirmed = FALSE,
                orientation = orient, sheet = sheet, roles = roles_to_yaml(role, block_of))
  proj$tables <- c(proj$tables, list(entry))
  write_project(project, proj)
  apply_tables(project)
  proj <- oa_read_project(project)
  b <- proj$blocks[[block]]
  list(block = block, n_features = b$n_features %||% 0L, n_samples = b$n_samples %||% 0L,
       prior_state = b$prior_state$proposed %||% NA_character_, warning = NULL)
}

# Rehace, desde los originales de inputs/, los bloques, la clínica y el diseño que definen los roles de las tablas.
# Primero las tablas por muestra; después las tablas por paciente (rol unit_id), que se reparten a cada muestra de
# su paciente (y momento, si la tabla tiene design:time) a través del diseño (T48).
apply_tables <- function(project) {
  proj <- oa_read_project(project)
  clinical <- NULL
  design <- NULL
  clinical_types <- list()
  unit_tables <- list()
  for (t in proj$tables) {
    role <- roles_from_yaml(t$roles)
    if ("unit_id" %in% role) {
      unit_tables[[length(unit_tables) + 1L]] <- t
      next
    }
    df <- read_mixed_table(file.path(project, t$source), t$orientation %||% "samples_rows", t$sheet)
    sid_col <- names(role)[role == "sample_id"]
    if (length(sid_col) != 1L) stop("Cada tabla necesita exactamente una columna con rol sample_id: ", t$source,
                                    call. = FALSE)
    ids <- as.character(df[[sid_col]])
    check_unique(ids, "identificadores de muestra")
    for (r in unique(role[startsWith(role, "assay:")])) {
      cols <- names(role)[role == r]
      blk <- t$roles[[r]]$block %||% sub("^assay:", "", r)
      layer <- sub("^assay:", "", r)
      assay <- t(as.matrix(as.data.frame(lapply(df[cols], as_number), check.names = FALSE)))
      dimnames(assay) <- list(cols, ids)
      prev <- proj$blocks[[blk]]
      state <- oa_detect_prior_state(assay)
      write_block(project, blk, assay, data.frame(feature_id = cols, stringsAsFactors = FALSE),
                  data.frame(sample_id = ids, stringsAsFactors = FALSE))
      proj$blocks[[blk]] <- list(
        layer = layer, format = "mixed", source = t$source, sha256 = t$sha256, orientation = "samples_rows",
        prior_state = prev$prior_state %||% list(proposed = state$proposed, confirmed = FALSE),
        n_features = nrow(assay), n_samples = ncol(assay)
      )
    }
    cl_cols <- names(role)[startsWith(role, "clinical:")]
    if (length(cl_cols)) {
      part <- data.frame(sample_id = ids, df[cl_cols], check.names = FALSE, stringsAsFactors = FALSE)
      clinical <- if (is.null(clinical)) part else merge(clinical, part, by = "sample_id", all = TRUE, sort = FALSE)
      for (cc in cl_cols) {
        clinical_types[[cc]] <- list(role = sub("^clinical:", "", role[[cc]]),
                                     type = if (is.numeric(df[[cc]])) "numeric" else "categorical")
      }
    }
    ds_cols <- names(role)[startsWith(role, "design:")]
    if (length(ds_cols)) {
      part <- data.frame(sample_id = ids, stringsAsFactors = FALSE)
      for (cc in ds_cols) part[[sub("^design:", "", role[[cc]])]] <- as.character(df[[cc]])
      design <- if (is.null(design)) part else merge(design, part, by = "sample_id", all = TRUE, sort = FALSE)
    }
  }
  samples <- block_sample_ids(project, proj)
  for (t in unit_tables) {
    u <- unit_table_rows(project, t, samples, design)
    if (is.null(u)) next # filas repetidas por paciente sin momento: oa_validate lo explica
    if (length(u$clinical)) {
      clinical <- coalesce_side(clinical, u$part[c("sample_id", u$clinical)])
      for (cc in u$clinical) clinical_types[[cc]] <- list(role = u$clinical_role[[cc]], type = u$types[[cc]])
    }
    if (length(u$design)) design <- coalesce_side(design, u$part[c("sample_id", u$design)])
  }
  write_side(project, "clinical", clinical)
  write_side(project, "design", design)
  proj$clinical <- if (length(clinical_types)) clinical_types else NULL
  write_project(project, proj)
  invisible(TRUE)
}

#' Confirma los roles de las tablas y el estado previo de los bloques
#'
#' @param project Carpeta del proyecto.
#' @param roles_file `roles.yaml` opcional con `columns` (columna: rol) y `prior_state` (bloque: estado). Lo que
#'   indique se aplica y todo queda confirmado.
#' @param confirm_all Si `TRUE` y no hay `roles_file`, confirma tal cual los roles y estados propuestos.
#' @return Proyecto actualizado (invisible).
#' @export
oa_confirm_roles <- function(project, roles_file = NULL, confirm_all = FALSE) {
  proj <- oa_read_project(project)
  changes <- if (!is.null(roles_file)) read_yaml_strict(roles_file) else list()
  if (is.null(roles_file) && !isTRUE(confirm_all)) {
    stop("Indica un roles.yaml o confirm_all = TRUE.", call. = FALSE)
  }
  wanted <- unlist(changes$columns)
  bad <- names(wanted)[!vapply(wanted, valid_role, logical(1))]
  if (length(bad)) stop("Rol desconocido para: ", paste(bad, collapse = ", "), call. = FALSE)
  all_cols <- unlist(lapply(proj$tables, function(t) names(roles_from_yaml(t$roles))))
  missing <- setdiff(names(wanted), all_cols)
  if (length(missing)) stop("La columna no existe en ninguna tabla: ", paste(missing, collapse = ", "), call. = FALSE)
  for (i in seq_along(proj$tables)) {
    t <- proj$tables[[i]]
    role <- roles_from_yaml(t$roles)
    hit <- intersect(names(wanted), names(role))
    role[hit] <- wanted[hit]
    role <- role[role != "ignore"]
    block_of <- lapply(t$roles[startsWith(names(t$roles), "assay:")], function(x) x$block)
    for (r in setdiff(unique(role[startsWith(role, "assay:")]), names(block_of))) {
      block_of[[r]] <- sub("^assay:", "", r)
    }
    proj$tables[[i]]$roles <- roles_to_yaml(role, block_of)
    proj$tables[[i]]$confirmed <- TRUE
  }
  for (b in names(proj$blocks)) {
    st <- changes$prior_state[[b]]
    if (!is.null(st)) {
      st <- match.arg(st, c("raw", "log", "normalized"))
      proj$blocks[[b]]$prior_state <- list(proposed = st, confirmed = TRUE)
    } else if (!is.null(roles_file) || isTRUE(confirm_all)) {
      proj$blocks[[b]]$prior_state$confirmed <- TRUE
    }
  }
  write_project(project, proj)
  apply_tables(project)
  write_sample_map(project)
  invisible(oa_read_project(project))
}

# Identificadores de muestra de todos los bloques del proyecto.
block_sample_ids <- function(project, proj = oa_read_project(project)) {
  ids <- unlist(lapply(names(proj$blocks), function(b) {
    f <- file.path(project, "data", b, "samples.parquet")
    if (file.exists(f)) as.character(nanoparquet::read_parquet(f)$sample_id) else character(0)
  }))
  unique(ids)
}

# Paciente (design:pairing; si no hay, la propia muestra) y momento (design:time) de cada muestra.
sample_units <- function(samples, design) {
  d <- if (is.null(design)) NULL else design[match(samples, design$sample_id), , drop = FALSE]
  unit <- if (!is.null(d$pairing)) as.character(d$pairing) else samples
  time <- if (!is.null(d$time)) as.character(d$time) else rep(NA_character_, length(samples))
  list(unit = unit, time = time)
}

# Clave de unión de una tabla por paciente: el paciente, o paciente y momento si la tabla tiene design:time.
unit_table_keys <- function(df, role) {
  ucol <- names(role)[role == "unit_id"][1]
  tcol <- names(role)[role == "design:time"]
  unit <- as.character(df[[ucol]])
  if (length(tcol)) list(key = paste(unit, as.character(df[[tcol[1]]]), sep = "\r"), unit = unit, timed = TRUE) else
    list(key = unit, unit = unit, timed = FALSE)
}

# Reparte una tabla por paciente a las muestras. NULL si un paciente (o paciente y momento) tiene varias filas.
unit_table_rows <- function(project, t, samples, design) {
  df <- read_mixed_table(file.path(project, t$source), t$orientation %||% "samples_rows", t$sheet)
  role <- roles_from_yaml(t$roles)
  k <- unit_table_keys(df, role)
  if (anyDuplicated(k$key)) return(NULL)
  su <- sample_units(samples, design)
  skey <- if (k$timed) paste(su$unit, su$time, sep = "\r") else su$unit
  rows <- match(skey, k$key)
  cl <- names(role)[startsWith(role, "clinical:")]
  ds <- names(role)[startsWith(role, "design:") & role != "design:time"]
  part <- data.frame(sample_id = samples, stringsAsFactors = FALSE)
  for (cc in cl) part[[cc]] <- df[[cc]][rows]
  dnames <- character(0)
  for (cc in ds) {
    nm <- sub("^design:", "", role[[cc]])
    part[[nm]] <- as.character(df[[cc]][rows])
    dnames <- c(dnames, nm)
  }
  list(part = part, clinical = cl, design = dnames,
       clinical_role = stats::setNames(as.list(sub("^clinical:", "", role[cl])), cl),
       types = stats::setNames(lapply(cl, function(cc) if (is.numeric(df[[cc]])) "numeric" else "categorical"), cl))
}

# Une por sample_id; si la columna ya existe, solo rellena lo que falta.
coalesce_side <- function(base, part) {
  if (is.null(base)) return(part)
  out <- merge(base, part[c("sample_id", setdiff(names(part), names(base)))], by = "sample_id", all = TRUE,
               sort = FALSE)
  for (cc in intersect(setdiff(names(part), "sample_id"), names(base))) {
    v <- part[[cc]][match(out$sample_id, part$sample_id)]
    miss <- is.na(out[[cc]]) | (is.character(out[[cc]]) & !nzchar(out[[cc]]))
    out[[cc]][miss] <- v[miss]
  }
  out
}

write_block <- function(project, block, assay, feature_meta, sample_meta) {
  out <- file.path(project, "data", block)
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  df <- data.frame(feature_id = rownames(assay), assay, check.names = FALSE, stringsAsFactors = FALSE)
  nanoparquet::write_parquet(df, file.path(out, "assay.parquet"))
  nanoparquet::write_parquet(feature_meta, file.path(out, "features.parquet"))
  nanoparquet::write_parquet(sample_meta, file.path(out, "samples.parquet"))
}

write_side <- function(project, name, df) {
  f <- file.path(project, "data", paste0(name, ".parquet"))
  if (is.null(df)) {
    if (file.exists(f)) file.remove(f)
    return(invisible(NULL))
  }
  nanoparquet::write_parquet(df, f)
}

read_side <- function(project, name) {
  f <- file.path(project, "data", paste0(name, ".parquet"))
  if (file.exists(f)) as.data.frame(nanoparquet::read_parquet(f)) else NULL
}

copy_to_inputs <- function(project, file) {
  dest <- file.path(project, "inputs", basename(file))
  if (file.exists(dest)) stop("Ya hay un fichero con ese nombre en inputs/: ", basename(file), call. = FALSE)
  ok <- if (dir.exists(file)) file.copy(file, dirname(dest), recursive = TRUE) else file.copy(file, dest)
  if (!isTRUE(all(ok))) {
    stop("No pude copiar ", basename(file), " a inputs/ (\u00bfespacio o permisos?).", call. = FALSE)
  }
  file.path("inputs", basename(file))
}

`%||%` <- function(a, b) if (is.null(a)) b else a

# Formato de MetaboAnalyst: muestras en filas (nombre, clase, features) o en columnas (fila 1 nombres, fila 2 clases).
detect_ma_orientation <- function(file, sheet, orientation) {
  if (orientation %in% c("samples_rows", "samples_columns")) return(orientation)
  if (orientation == "features_rows") return("samples_columns")
  df <- read_any_table(file, sheet)
  first <- tolower(trimws(as.character(df[[1]][1])))
  if (grepl("^(label|class|clase|group|grupo|etiqueta)$", first)) "samples_columns" else "samples_rows"
}

read_mixed_table <- function(path, orientation = "samples_rows", sheet = NULL) {
  df <- read_any_table(path, sheet)
  if (identical(orientation, "samples_rows")) return(df)
  ids <- names(df)[-1]
  labels <- as.character(unlist(df[1, -1]))
  feats <- as.character(df[[1]][-1])
  vals <- as.data.frame(t(as.matrix(df[-1, -1, drop = FALSE])), stringsAsFactors = FALSE)
  names(vals) <- feats
  vals[] <- lapply(vals, function(v) suppressWarnings(as.numeric(v)))
  out <- data.frame(Sample = ids, Label = labels, vals, check.names = FALSE, stringsAsFactors = FALSE)
  names(out)[1:2] <- c(names(df)[1], as.character(df[[1]][1]))
  out
}
