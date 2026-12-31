# Proyectos de sintesis (M9): lectura del manifiesto de sintesis y huella de las fuentes. El modulo meta_de lleva su
# propia copia de la lectura (un modulo es autocontenido en commands.R); aqui la usan validate y la clave del run.

OA_SYNTH_REQUIRED <- c("contrast_id", "project", "run_id", "step", "contrast", "cohort", "n1", "n2")
OA_SYNTH_DEFAULT_MANIFEST <- "manifiesto.tsv"
# Columnas opcionales (M10-1): existen siempre, vacias si el manifiesto no las trae.
OA_SYNTH_OPTIONAL <- c("project", "run_id", "step", "contrast", "n1", "n2", "sheet", "file", "ficha", "col_id",
                       "col_effect", "col_se", "col_ci_low", "col_ci_high", "col_t", "col_p", "effect_type",
                       "ratio_scale", "id_space", "id_map")
# Espacios de identificadores que necesitan `id_map` (M10-7); copia de MDE_MAP_SPACES.
OA_SYNTH_MAP_SPACES <- c("uniprot", "somascan_seqid", "olink_id", "cpg", "hmdb", "refmet_name", "chebi", "mirbase",
                         "taxon_genus")
# Claves obligatorias de la ficha de procesamiento de una fuente externa (M10-4); copia de MDE_FICHA_KEYS.
OA_SYNTH_FICHA_KEYS <- c("fuente.pmid", "fuente.doi", "fuente.tabla", "fuente.url", "fuente.fecha_acceso", "cohorte",
                         "n", "eventos", "plataforma", "version", "preprocesado.normalizacion",
                         "preprocesado.transformacion", "preprocesado.lote", "preprocesado.exclusiones", "modelo.tipo",
                         "modelo.covariables", "modelo.ajuste_funcion_renal", "escala_efecto", "correccion_multiple",
                         "desenlace", "seguimiento", "texto_fuente")

#' Lee un manifiesto de sintesis (TSV, una fila por contraste)
#'
#' @param file Ruta del TSV.
#' @return data.frame de texto con las columnas obligatorias, `source_type`, `table`, `objective`, `flip` y opcionales.
#' @keywords internal
synth_read_manifest <- function(file) {
  if (!file.exists(file)) stop("No existe el manifiesto de s\u00edntesis: ", basename(file), call. = FALSE)
  df <- utils::read.table(file, header = TRUE, sep = "\t", quote = "", comment.char = "", stringsAsFactors = FALSE,
                          colClasses = "character", check.names = FALSE, na.strings = character(0),
                          strip.white = TRUE, blank.lines.skip = TRUE)
  type <- if ("source_type" %in% names(df)) tolower(df[["source_type"]]) else rep("", nrow(df))
  is_ext <- type == "external"
  req <- if (!length(is_ext) || any(!is_ext)) OA_SYNTH_REQUIRED else c("contrast_id", "cohort")
  if (any(is_ext)) req <- union(req, c("file", "col_id", "col_effect", "effect_type", "ficha"))
  miss <- setdiff(req, names(df))
  if (length(miss)) {
    stop("Al manifiesto ", basename(file), " le faltan columnas: ", paste(miss, collapse = ", "), call. = FALSE)
  }
  if (!nrow(df)) stop("El manifiesto ", basename(file), " no tiene filas.", call. = FALSE)
  bad <- which(!type %in% c("", "run", "external"))
  if (length(bad)) {
    stop("Fila ", df$contrast_id[bad[1]], " del manifiesto: 'source_type' debe ser run o external, no '",
         df[["source_type"]][bad[1]], "'.", call. = FALSE)
  }
  df[["source_type"]] <- ifelse(is_ext, "external", "run")
  if (is.null(df$table)) df$table <- ifelse(is_ext, "", "de")
  df$table[!nzchar(df$table) & !is_ext] <- "de"
  if (is.null(df$objective)) df$objective <- ""
  if (is.null(df$flip)) df$flip <- ""
  for (cn in OA_SYNTH_OPTIONAL) if (is.null(df[[cn]])) df[[cn]] <- ""
  df
}

# Nombre seguro para componer rutas (run, paso, tabla).
synth_safe_name <- function(x) grepl("^[A-Za-z0-9][A-Za-z0-9_.-]*$", x) && !grepl("..", x, fixed = TRUE)

# Rutas de origen de una fila: carpeta del proyecto, parquet y project.yaml. La ruta de `project` es absoluta o
# relativa a la carpeta que contiene el proyecto de sintesis.
synth_row_paths <- function(synth_project, row) {
  for (f in c("run_id", "step", "table")) {
    if (!synth_safe_name(row[[f]])) {
      stop("Fila ", row$contrast_id, ": valor no v\u00e1lido en '", f, "': ", row[[f]], call. = FALSE)
    }
  }
  p <- row$project
  base <- dirname(normalizePath(synth_project))
  dir <- if (grepl("^(/|[A-Za-z]:[/\\\\])", p)) p else file.path(base, p)
  list(yaml = file.path(dir, "project.yaml"),
       parquet = file.path(dir, "runs", row$run_id, "results", paste0(row$step, "__", row$table, ".parquet")))
}

# Nombres de manifiesto que declara la receta del proyecto de sintesis (pasos meta_de). `declared` dice si hay alguno.
synth_manifest_names <- function(project, rec = NULL) {
  if (is.null(rec)) {
    f <- file.path(project, "recipe.yaml")
    rec <- if (file.exists(f)) read_yaml_strict(f) else list()
  }
  steps <- Filter(function(s) identical(s$module, "meta_de"), rec$steps %||% list())
  nm <- vapply(steps, function(s) as.character(s$params$manifest_file %||% OA_SYNTH_DEFAULT_MANIFEST), "")
  list(names = unique(nm), declared = length(nm) > 0L)
}

# Valores de `objective` que piden los pasos meta_de de la receta para el manifiesto `mf` (sin pasos: solo el vacio).
synth_objectives <- function(rec, mf) {
  steps <- Filter(function(s) {
    identical(s$module, "meta_de") &&
      identical(as.character(s$params$manifest_file %||% OA_SYNTH_DEFAULT_MANIFEST), mf)
  }, rec$steps %||% list())
  if (!length(steps)) return("")
  unique(vapply(steps, function(s) trimws(as.character(s$params$objective %||% "")), ""))
}

# Valor de una clave de la ficha por su ruta (`modelo.tipo`); NULL si no existe.
synth_ficha_get <- function(x, path) {
  for (nm in strsplit(path, ".", fixed = TRUE)[[1]]) {
    if (!is.list(x) || is.null(names(x)) || !nm %in% names(x)) return(NULL)
    x <- x[[nm]]
  }
  x
}

# Vacio (M10-4): nulo, texto vacio o de solo espacios, lista o mapa vacio; un numero o un booleano no lo son.
synth_ficha_empty <- function(v) {
  is.null(v) || length(v) == 0L || (is.atomic(v) && length(v) == 1L && is.na(v)) ||
    (is.character(v) && length(v) == 1L && !nzchar(trimws(v)))
}

# Comprueba una ficha (M10-4, M10-21): devuelve NULL si esta completa y, si no, el motivo (sin el nombre de la fila).
# Con `table_path`, `fuente.sha256` (si esta) debe coincidir con el SHA-256 de la tabla.
synth_check_ficha <- function(path, table_path = NULL) {
  fname <- basename(path)
  y <- tryCatch(yaml::read_yaml(path), error = function(e) e)
  if (inherits(y, "error")) {
    return(sprintf("no se puede leer la ficha '%s': %s", fname, conditionMessage(y)))
  }
  if (!is.list(y) || is.null(names(y))) return(sprintf("la ficha '%s' debe ser un mapa YAML", fname))
  for (k in OA_SYNTH_FICHA_KEYS) {
    if (synth_ficha_empty(synth_ficha_get(y, k))) {
      return(sprintf("la ficha '%s' no tiene la clave '%s' o est\u00e1 vac\u00eda", fname, k))
    }
  }
  want <- synth_ficha_get(y, "fuente.sha256")
  if (!synth_ficha_empty(want) && !is.null(table_path) &&
        !identical(tolower(trimws(as.character(want))), digest::digest(file = table_path, algo = "sha256"))) {
    return(sprintf("fuente.sha256 de la ficha '%s' no coincide con el SHA-256 de '%s'", fname, basename(table_path)))
  }
  NULL
}

# Matriz de evidencia (M10-9, T68): manifiesto de celdas de los pasos evidence_matrix; copia de EVM_* de su run.R.
OA_EVID_DEFAULT_CELLS <- "evidencia.tsv"
OA_EVID_COLS <- c("cell_id", "project", "run_id", "step", "objetivo", "exposicion", "capa", "muestra")
OA_EVID_VOCAB <- list(
  objetivo = c("A", "B1", "B2", "interv"),
  exposicion = c("DM1", "DM2", "preDM", "HTA", "OB", "mixta", "pobgen"),
  capa = c("tx", "sc", "prot", "metab", "metil", "gen", "mirna_ve", "microb"),
  muestra = c("rinon", "sangre", "orina", "heces"))
OA_EVID_CAPA_ALIAS <- c(transcriptomica = "tx", proteomica = "prot", metabolomica = "metab", epigenomica = "metil",
                        microbioma = "microb")

# Nombres del manifiesto de celdas que declaran los pasos evidence_matrix de la receta (`declared`: hay alguno).
synth_evidence_names <- function(rec) {
  steps <- Filter(function(s) identical(s$module, "evidence_matrix"), rec$steps %||% list())
  nm <- vapply(steps, function(s) as.character(s$params$cells_file %||% OA_EVID_DEFAULT_CELLS), "")
  list(names = unique(nm), declared = length(nm) > 0L)
}

# Lee y comprueba un manifiesto de celdas (M10-9, M10-25): errores que nombran celda y columna.
evid_read_cells <- function(file) {
  fname <- basename(file)
  if (!file.exists(file)) stop("No existe el manifiesto de celdas: ", fname, call. = FALSE)
  df <- utils::read.table(file, header = TRUE, sep = "\t", quote = "", comment.char = "", stringsAsFactors = FALSE,
                          colClasses = "character", check.names = FALSE, na.strings = character(0),
                          strip.white = TRUE, blank.lines.skip = TRUE)
  miss <- setdiff(OA_EVID_COLS, names(df))
  if (length(miss)) {
    stop("Al manifiesto de celdas ", fname, " le faltan columnas: ", paste(miss, collapse = ", "), call. = FALSE)
  }
  if (!nrow(df)) stop("El manifiesto de celdas ", fname, " no tiene filas.", call. = FALSE)
  bad <- which(!nzchar(df$cell_id))
  if (length(bad)) {
    stop("El manifiesto de celdas ", fname, " tiene la columna 'cell_id' vac\u00eda en la fila ", bad[1] + 1L, ".",
         call. = FALSE)
  }
  dup <- unique(df$cell_id[duplicated(df$cell_id)])
  if (length(dup)) {
    stop("cell_id repetido en el manifiesto de celdas ", fname, ": ", paste(dup, collapse = ", "), call. = FALSE)
  }
  for (i in seq_len(nrow(df))) {
    for (cn in OA_EVID_COLS[-1]) {
      if (!nzchar(df[[cn]][i])) {
        stop("Celda ", df$cell_id[i], ": la columna '", cn, "' est\u00e1 vac\u00eda (todas son obligatorias).",
             call. = FALSE)
      }
    }
  }
  al <- df$capa %in% names(OA_EVID_CAPA_ALIAS)
  df$capa[al] <- unname(OA_EVID_CAPA_ALIAS[df$capa[al]])
  for (cn in names(OA_EVID_VOCAB)) {
    bad <- which(!df[[cn]] %in% OA_EVID_VOCAB[[cn]])
    if (length(bad)) {
      stop("Celda ", df$cell_id[bad[1]], ": valor '", df[[cn]][bad[1]], "' fuera de vocabulario en la columna '", cn,
           "' (admitidos: ", paste(OA_EVID_VOCAB[[cn]], collapse = ", "), ").", call. = FALSE)
    }
  }
  for (cn in c("run_id", "step")) {
    bad <- which(!vapply(df[[cn]], synth_safe_name, TRUE))
    if (length(bad)) {
      stop("Celda ", df$cell_id[bad[1]], ": valor no v\u00e1lido en '", cn, "': ", df[[cn]][bad[1]], call. = FALSE)
    }
  }
  df
}

# Rutas de origen de una celda: project.yaml, manifest.json del run y las tres tablas del paso.
evid_cell_paths <- function(synth_project, cell) {
  p <- cell$project
  base <- dirname(normalizePath(synth_project))
  dir <- if (grepl("^(/|[A-Za-z]:[/\\\\])", p)) p else file.path(base, p)
  res <- file.path(dir, "runs", cell$run_id, "results")
  list(yaml = file.path(dir, "project.yaml"), manifest = file.path(dir, "runs", cell$run_id, "manifest.json"),
       tables = stats::setNames(file.path(res, paste0(cell$step, "__", c("genes", "per_cohort", "provenance"),
                                                      ".parquet")), c("genes", "per_cohort", "provenance")))
}

# Comprobaciones de una celda en oa_validate (M10-9): NULL o el mensaje que nombra la celda.
evid_check_cell <- function(project, cell, mf) {
  at <- sprintf("Celda %s de %s: ", cell$cell_id, mf)
  pp <- evid_cell_paths(project, cell)
  if (!file.exists(pp$manifest)) {
    return(sprintf("%sno existe el run %s en el proyecto %s.", at, cell$run_id, cell$project))
  }
  rm <- tryCatch(jsonlite::read_json(pp$manifest), error = function(e) NULL)
  if (is.null(rm) || !any(vapply(rm$steps %||% list(), function(s) identical(s$id, cell$step), TRUE))) {
    return(sprintf("%sel run %s no tiene el paso '%s'.", at, cell$run_id, cell$step))
  }
  gone <- names(pp$tables)[!file.exists(pp$tables)]
  if (length(gone)) {
    return(sprintf("%sno existe la tabla %s del paso '%s'.", at, paste(gone, collapse = ", "), cell$step))
  }
  NULL
}

# Huella de las fuentes (M9-19): ficheros de inputs/ y, por fila de cada manifiesto de la receta, el parquet y el
# project.yaml de origen. Devuelve el listado (para la clave del run y el manifiesto del run).
synth_external_inputs <- function(project, rec) {
  in_dir <- file.path(project, "inputs")
  files <- if (dir.exists(in_dir)) sort(list.files(in_dir, full.names = TRUE)) else character(0)
  inputs <- lapply(files, function(f) list(file = basename(f), sha256 = digest::digest(file = f, algo = "sha256")))
  sources <- list()
  for (mf in synth_manifest_names(project, rec)$names) {
    if (!synth_safe_name(mf)) {
      stop("El nombre del manifiesto de s\u00edntesis no es v\u00e1lido: ", mf, call. = FALSE)
    }
    df <- synth_read_manifest(file.path(in_dir, mf))
    # las filas externas no tienen run de origen: sus ficheros ya estan en inputs/ y entran en `inputs`
    for (i in which(df$source_type == "run")) {
      row <- as.list(df[i, , drop = FALSE])
      pp <- synth_row_paths(project, row)
      for (f in c(pp$parquet, pp$yaml)) {
        if (!file.exists(f)) stop("Fila ", row$contrast_id, " de ", mf, ": no existe ", basename(f), call. = FALSE)
      }
      sources[[length(sources) + 1L]] <- list(
        manifest = mf, contrast_id = row$contrast_id, project = row$project, run_id = row$run_id,
        path = file.path("runs", row$run_id, "results", basename(pp$parquet)),
        sha256 = digest::digest(file = pp$parquet, algo = "sha256"),
        sha256_project_yaml = digest::digest(file = pp$yaml, algo = "sha256"))
    }
  }
  # T68: la huella de las tablas de cada celda de evidence_matrix y de su project.yaml y run (M10-9, M10-25)
  for (cf in synth_evidence_names(rec)$names) {
    if (!synth_safe_name(cf)) {
      stop("El nombre del manifiesto de celdas no es v\u00e1lido: ", cf, call. = FALSE)
    }
    cells <- evid_read_cells(file.path(in_dir, cf))
    for (i in seq_len(nrow(cells))) {
      cell <- as.list(cells[i, , drop = FALSE])
      pp <- evid_cell_paths(project, cell)
      for (f in c(pp$yaml, pp$manifest, pp$tables)) {
        if (!file.exists(f)) stop("Celda ", cell$cell_id, " de ", cf, ": no existe ", basename(f), call. = FALSE)
      }
      sources[[length(sources) + 1L]] <- list(
        module = "evidence_matrix", manifest = cf, cell_id = cell$cell_id, project = cell$project,
        run_id = cell$run_id, step = cell$step,
        sha256_genes = digest::digest(file = pp$tables[["genes"]], algo = "sha256"),
        sha256_per_cohort = digest::digest(file = pp$tables[["per_cohort"]], algo = "sha256"),
        sha256_provenance = digest::digest(file = pp$tables[["provenance"]], algo = "sha256"),
        sha256_project_yaml = digest::digest(file = pp$yaml, algo = "sha256"),
        sha256_run_manifest = digest::digest(file = pp$manifest, algo = "sha256"))
    }
  }
  list(inputs = inputs, sources = sources)
}

# Comprobaciones de una fila externa en oa_validate (M10-5): devuelve NULL o el mensaje que nombra la fila.
synth_check_external <- function(project, row, mf) {
  at <- sprintf("Fila %s de %s: ", row$contrast_id, mf)
  for (f in c("file", "ficha")) {
    if (!nzchar(row[[f]])) return(paste0(at, "la fila externa necesita '", f, "'."))
    if (!synth_safe_name(row[[f]])) {
      return(paste0(at, "nombre no v\u00e1lido en '", f, "' (debe ser un fichero de inputs/): ", row[[f]]))
    }
    if (!file.exists(file.path(project, "inputs", row[[f]]))) {
      return(paste0(at, "no existe ", if (f == "file") "la tabla" else "la ficha", " '", row[[f]], "' en inputs/."))
    }
  }
  why <- synth_check_ficha(file.path(project, "inputs", row$ficha), file.path(project, "inputs", row$file))
  if (!is.null(why)) paste0(at, why, ".")
}

# Comprobacion del id_map de una fila en oa_validate (M10-7): NULL o el mensaje que nombra la fila.
synth_check_idmap <- function(project, row, mf) {
  if (!tolower(row$id_space) %in% OA_SYNTH_MAP_SPACES) return(NULL)
  at <- sprintf("Fila %s de %s: ", row$contrast_id, mf)
  if (!nzchar(row$id_map)) {
    return(paste0(at, "id_space '", row$id_space, "' necesita la columna id_map (TSV de inputs/; ",
                  "mapa de identificadores, T66)."))
  }
  if (!synth_safe_name(row$id_map)) {
    return(paste0(at, "nombre no v\u00e1lido en 'id_map' (debe ser un fichero de inputs/): ", row$id_map))
  }
  if (!file.exists(file.path(project, "inputs", row$id_map))) {
    return(paste0(at, "no existe el id_map '", row$id_map, "' en inputs/."))
  }
  NULL
}

# Comprobaciones de oa_validate para un proyecto de sintesis: devuelve list(issues, warnings).
synth_validate <- function(project) {
  issues <- list()
  warnings <- list(list(type = "synthesis_project",
                        message = paste("Proyecto de s\u00edntesis: combina contrastes de otros proyectos,",
                                        "sin bloques propios.")))
  new_issue <- function(type, msg, ...) list(list(type = type, message = msg, ...))
  rec <- tryCatch({
    f <- file.path(project, "recipe.yaml")
    if (file.exists(f)) read_yaml_strict(f) else list()
  }, error = function(e) {
    issues <<- c(issues, new_issue("synthesis_recipe", sprintf("No se puede leer recipe.yaml: %s",
                                                               conditionMessage(e))))
    list()
  })
  for (s in rec$steps %||% list()) {
    ok <- tryCatch(isTRUE(oa_module(s$module %||% "")$ui$omit_block), error = function(e) FALSE)
    if (!ok) {
      issues <- c(issues, new_issue("synthesis_recipe_module", sprintf(
        paste("El paso '%s' usa el m\u00f3dulo '%s', que necesita bloques:",
              "un proyecto de s\u00edntesis solo admite m\u00f3dulos sin bloque."),
        s$id %||% "?", s$module %||% "?"), step = s$id))
    }
  }
  mn <- synth_manifest_names(project, rec)
  names_to_check <- if (mn$declared) {
    mn$names
  } else if (synth_evidence_names(rec)$declared) {
    character(0) # solo evidence_matrix: no hay manifiesto de meta_de que esperar
  } else {
    OA_SYNTH_DEFAULT_MANIFEST
  }
  for (mf in names_to_check) {
    if (!synth_safe_name(mf)) {
      issues <- c(issues, new_issue("synthesis_manifest", sprintf(
        "El nombre del manifiesto de s\u00edntesis no es v\u00e1lido (debe ser un fichero de inputs/): %s", mf),
        file = mf))
      next
    }
    path <- file.path(project, "inputs", mf)
    if (!file.exists(path)) {
      if (mn$declared) {
        issues <- c(issues, new_issue("synthesis_manifest",
                                    sprintf("No existe el manifiesto de s\u00edntesis inputs/%s.", mf), file = mf))
      } else {
        warnings[[length(warnings) + 1L]] <- list(type = "synthesis_manifest_missing", message = sprintf(
          "Falta el manifiesto de s\u00edntesis inputs/%s: c\u00f3pialo all\u00ed antes de ejecutar meta_de.", mf))
      }
      next
    }
    df <- tryCatch(synth_read_manifest(path), error = function(e) e)
    if (inherits(df, "error")) {
      issues <- c(issues, new_issue("synthesis_manifest", conditionMessage(df), file = mf))
      next
    }
    objs <- synth_objectives(rec, mf)
    for (i in seq_len(nrow(df))) {
      row <- as.list(df[i, , drop = FALSE])
      if (identical(row$source_type, "external")) {
        # M10-5: existen file y ficha y la ficha esta completa (solo las filas que eligen los pasos por objective)
        msg <- if (row$objective %in% objs) synth_check_external(project, row, mf)
        if (is.null(msg) && row$objective %in% objs) msg <- synth_check_idmap(project, row, mf)
        if (!is.null(msg)) {
          issues <- c(issues, new_issue("synthesis_manifest_row", msg, file = mf, contrast_id = row$contrast_id))
        }
        next
      }
      pp <- tryCatch(synth_row_paths(project, row), error = function(e) e)
      msg <- if (inherits(pp, "error")) {
        conditionMessage(pp)
      } else if (!file.exists(pp$parquet)) {
        sprintf("Fila %s de %s: no existe el resultado %s en el proyecto %s.", row$contrast_id, mf,
                paste0(row$step, "__", row$table, ".parquet"), row$project)
      }
      if (!is.null(msg)) {
        issues <- c(issues, new_issue("synthesis_manifest_row", msg, file = mf, contrast_id = row$contrast_id))
      }
      msg <- if (row$objective %in% objs) synth_check_idmap(project, row, mf)
      if (!is.null(msg)) {
        issues <- c(issues, new_issue("synthesis_manifest_row", msg, file = mf, contrast_id = row$contrast_id))
      }
    }
  }
  # T68: manifiesto de celdas de los pasos evidence_matrix (M10-9)
  ev <- synth_evidence_names(rec)
  for (cf in ev$names) {
    if (!synth_safe_name(cf)) {
      issues <- c(issues, new_issue("synthesis_evidence", sprintf(
        "El nombre del manifiesto de celdas no es v\u00e1lido (debe ser un fichero de inputs/): %s", cf), file = cf))
      next
    }
    path <- file.path(project, "inputs", cf)
    if (!file.exists(path)) {
      issues <- c(issues, new_issue("synthesis_evidence", sprintf("No existe el manifiesto de celdas inputs/%s.", cf),
                                    file = cf))
      next
    }
    cells <- tryCatch(evid_read_cells(path), error = function(e) e)
    if (inherits(cells, "error")) {
      issues <- c(issues, new_issue("synthesis_evidence", conditionMessage(cells), file = cf))
      next
    }
    for (i in seq_len(nrow(cells))) {
      cell <- as.list(cells[i, , drop = FALSE])
      msg <- evid_check_cell(project, cell, cf)
      if (!is.null(msg)) {
        issues <- c(issues, new_issue("synthesis_evidence", msg, file = cf, cell_id = cell$cell_id))
      }
    }
  }
  list(issues = issues, warnings = warnings)
}
