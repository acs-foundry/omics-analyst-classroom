# Exportación a PathCraft (regla 21): `.craftomics.zip` con el puente R `craftomics` y, opcionalmente,
# `pathcraft-cli analyze`. Se escribe dentro del run, en `runs/<id>/pathcraft/`.

craftomics_env <- function() {
  cands <- c(
    Sys.getenv("OA_CRAFTOMICS", ""),
    file.path(path.expand("~"), "Datos", "Projects", "dev", "data", "PathCraft", "bridges",
              "r", "craftomics", "R", "craftomics.R"),
    file.path(path.expand("~"), "Projects", "dev", "data", "PathCraft", "bridges",
              "r", "craftomics", "R", "craftomics.R")
  )
  src <- Find(function(p) nzchar(p) && file.exists(p), cands)
  if (is.null(src)) {
    stop("No encuentro el puente craftomics de PathCraft; define OA_CRAFTOMICS con la ruta de craftomics.R.",
         call. = FALSE)
  }
  env <- new.env(parent = globalenv())
  sys.source(src, envir = env)
  env
}

pathcraft_cli <- function() {
  exe <- Sys.getenv("OA_PATHCRAFT_CLI", Sys.which("pathcraft-cli"))
  if (!nzchar(exe)) exe <- file.path(path.expand("~"), ".local", "bin", "pathcraft-cli")
  if (!file.exists(exe)) stop("No encuentro pathcraft-cli (OA_PATHCRAFT_CLI o ~/.local/bin).", call. = FALSE)
  exe
}

OA_PATHCRAFT_LAYER <- c(proteomica = "protein", transcriptomica = "rna", metabolomica = "metabolite",
                        microbioma = "target_list")

# Identificadores de PathCraft: nombres para los metabolitos, símbolos HGNC para el resto.
OA_PATHCRAFT_NAMESPACE <- c(proteomica = "hgnc", transcriptomica = "hgnc", metabolomica = "symbol",
                            microbioma = "hgnc")

# T68 (M10-15): capas de la matriz de evidencia que tienen tipo en craftomics/1.0 y su espacio de identificadores.
# `metil` y `gen` no lo tienen (P6 las anade en PathCraft, aun no instalado): van a skipped_cells.
OA_PATHCRAFT_EV_LAYER <- c(tx = "rna", sc = "rna", prot = "protein", metab = "metabolite", mirna_ve = "mirna",
                           microb = "target_list")
OA_PATHCRAFT_EV_NAMESPACE <- c(tx = "hgnc", sc = "hgnc", prot = "hgnc", metab = "symbol", mirna_ve = "mirbase",
                               microb = "hgnc")
OA_PATHCRAFT_MAX_RECORDS <- 200000L

# Registros (FeatureRecord) de una matriz de evidencia (M10-15, M10-28): uno por entidad y celda `meta` de una capa con
# tipo en craftomics/1.0. `stat` = estimate/se del metaanalisis (estadistico estandarizado, no una z estricta);
# `log2_fc` = estimate solo con effect_type log2FC_t. Devuelve `features` y `skipped_cells` (las celdas de `cells`
# cuya capa no tiene tipo). Mas de `limit` registros: error antes de escribir nada.
pathcraft_evidence_records <- function(matrix, cells, limit = OA_PATHCRAFT_MAX_RECORDS) {
  ex <- matrix[matrix$status == "meta" & matrix$capa %in% names(OA_PATHCRAFT_EV_LAYER), , drop = FALSE]
  if (nrow(ex) > limit) {
    stop(sprintf("La matriz de evidencia dar\u00eda %d registros y el contrato craftomics/1.0 admite como mucho %d.",
                 nrow(ex), as.integer(limit)), call. = FALSE)
  }
  stat <- ex$estimate / ex$se
  stat[!is.finite(stat)] <- NA_real_
  n <- nrow(ex)
  features <- data.frame(
    feature_id = as.character(ex$entity), raw_id = as.character(ex$entity), display_name = rep(NA_character_, n),
    id_namespace = unname(OA_PATHCRAFT_EV_NAMESPACE[ex$capa]),
    layer = unname(OA_PATHCRAFT_EV_LAYER[ex$capa]), source_list = as.character(ex$cell_id),
    log2_fc = ifelse(ex$effect_type == "log2FC_t", ex$estimate, NA_real_), stat = stat, p_value = ex$p_value,
    adj_p_value = ex$fdr, vip = rep(NA_real_, n), p_corr = rep(NA_real_, n), stability = rep(NA_real_, n),
    smiles = rep(NA_character_, n), inchikey = rep(NA_character_, n), in_background = rep("true", n),
    is_significant_override = rep("", n), stringsAsFactors = FALSE)
  skip <- cells[!cells$capa %in% names(OA_PATHCRAFT_EV_LAYER), c("cell_id", "capa"), drop = FALSE]
  skipped <- data.frame(cell_id = as.character(skip$cell_id), capa = as.character(skip$capa),
                        reason = rep("capa sin tipo en craftomics/1.0", nrow(skip)), stringsAsFactors = FALSE)
  list(features = features, skipped_cells = skipped)
}

# Rama de oa_export_pathcraft para un run de evidence_matrix (M10-15): un solo paquete multicapa con una `source_list`
# por celda. Escribe `<proyecto>_<run>_evidence.craftomics.zip` en `runs/<run>/pathcraft/`.
pathcraft_export_evidence <- function(project, run, run_dir, man, st, analyze, organ) {
  rd <- function(n) {
    as.data.frame(nanoparquet::read_parquet(file.path(run_dir, st$outputs[[n]]$file)), stringsAsFactors = FALSE)
  }
  rec <- pathcraft_evidence_records(rd("matrix"), rd("cells"))
  feats <- rec$features
  if (!nrow(feats)) {
    stop("La matriz de evidencia no tiene celdas meta exportables a craftomics/1.0.", call. = FALSE)
  }
  cr <- craftomics_env()
  out_dir <- file.path(run_dir, "pathcraft")
  dir.create(out_dir, showWarnings = FALSE)
  bundle <- file.path(out_dir, paste0(basename(project), "_", run, "_evidence.craftomics.zip"))
  skip_note <- if (nrow(rec$skipped_cells)) {
    sprintf(" Celdas sin tipo en craftomics/1.0 (no exportadas): %s.",
            paste(rec$skipped_cells$cell_id, collapse = ", "))
  } else {
    ""
  }
  cr$export_craftomics(feats, bundle, experiment_id = paste0(basename(project), "_", run),
                       title = paste("Omics Analyst", basename(project), "evidence matrix"),
                       contrast_name = "evidence_matrix", organism = "homo_sapiens", organ = organ,
                       normalization = paste0("Omics Analyst run ", run, " (evidence_matrix; method ",
                                              "oa_evidence_matrix)"),
                       notes = sprintf(paste0("Omics Analyst %s; un registro por entidad y celda meta; stat = ",
                                              "estimate/se del metaan\u00e1lisis (estad\u00edstico estandarizado, no ",
                                              "una z estricta).%s"), man$omics_analyst, skip_note))
  exe <- pathcraft_cli()
  ins <- suppressWarnings(system2(exe, c("inspect", "--workspace", shQuote(out_dir), "--bundle", shQuote(bundle)),
                                  stdout = TRUE, stderr = TRUE))
  if ((attr(ins, "status") %||% 0L) != 0) {
    stop("pathcraft-cli inspect rechaz\u00f3 el zip: ", paste(utils::tail(ins, 5), collapse = " "), call. = FALSE)
  }
  base <- sub("\\.craftomics\\.zip$", "", basename(bundle))
  writeLines(ins, file.path(out_dir, paste0(base, ".inspect.json")))
  analysis <- NULL
  if (analyze) {
    res_dir <- file.path(out_dir, paste0(base, "_analysis"))
    args <- c("analyze", "--workspace", shQuote(out_dir), "--bundle", shQuote(bundle), "--out-dir", shQuote(res_dir),
              "--title", shQuote(paste("Omics Analyst", basename(project), "evidence matrix")))
    an <- suppressWarnings(system2(exe, args, stdout = TRUE, stderr = TRUE))
    if ((attr(an, "status") %||% 0L) != 0) {
      stop("pathcraft-cli analyze fall\u00f3: ", paste(utils::tail(an, 5), collapse = " "), call. = FALSE)
    }
    analysis <- res_dir
  }
  lay <- table(feats$layer)
  list(bundle = bundle, inspect = paste(ins, collapse = "\n"), n_features = nrow(feats), n_mapped = nrow(feats),
       species = "human", has_vip = FALSE,
       layers = data.frame(layer = names(lay), step = st$id, n_features = as.integer(lay), stringsAsFactors = FALSE),
       skipped_cells = rec$skipped_cells, analysis = analysis)
}

#' Exporta un contraste de un run a PathCraft
#'
#' Con varios pasos (`steps`), cada uno de un bloque de capa distinta, el mismo contraste de todos va a un solo
#' paquete multicapa (T50). Con `edges = TRUE`, las correlaciones de Spearman entre features de capas distintas,
#' sobre las muestras comunes, van como aristas empiricas (T51).
#'
#' @param project Carpeta del proyecto.
#' @param run Identificador del run.
#' @param contrast Contraste (por defecto, el primero del diferencial).
#' @param step Paso del diferencial (por defecto, el primero del run con tabla `de` o `ttest`).
#' @param analyze Ejecutar ademas `pathcraft-cli analyze`.
#' @param organ Organo para el contexto de tejido de PathCraft (opcional).
#' @param steps Varios pasos del diferencial, uno por capa (sustituye a `step`).
#' @param edges Anadir las correlaciones entre capas (|rho| >= 0,7 y FDR <= 0,05; como mucho 500).
#' @return Lista con `bundle`, `inspect` (JSON de `pathcraft-cli inspect`), `n_features`, `n_mapped`, `layers`,
#'   `analysis` y, con `edges`, `n_edges`, `n_common_samples` y `edges`.
#' @export
oa_export_pathcraft <- function(project, run, contrast = "", step = "", analyze = FALSE, organ = "",
                                steps = character(0), edges = FALSE) {
  project <- normalizePath(project)
  if (!grepl("^[0-9]{8}-[0-9]{6}-[0-9a-f]{6}$", run)) stop("Identificador de run no v\u00e1lido.", call. = FALSE)
  run_dir <- file.path(project, "runs", run)
  man <- jsonlite::read_json(file.path(run_dir, "manifest.json"))
  proj <- oa_read_project(project)
  # T68 (M10-15): un run de evidence_matrix se exporta como un paquete multicapa, con una source_list por celda
  ev_steps <- Filter(function(s) identical(s$module, "evidence_matrix"), man$steps)
  if (length(ev_steps)) {
    want <- as.character(unlist(steps))
    if (!length(want) && nzchar(step)) want <- step
    ids <- vapply(ev_steps, `[[`, "", "id")
    if (length(want) > 1L || (length(want) == 1L && !want %in% ids)) {
      stop("El run no tiene un paso evidence_matrix en '", paste(want, collapse = "', '"), "'.", call. = FALSE)
    }
    st <- ev_steps[[if (length(want)) match(want, ids) else 1L]]
    return(pathcraft_export_evidence(project, run, run_dir, man, st, analyze, organ))
  }
  de_steps <- Filter(function(s) any(c("de", "ttest") %in% names(s$outputs)), man$steps)
  wanted <- as.character(unlist(steps))
  if (!length(wanted) && nzchar(step)) wanted <- step
  if (length(wanted)) {
    ids <- vapply(de_steps, `[[`, "", "id")
    miss <- setdiff(wanted, ids)
    if (length(miss)) stop("El run no tiene un an\u00e1lisis diferencial en '", miss[1], "'.", call. = FALSE)
    de_steps <- de_steps[match(wanted, ids)]
  } else if (length(de_steps)) {
    de_steps <- de_steps[1]
  }
  if (!length(de_steps)) stop("El run no tiene un an\u00e1lisis diferencial.", call. = FALSE)
  layers <- vapply(de_steps, function(s) proj$blocks[[s$params$block]]$layer %||% "proteomica", "")
  if (anyDuplicated(layers)) {
    stop("Dos pasos de la misma capa (", layers[anyDuplicated(layers)], "): un paquete lleva una tabla por capa.",
         call. = FALSE)
  }
  if (isTRUE(edges) && length(de_steps) < 2) {
    stop("Las aristas entre capas necesitan dos pasos de capas distintas (steps).", call. = FALSE)
  }
  parts <- list()
  for (st in de_steps) {
    p <- pathcraft_step_table(run_dir, man, proj, st, contrast)
    if (!nzchar(contrast)) contrast <- p$contrast
    parts[[st$id]] <- p
  }
  cr <- craftomics_env()
  feats <- do.call(rbind, lapply(parts, function(p) {
    cr$craftomics_from_table(p$df, layer = OA_PATHCRAFT_LAYER[[p$layer]],
                             id_namespace = OA_PATHCRAFT_NAMESPACE[[p$layer]], contrast = contrast)
  }))
  rownames(feats) <- NULL
  species <- parts[[1]]$species
  ed <- if (isTRUE(edges)) pathcraft_cross_edges(project, parts) else NULL
  out_dir <- file.path(run_dir, "pathcraft")
  dir.create(out_dir, showWarnings = FALSE)
  safe <- gsub("[^A-Za-z0-9_.-]+", "_", contrast)
  bundle <- file.path(out_dir, paste0(safe, ".craftomics.zip"))
  modules <- paste(unique(vapply(de_steps, `[[`, "", "module")), collapse = ", ")
  edge_note <- if (is.null(ed)) "" else sprintf(paste(" Aristas entre capas: %d (Spearman sobre %d muestras comunes,",
                                                      "|rho| >= 0,7 y FDR de Benjamini-Hochberg <= 0,05)."),
                                                ed$n, ed$n_common)
  cr$export_craftomics(feats, bundle, experiment_id = paste0(basename(project), "_", run),
                       title = paste("Omics Analyst", basename(project), contrast), contrast_name = safe,
                       organism = "homo_sapiens", organ = organ,
                       normalization = paste0("Omics Analyst run ", run, " (", modules, ")"),
                       empirical_edges = if (is.null(ed) || !ed$n) NULL else
                         ed$edges[c("source_id", "target_id", "weight", "p_value", "method")],
                       notes = sprintf("Omics Analyst %s; especie de origen %s; s\u00edmbolos humanos %s.%s",
                                       man$omics_analyst, species,
                                       if (species == "human") "directos" else "v\u00eda HCOP (KB de PathCraft)",
                                       edge_note))
  exe <- pathcraft_cli()
  ins <- suppressWarnings(system2(exe, c("inspect", "--workspace", shQuote(out_dir), "--bundle", shQuote(bundle)),
                                  stdout = TRUE, stderr = TRUE))
  status <- attr(ins, "status") %||% 0L
  if (status != 0) stop("pathcraft-cli inspect rechaz\u00f3 el zip: ", paste(utils::tail(ins, 5), collapse = " "),
                        call. = FALSE)
  writeLines(ins, file.path(out_dir, paste0(safe, ".inspect.json")))
  analysis <- NULL
  if (analyze) {
    res_dir <- file.path(out_dir, paste0(safe, "_analysis"))
    args <- c("analyze", "--workspace", shQuote(out_dir), "--bundle", shQuote(bundle), "--out-dir", shQuote(res_dir),
              "--title", shQuote(paste("Omics Analyst", contrast)))
    an <- suppressWarnings(system2(exe, args, stdout = TRUE, stderr = TRUE))
    if ((attr(an, "status") %||% 0L) != 0) {
      stop("pathcraft-cli analyze fall\u00f3: ", paste(utils::tail(an, 5), collapse = " "), call. = FALSE)
    }
    analysis <- res_dir
  }
  out <- list(bundle = bundle, inspect = paste(ins, collapse = "\n"), n_features = nrow(feats),
              n_mapped = sum(vapply(parts, function(p) sum(!is.na(p$df$hs_symbol)), 1L)), species = species,
              has_vip = any(vapply(parts, function(p) isTRUE(p$has_vip), logical(1))),
              layers = data.frame(layer = unname(OA_PATHCRAFT_LAYER[layers]), step = names(parts),
                                  n_features = vapply(parts, function(p) nrow(p$df), 1L), stringsAsFactors = FALSE),
              analysis = analysis)
  if (!is.null(ed)) out <- c(out, list(n_edges = ed$n, n_common_samples = ed$n_common, edges = ed$edges))
  out
}

oa_is_abs_path <- function(path) {
  is.character(path) && length(path) == 1L && !is.na(path) && grepl("^(/|[A-Za-z]:[/\\\\]|\\\\\\\\)", path)
}

# Ruta canonica sin exigir que exista: se normaliza el ancestro existente mas profundo (resuelve symlinks y `..`
# reales) y se vuelve a anadir la cola inexistente resolviendo `.`, `..` y `//` de forma lexica.
oa_canonical_path <- function(path) {
  path <- gsub("\\", "/", path, fixed = TRUE)
  comps <- strsplit(path, "/", fixed = TRUE)[[1]]
  comps <- comps[nzchar(comps)]
  prefix <- if (startsWith(path, "/")) "/" else ""
  k <- length(comps)
  while (k > 0L) {
    cand <- paste0(prefix, paste(comps[seq_len(k)], collapse = "/"))
    if (file.exists(cand)) break
    k <- k - 1L
  }
  base <- if (k > 0L) normalizePath(paste0(prefix, paste(comps[seq_len(k)], collapse = "/")),
                                    winslash = "/", mustWork = FALSE) else
    if (nzchar(prefix)) "/" else ""
  tail_c <- comps[-seq_len(k)]
  out <- character(0)
  for (cmp in tail_c) {
    if (identical(cmp, ".")) next
    if (identical(cmp, "..")) {
      if (length(out)) out <- out[-length(out)] else base <- dirname(base)
    } else {
      out <- c(out, cmp)
    }
  }
  res <- paste(c(sub("/+$", "", base), out), collapse = "/")
  if (!nzchar(res)) "/" else res
}

# TRUE si `path` es (o no puede demostrarse que no es) parte del arbol comun `$CRAFT_DATA_DIR/knowledge` (DEC-4c275021).
# Falla cerrado: una ruta relativa se considera comun.
oa_is_common_kb_dir <- function(path) {
  if (!oa_is_abs_path(path)) return(TRUE)
  norm <- oa_canonical_path(path)
  roots <- character(0)
  craft_env <- trimws(Sys.getenv("CRAFT_DATA_DIR", ""))
  if (nzchar(craft_env)) roots <- c(roots, file.path(craft_env, "knowledge"))
  roots <- c(roots, file.path(path.expand("~"), "Datos", "CraftBio", "knowledge"))
  norm_roots <- vapply(roots, function(r) if (oa_is_abs_path(r)) oa_canonical_path(r) else NA_character_, "")
  norm_roots <- norm_roots[!is.na(norm_roots)]
  if (nzchar(craft_env) && !oa_is_abs_path(craft_env)) return(TRUE)
  any(vapply(norm_roots, function(r) identical(norm, r) || startsWith(norm, paste0(r, "/")), logical(1)))
}

# SHA-256 de las salidas de los pasos exportados, recalculado sobre results/ y contrastado con manifest.json.
# Devuelve list(primary = hash de la tabla diferencial del primer paso, all = todos los hashes de esas salidas).
oa_step_output_sha256s <- function(project, run, step_ids) {
  run_dir <- file.path(normalizePath(project, mustWork = FALSE), "runs", run)
  man <- jsonlite::read_json(file.path(run_dir, "manifest.json"))
  hashes <- character(0)
  primary <- NA_character_
  for (st in Filter(function(s) s$id %in% step_ids, man$steps)) {
    for (nm in names(st$outputs)) {
      o <- st$outputs[[nm]]
      f <- file.path(run_dir, o$file)
      if (is.null(o$file) || is.null(o$sha256) || !file.exists(f)) next
      actual <- tolower(digest::digest(file = f, algo = "sha256"))
      if (!identical(actual, tolower(trimws(as.character(o$sha256))))) {
        stop("El SHA-256 de ", o$file, " no coincide con el de runs/", run, "/manifest.json: ",
             "el resultado se modific\u00f3 tras el run.", call. = FALSE)
      }
      hashes <- c(hashes, actual)
      if (is.na(primary) && nm %in% c("de", "ttest") && identical(st$id, step_ids[1])) primary <- actual
    }
  }
  list(primary = primary, all = unique(hashes))
}

#' Prepara un overlay de un contraste en staging para CraftBio KB v3 mediante `pathcraft-cli ingest-and-commit`
#'
#' Exporta primero el paquete `.craftomics.zip` enriquecido (incluyendo `VIP` y `p_corr` si hay PLS-DA/OPLS-DA) y
#' delega en `pathcraft-cli ingest-and-commit` con un preset de `BiologicalContext v2`, escribiendo unicamente en el
#' directorio de staging de la capsula (`DEC-2201f47c`). La promocion al almacen comun corresponde exclusivamente a
#' `fw` (`craftbio-kb-promote`) tras confirmacion interactiva de SM.
#'
#' @param project Carpeta del proyecto.
#' @param run Identificador del run.
#' @param mode `repository` (Capa 1, solo interpretacion) u `own` (Capa 2 + capsula SHA-256).
#' @param study_id Identificador unico del estudio en la KB.
#' @param title Titulo legible del estudio.
#' @param preset Preset de `BiologicalContext v2`: `human-plasma-ckd` (por defecto), `human-serum-cvd`,
#'   `human-kidney-biopsy`, `mouse-kidney-btbr`, `mouse-kidney-c57bl6j`, `mouse-liver-obesity` o `human-pbmc-scrna`.
#' @param accession Accesion publica (`GSE...`, `PXD...`, `DOI:...`) o `CAPSULE:...`.
#' @param contrast Contraste (vacio = primero).
#' @param step Paso diferencial (vacio = primero).
#' @param organ Organo opcional.
#' @param disease Enfermedad primaria opcional (override sobre el preset).
#' @param comorbidities Comorbilidades separadas por coma opcionales.
#' @param control Brazo control humano opcional sobre el preset (`healthy_volunteer`, `disease_control_matched`,
#'   `nested_case_control_matched`, `paired_adjacent_normal`, `longitudinal_baseline` u `other`).
#' @param subregion Subregion anatomica opcional sobre el preset (texto o CURIE UBERON, p. ej. `UBERON:0001225`).
#' @param dry_run Si `TRUE`, valida y previsualiza sin escribir en la KB.
#' @param staging_dir Carpeta de staging de la capsula (fallback `FW_KB_STAGING_DIR`); obligatoria si `dry_run = FALSE`.
#' @param capsule Capsula de origen para procedencia B3 (fallback `FW_CAPSULE` / `CRAFTBIO_CAPSULE`); obligatoria si
#'   `dry_run = FALSE`.
#' @param result_sha256 SHA-256 opcional de 64 hex de una salida del paso exportado (se recalcula sobre `results/` y se
#'   contrasta con `manifest.json`; el hash del `.craftomics.zip` no se acepta). Por defecto, el de la tabla
#'   diferencial.
#' @param publication_status Estado de publicacion B3 (`validado_no_publicado` o `publicado`).
#' @return Lista parseada del informe JSON emitido por `pathcraft-cli ingest-and-commit`.
#' @export
oa_commit_craftbio_kb <- function(project, run, mode = "own", study_id = "", title = "",
                                  preset = "human-plasma-ckd", accession = "", contrast = "",
                                  step = "", organ = "", disease = "", comorbidities = "",
                                  control = "", subregion = "", dry_run = FALSE,
                                  staging_dir = "", capsule = "", result_sha256 = "",
                                  publication_status = "validado_no_publicado") {
  pub_status <- tolower(trimws(as.character(publication_status %||% "validado_no_publicado")))
  if (!pub_status %in% c("validado_no_publicado", "publicado")) {
    stop("publication_status invalido: '", pub_status,
         "' (esperado: validado_no_publicado o publicado).", call. = FALSE)
  }
  res_sha_in <- trimws(as.character(result_sha256 %||% ""))
  if (nzchar(res_sha_in) && !grepl("^[0-9a-fA-F]{64}$", res_sha_in)) {
    stop("result_sha256 debe ser un resumen SHA-256 de 64 caracteres hexadecimales.", call. = FALSE)
  }
  run_clean <- trimws(as.character(run %||% ""))
  if (!nzchar(run_clean)) {
    stop("Identificador de run obligatorio para procedencia B3.", call. = FALSE)
  }
  stage_eff <- trimws(as.character(staging_dir %||% ""))
  if (!nzchar(stage_eff)) stage_eff <- trimws(Sys.getenv("FW_KB_STAGING_DIR", ""))
  cap_eff <- trimws(as.character(capsule %||% ""))
  if (!nzchar(cap_eff)) cap_eff <- trimws(Sys.getenv("FW_CAPSULE", ""))
  if (!nzchar(cap_eff)) cap_eff <- trimws(Sys.getenv("CRAFTBIO_CAPSULE", ""))

  if (!isTRUE(dry_run)) {
    if (!nzchar(stage_eff)) {
      stop(
        "Se requiere staging_dir (o FW_KB_STAGING_DIR) cuando dry_run = FALSE; ",
        "la escritura directa en packs comunes de CraftBio KB esta prohibida (DEC-2201f47c).",
        call. = FALSE
      )
    }
    if (!oa_is_abs_path(stage_eff)) {
      stop("staging_dir debe ser una ruta absoluta (carpeta de staging de la capsula): '", stage_eff, "'.",
           call. = FALSE)
    }
    if (oa_is_common_kb_dir(stage_eff)) {
      stop(
        "Escritura directa en la KB comun de CraftBio (knowledge/) prohibida (DEC-2201f47c, DEC-4c275021): '",
        stage_eff, "'. Usa un directorio de staging de la capsula y promociona via fw.",
        call. = FALSE
      )
    }
    if (!nzchar(cap_eff)) {
      stop(
        "Procedencia B3 obligatoria (DEC-2201f47c): indica capsule (o FW_CAPSULE / CRAFTBIO_CAPSULE) ",
        "cuando dry_run = FALSE.",
        call. = FALSE
      )
    }
  }

  exp_res <- oa_export_pathcraft(project, run_clean, contrast = contrast, step = step,
                                 analyze = FALSE, organ = organ)
  bundle <- exp_res$bundle
  out_dir <- dirname(bundle)
  if (!nzchar(study_id)) {
    study_id <- toupper(gsub("[^A-Za-z0-9_-]+", "-", paste0("OA-", basename(project), "-", substr(run_clean, 1, 8))))
  }
  if (!nzchar(title)) title <- paste("Omics Analyst:", basename(project), if (nzchar(contrast)) contrast else run_clean)
  if (!nzchar(accession)) {
    accession <- if (identical(mode, "own")) paste0("CAPSULE:oa-", basename(project)) else ""
  }

  # result_sha256: solo salidas del paso exportado, recalculadas sobre results/ y contrastadas con manifest.json
  # (el hash del .craftomics.zip, generado en esta misma llamada, es autorreferente y no se acepta).
  shas <- oa_step_output_sha256s(project, run_clean, exp_res$layers$step)
  if (nzchar(res_sha_in)) {
    sha_eff <- tolower(res_sha_in)
    if (!sha_eff %in% shas$all) {
      stop(
        "result_sha256 ('", sha_eff, "') no corresponde a ninguna salida del paso exportado (",
        paste(exp_res$layers$step, collapse = ", "), ") en runs/", run_clean, "/manifest.json.",
        call. = FALSE
      )
    }
  } else {
    if (is.na(shas$primary)) {
      stop("No se pudo determinar el SHA-256 de la tabla del paso exportado; indica result_sha256.", call. = FALSE)
    }
    sha_eff <- shas$primary
  }
  promoted_utc <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  prov <- list(
    source_capsule = cap_eff,
    run_id = run_clean,
    result_sha256 = sha_eff,
    promoted_utc = promoted_utc,
    publication_status = pub_status
  )

  exe <- pathcraft_cli()
  args <- c(
    "ingest-and-commit",
    "--workspace", shQuote(out_dir),
    "--mode", shQuote(mode),
    "--study-id", shQuote(study_id),
    "--title", shQuote(title),
    "--contrast-name", shQuote(if (nzchar(contrast)) contrast else "Contrast"),
    "--accession", shQuote(accession),
    "--preset", shQuote(preset),
    "--bundle", shQuote(bundle)
  )
  if (nzchar(organ)) args <- c(args, "--organ", shQuote(organ))
  if (nzchar(disease)) args <- c(args, "--disease", shQuote(disease))
  if (nzchar(comorbidities)) args <- c(args, "--comorbidities", shQuote(comorbidities))
  if (nzchar(control)) args <- c(args, "--control", shQuote(control))
  if (nzchar(subregion)) args <- c(args, "--subregion", shQuote(subregion))
  if (isTRUE(dry_run)) {
    args <- c(args, "--dry-run")
  } else {
    # Exige pathcraft-cli con soporte B3/staging (nunca oculta la falta de procedencia ni escribe en comun)
    args <- c(
      args,
      "--staging-dir", shQuote(stage_eff),
      "--capsule", shQuote(cap_eff),
      "--run-id", shQuote(run_clean),
      "--result-sha256", shQuote(sha_eff),
      "--publication-status", shQuote(pub_status)
    )
  }
  out <- suppressWarnings(system2(exe, args, stdout = TRUE, stderr = TRUE))
  status <- attr(out, "status") %||% 0L
  if (status != 0L) {
    stop("pathcraft-cli ingest-and-commit fallo: ", paste(utils::tail(out, 8), collapse = " "), call. = FALSE)
  }
  txt <- paste(out, collapse = "\n")
  parsed <- tryCatch(jsonlite::fromJSON(txt, simplifyVector = FALSE), error = function(e) list(raw = txt))
  parsed$bundle <- bundle
  parsed$has_vip <- exp_res$has_vip
  if (is.null(parsed$provenance)) parsed$provenance <- prov
  parsed
}

# Tabla de un paso del diferencial para PathCraft: el contraste pedido, con el símbolo humano de cada feature.
pathcraft_step_table <- function(run_dir, man, proj, st, contrast) {
  out_name <- if ("de" %in% names(st$outputs)) "de" else "ttest"
  de <- as.data.frame(nanoparquet::read_parquet(file.path(run_dir, st$outputs[[out_name]]$file)))
  if ("contrast" %in% names(de)) {
    if (!nzchar(contrast)) contrast <- unique(de$contrast)[1]
    if (!contrast %in% de$contrast) {
      stop("No existe el contraste '", contrast, "' en el paso '", st$id, "'.", call. = FALSE)
    }
    de <- de[de$contrast == contrast, , drop = FALSE]
  } else if (!nzchar(contrast)) {
    contrast <- st$id
  }
  block <- st$params$block
  map_steps <- Filter(function(s) identical(s$module, "id_mapping") && identical(s$params$block, block), man$steps)
  species <- if (length(map_steps)) map_steps[[1]]$params$species else "auto"
  if (identical(species, "auto")) species <- proj$organism %||% "human"
  if (length(map_steps)) {
    mp <- as.data.frame(nanoparquet::read_parquet(file.path(run_dir, map_steps[[1]]$outputs$id_mapping$file)))
    mp <- mp[mp$status == "mapped", c("feature_id", "symbol")]
  } else if (species == "human") {
    mp <- data.frame(feature_id = de$feature_id, symbol = toupper(de$feature_id))
  } else {
    stop("Para ", species, " a\u00f1ade antes un paso ID mapping (s\u00edmbolos humanos v\u00eda HCOP).", call. = FALSE)
  }
  df <- data.frame(accession = de$feature_id, hs_symbol = mp$symbol[match(de$feature_id, mp$feature_id)],
                   contrast = contrast, stringsAsFactors = FALSE)
  pick <- function(cands) {
    c <- intersect(cands, names(de))
    if (length(c)) de[[c[1]]] else rep(NA_real_, nrow(de))
  }
  df$logFC <- pick(c("logFC", "log2fc"))
  df$stat <- pick(c("t", "stat", "statistic"))
  df$P.Value <- pick(c("P.Value", "p.value", "pvalue"))
  df$adj.P.Val <- pick(c("adj.P.Val", "FDR", "fdr"))

  # Adjuntar VIP y p_corr del paso OPLS-DA o PLS-DA del mismo bloque (si existe en el run)
  vip_steps <- Filter(function(s) {
    (s$module %in% c("oplsda", "plsda")) && identical(s$params$block, block) && "vip" %in% names(s$outputs)
  }, man$steps)
  if (length(vip_steps)) {
    vs <- vip_steps[[length(vip_steps)]]
    vt <- as.data.frame(nanoparquet::read_parquet(file.path(run_dir, vs$outputs$vip$file)))
    idx_v <- match(de$feature_id, vt$feature_id)
    if ("VIP" %in% names(vt)) df$VIP <- vt$VIP[idx_v]
    if ("p_corr" %in% names(vt)) df$p_corr <- vt$p_corr[idx_v]
  }

  list(df = df, mp = mp, contrast = contrast, block = block, layer = proj$blocks[[block]]$layer %||% "proteomica",
       species = species, cache_key = st$cache_key, step = st$id,
       has_vip = "VIP" %in% names(df) && any(!is.na(df$VIP)))
}

# Correlaciones de Spearman entre features de capas distintas, sobre la matriz que usó cada diferencial (la de su
# caché) y las muestras comunes. Se quedan |rho| >= 0,7 con FDR de Benjamini-Hochberg <= 0,05 sobre todos los pares
# entre capas, como mucho 500, por |rho| decreciente. Un símbolo presente en dos capas no entra.
pathcraft_cross_edges <- function(project, parts, min_abs = 0.7, max_q = 0.05, max_edges = 500L) {
  mats <- lapply(parts, function(p) {
    f <- file.path(project, ".oa_cache", paste0(p$cache_key, ".rds"))
    if (!file.exists(f)) {
      stop("No est\u00e1 la cach\u00e9 del paso '", p$step, "': vuelve a ejecutar la receta para calcular las aristas.",
           call. = FALSE)
    }
    m <- readRDS(f)$ds$blocks[[p$block]]$assay
    sym <- toupper(p$mp$symbol[match(rownames(m), p$mp$feature_id)])
    keep <- !is.na(sym) & !duplicated(sym)
    m <- m[keep, , drop = FALSE]
    rownames(m) <- sym[keep]
    m
  })
  dup <- unlist(lapply(mats, rownames))
  dup <- unique(dup[duplicated(dup)])
  mats <- lapply(mats, function(m) m[!rownames(m) %in% dup, , drop = FALSE])
  common <- sort(Reduce(intersect, lapply(mats, colnames)))
  empty <- data.frame(source_id = character(0), target_id = character(0), weight = numeric(0), p_value = numeric(0),
                      q_value = numeric(0), method = character(0), stringsAsFactors = FALSE)
  if (length(common) < 6L) return(list(edges = empty, n = 0L, n_common = length(common)))
  rows <- list()
  pairs <- utils::combn(seq_along(mats), 2L, simplify = FALSE)
  for (pr in pairs) {
    a <- mats[[pr[1]]][, common, drop = FALSE]
    b <- mats[[pr[2]]][, common, drop = FALSE]
    r <- suppressWarnings(stats::cor(t(a), t(b), method = "spearman", use = "pairwise.complete.obs"))
    n <- crossprod(!is.na(t(a)), !is.na(t(b)))
    df <- pmax(1, n - 2)
    p <- 2 * stats::pt(-abs(r * sqrt(df / pmax(1e-12, 1 - r^2))), df = df)
    p[n < 6 | !is.finite(r)] <- NA
    ix <- which(!is.na(p), arr.ind = TRUE)
    rows[[length(rows) + 1L]] <- data.frame(source_id = rownames(a)[ix[, 1]], target_id = rownames(b)[ix[, 2]],
                                            weight = r[ix], p_value = p[ix], stringsAsFactors = FALSE)
  }
  all <- do.call(rbind, rows)
  all$q_value <- stats::p.adjust(all$p_value, "BH")
  e <- all[abs(all$weight) >= min_abs & all$q_value <= max_q, , drop = FALSE]
  e <- e[order(-abs(e$weight), e$source_id, e$target_id), , drop = FALSE]
  e <- utils::head(e, max_edges)
  e$weight <- round(e$weight, 4)
  e$p_value <- signif(e$p_value, 4)
  e$q_value <- signif(e$q_value, 4)
  e$method <- rep("spearman_corr_cross_layer", nrow(e))
  rownames(e) <- NULL
  if (!nrow(e)) e <- empty
  list(edges = e, n = nrow(e), n_common = length(common))
}
