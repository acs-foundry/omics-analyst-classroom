# Importadores de microbioma (T29): ASV/OTU, taxonomía, .biom, .qza, MetaPhlAn y HUMAnN.

OA_TAX_RANKS <- c("Kingdom", "Phylum", "Class", "Order", "Family", "Genus", "Species")
OA_TAX_PREFIX <- c(k = "Kingdom", d = "Kingdom", p = "Phylum", c = "Class", o = "Order", f = "Family", g = "Genus",
                   s = "Species")

# Taxonomía en texto («d__Bacteria; p__Firmicutes; …», «k__…|p__…», «D_0__…», o sin prefijos) a rangos.
parse_taxonomy <- function(x) {
  out <- matrix(NA_character_, length(x), length(OA_TAX_RANKS), dimnames = list(NULL, OA_TAX_RANKS))
  for (i in seq_along(x)) {
    if (is.na(x[i]) || !nzchar(trimws(x[i]))) next
    parts <- trimws(strsplit(x[i], "[;|]")[[1]])
    parts <- parts[nzchar(parts)]
    for (j in seq_along(parts)) {
      p <- parts[j]
      pre <- tolower(sub("^([a-zA-Z])_+.*$", "\\1", p))
      silva <- grepl("^D_[0-9]+__", p)
      rank <- if (silva) OA_TAX_RANKS[min(as.integer(sub("^D_([0-9]+)__.*$", "\\1", p)) + 1L, 7L)] else
        if (grepl("^[a-zA-Z]_+", p) && pre %in% names(OA_TAX_PREFIX)) OA_TAX_PREFIX[[pre]] else
          if (j <= 7L) OA_TAX_RANKS[j] else NA_character_
      if (is.na(rank) || grepl("^t_", p)) next
      val <- sub("^(D_[0-9]+__|[a-zA-Z]_+)", "", p)
      val <- trimws(gsub("_", " ", val))
      out[i, rank] <- if (nzchar(val) && !tolower(val) %in% c("unassigned", "uncultured", "na")) val else NA_character_
    }
  }
  as.data.frame(out, stringsAsFactors = FALSE)
}

micro_block <- function(m, feature_meta, counts = TRUE) {
  if (any(m < 0, na.rm = TRUE)) stop("Hay valores negativos en la tabla de microbioma.", call. = FALSE)
  m[is.na(m)] <- 0
  if (counts && any(m != round(m))) counts <- FALSE
  list(assay = m, orientation = "features_rows", counts = counts,
       sample_meta = data.frame(sample_id = colnames(m), stringsAsFactors = FALSE), feature_meta = feature_meta)
}

# Tabla de ASV/OTU: primera columna id; columnas numéricas = muestras; una columna de taxonomía opcional.
read_asv <- function(path) {
  df <- read_any_table(path, NULL)
  names(df)[1] <- "feature_id"
  tax_col <- grep("^(taxonomy|taxon|consensus.?lineage|lineage)$", names(df), ignore.case = TRUE, value = TRUE)[1]
  num <- vapply(df, function(v) is.numeric(v) || all(!is.na(suppressWarnings(as.numeric(v[!is.na(v) & v != ""])))),
                logical(1))
  num[1] <- FALSE
  if (!is.na(tax_col)) num[tax_col] <- FALSE
  if (!any(num)) stop("La tabla de ASV/OTU no tiene columnas num\u00e9ricas de muestras.", call. = FALSE)
  m <- as.matrix(as.data.frame(lapply(df[num], function(v) as.numeric(v)), check.names = FALSE))
  ids <- as.character(df$feature_id)
  check_unique(ids, "identificadores de ASV/OTU")
  dimnames(m) <- list(ids, names(df)[num])
  fm <- data.frame(feature_id = ids, stringsAsFactors = FALSE)
  if (!is.na(tax_col)) {
    tx <- as.character(df[[tax_col]])
    fm <- cbind(fm, taxonomy = tx, parse_taxonomy(tx))
  }
  micro_block(m, fm)
}

biom_block <- function(path) {
  b <- suppressWarnings(biomformat::read_biom(path))
  m <- as.matrix(biomformat::biom_data(b))
  storage.mode(m) <- "double"
  ids <- rownames(m)
  fm <- data.frame(feature_id = ids, stringsAsFactors = FALSE)
  om <- tryCatch(biomformat::observation_metadata(b), error = function(e) NULL)
  if (!is.null(om) && length(om)) {
    tax <- if (is.data.frame(om)) apply(om, 1, function(r) paste(stats::na.omit(r), collapse = ";")) else
      vapply(om, function(r) paste(unlist(r), collapse = ";"), "")
    tax <- unname(tax[match(ids, if (is.data.frame(om)) rownames(om) else names(om))])
    fm <- cbind(fm, taxonomy = tax, parse_taxonomy(tax))
  }
  micro_block(m, fm)
}

# .qza de QIIME 2: zip con <uuid>/metadata.yaml y <uuid>/data/ (feature-table.biom o taxonomy.tsv).
qza_contents <- function(path) {
  dir <- safe_unzip(path)
  meta <- list.files(dir, "^metadata\\.yaml$", recursive = TRUE, full.names = TRUE)
  meta <- meta[!grepl("/provenance/", meta)][1]
  if (is.na(meta)) stop("No parece un .qza de QIIME 2 (falta metadata.yaml).", call. = FALSE)
  type <- yaml::read_yaml(meta)$type
  data_dir <- file.path(dirname(meta), "data")
  list(type = type, data = data_dir)
}

read_qza <- function(path) {
  q <- qza_contents(path)
  if (grepl("^FeatureTable\\[(Frequency|RelativeFrequency)\\]", q$type)) {
    return(biom_block(file.path(q$data, "feature-table.biom")))
  }
  stop("El .qza es de tipo ", q$type, ": aqu\u00ed se importan tablas de frecuencias (la taxonom\u00eda se une con ",
       "el formato taxonomy).", call. = FALSE)
}

# Taxonomía aparte (taxonomy.tsv de QIIME 2 o .qza FeatureData[Taxonomy]): se une a un bloque existente.
read_taxonomy_table <- function(path) {
  if (grepl("\\.qza$", path, ignore.case = TRUE)) {
    q <- qza_contents(path)
    if (!grepl("^FeatureData\\[Taxonomy\\]", q$type)) {
      stop("El .qza no es de taxonom\u00eda (", q$type, ").", call. = FALSE)
    }
    path <- file.path(q$data, "taxonomy.tsv")
  }
  df <- utils::read.delim(path, check.names = FALSE, stringsAsFactors = FALSE, comment.char = "")
  df <- df[!grepl("^#", df[[1]]), , drop = FALSE]
  tc <- grep("^(taxon|taxonomy)$", names(df), ignore.case = TRUE, value = TRUE)[1]
  if (is.na(tc)) stop("La tabla de taxonom\u00eda necesita una columna Taxon o Taxonomy.", call. = FALSE)
  data.frame(feature_id = as.character(df[[1]]), taxonomy = as.character(df[[tc]]),
             parse_taxonomy(as.character(df[[tc]])), stringsAsFactors = FALSE)
}

attach_taxonomy <- function(project, block, file) {
  proj <- oa_read_project(project)
  if (is.null(proj$blocks[[block]])) {
    stop("No existe el bloque '", block, "' al que unir la taxonom\u00eda.", call. = FALSE)
  }
  tax <- read_taxonomy_table(file)
  f <- file.path(project, "data", block, "features.parquet")
  fm <- as.data.frame(nanoparquet::read_parquet(f))
  fm <- fm[setdiff(names(fm), c("taxonomy", OA_TAX_RANKS))]
  m <- match(fm$feature_id, tax$feature_id)
  fm <- cbind(fm, tax[m, setdiff(names(tax), "feature_id"), drop = FALSE])
  rownames(fm) <- NULL
  source <- copy_to_inputs(project, file) # antes de tocar features.parquet: si falla, el proyecto queda como estaba
  nanoparquet::write_parquet(fm, f)
  proj$blocks[[block]]$taxonomy <- list(source = source, sha256 = input_sha256(file), matched = sum(!is.na(m)))
  write_project(project, proj)
  list(block = block, n_features = nrow(fm), n_samples = proj$blocks[[block]]$n_samples, prior_state =
         proj$blocks[[block]]$prior_state$proposed,
       warning = if (any(is.na(m))) sprintf("%d features sin taxonom\u00eda.", sum(is.na(m))) else NULL)
}

# MetaPhlAn (merge_metaphlan_tables): clade_name [NCBI_tax_id] muestras…; abundancias relativas (%). `level` g (M15-4,
# por defecto en oa_import): filas cuyo ultimo rango es g__; s: filas s__ sin t__. UNCLASSIFIED no entra.
read_metaphlan <- function(path, level = "g") {
  lines <- readLines(path, warn = FALSE)
  hdr <- grep("^#?\\s*clade_name", lines)[1]
  if (is.na(hdr)) stop("No parece una tabla de MetaPhlAn (falta clade_name).", call. = FALSE)
  df <- utils::read.delim(text = paste(sub("^#\\s*", "", lines[hdr:length(lines)]), collapse = "\n"),
                          check.names = FALSE, stringsAsFactors = FALSE)
  clade <- df$clade_name
  last <- sub("^.*\\|", "", clade)
  keep <- startsWith(last, paste0(level, "__")) & !grepl("\\|t__", clade)
  if (!any(keep)) stop("No hay filas de nivel ", level, "__ en la tabla de MetaPhlAn.", call. = FALSE)
  samples <- setdiff(names(df), c("clade_name", "NCBI_tax_id", "clade_taxid"))
  m <- as.matrix(df[keep, samples, drop = FALSE])
  storage.mode(m) <- "double"
  ids <- sub("^[a-z]__", "", last[keep])
  colnames(m) <- sub("(_taxonomic_profile|_metaphlan_bugs_list|_profile|\\.metaphlan.*)$", "", samples)
  rownames(m) <- ids
  check_unique(ids, "clados")
  fm <- data.frame(feature_id = ids, taxonomy = clade[keep], parse_taxonomy(clade[keep]), stringsAsFactors = FALSE)
  micro_block(m, fm, counts = FALSE)
}

# HUMAnN (pathabundance o genefamilies): filas «PWY…» sin estratificar; se quitan UNMAPPED y UNINTEGRATED.
read_humann <- function(path) {
  df <- utils::read.delim(path, check.names = FALSE, stringsAsFactors = FALSE, comment.char = "")
  names(df)[1] <- "feature_id"
  df$feature_id <- sub("^#\\s*", "", df$feature_id)
  df <- df[!grepl("\\|", df$feature_id) & !df$feature_id %in% c("UNMAPPED", "UNINTEGRATED"), , drop = FALSE]
  samples <- names(df)[-1]
  m <- as.matrix(df[samples])
  storage.mode(m) <- "double"
  colnames(m) <- sub("(_Abundance(-RPKs|-CPM)?|_pathabundance|_genefamilies)$", "", samples)
  ids <- df$feature_id
  check_unique(ids, "v\u00edas o familias")
  rownames(m) <- ids
  name <- ifelse(grepl(": ", ids), sub("^[^:]+: ", "", ids), NA_character_)
  micro_block(m, data.frame(feature_id = ids, name = name, stringsAsFactors = FALSE), counts = FALSE)
}

# ------------------------------------------------------------------ amplicones 16S con DADA2 en local (M13-1 a M13-4)

OA_DADA2_FIELDS <- c("silva_train_set", "primer_fwd", "primer_rev", "primers_in_reads", "trim_left", "trunc_len",
                     "max_ee", "trunc_q", "min_len", "min_overlap", "min_boot", "pool", "seed", "threads")
OA_IUPAC <- c(A = "A", C = "C", G = "G", T = "T", R = "AG", Y = "CT", S = "CG", W = "AT", K = "GT", M = "AC",
              B = "CGT", D = "AGT", H = "ACT", V = "ACG", N = "ACGT")

dada2_primer_ok <- function(x, what) {
  if (!is.character(x) || length(x) != 1L || is.na(x) || !grepl("^[ACGTRYSWKMBDHVNacgtryswkmbdhvn]+$", x)) {
    stop("dada2_params: ", what, " debe ser una secuencia 5'->3' con c\u00f3digos IUPAC.", call. = FALSE)
  }
  invisible(x)
}

dada2_num <- function(v, what, len = 1L, min = 0, int = TRUE) {
  ok <- is.numeric(v) && length(v) == len && !anyNA(v) && all(v >= min) && (!int || all(v == round(v)))
  if (!ok) {
    stop("dada2_params: ", what, " debe ser ", if (len == 1L) "un n\u00famero" else "un par [directa, reversa]",
         if (int) " entero", " mayor o igual que ", min, ".", call. = FALSE)
  }
  v
}

# Par [directa, reversa] (pareadas) o un valor (simples: se usa el primero; se admite un valor suelto).
dada2_pair <- function(v, what, paired, default, min = 0, int = TRUE) {
  if (is.null(v)) return(default)
  v <- unlist(v)
  if (paired) return(dada2_num(v, what, 2L, min, int))
  if (!is.numeric(v) || !length(v)) dada2_num(v, what, 1L, min, int)
  dada2_num(v[[1]], what, 1L, min, int)
}

# YAML de parametros leido y comprobado como lista de campos.
read_dada2_yaml <- function(path) {
  if (!file.exists(path)) stop("dada2_params: no existe el fichero ", path, call. = FALSE)
  p <- tryCatch(read_yaml_strict(path), error = function(e) {
    stop("dada2_params: el fichero no es un YAML v\u00e1lido (", basename(path), ").", call. = FALSE)
  })
  if (is.null(p)) p <- list()
  if (!is.list(p) || (length(p) && is.null(names(p)))) {
    stop("dada2_params: el YAML debe ser una lista de campos (", paste(OA_DADA2_FIELDS, collapse = ", "), ").",
         call. = FALSE)
  }
  p
}

# Ruta de silva_train_set ya resuelta (relativa a la carpeta del YAML; ~ expandido), sin comprobar que exista.
dada2_silva_from <- function(p, path) {
  if (is.null(p$silva_train_set)) stop("dada2_params: falta el campo obligatorio 'silva_train_set'.", call. = FALSE)
  silva <- p$silva_train_set
  if (!is.character(silva) || length(silva) != 1L || !nzchar(silva)) {
    stop("dada2_params: silva_train_set debe ser la ruta del fichero de entrenamiento.", call. = FALSE)
  }
  if (!grepl("^(/|~|[A-Za-z]:[\\\\/])", silva)) silva <- file.path(dirname(path), silva)
  path.expand(silva)
}

# Una sola fuente de la ruta de SILVA: la usan la importacion y oa_import_paths (M13-14).
dada2_silva_path <- function(path) dada2_silva_from(read_dada2_yaml(path), path)

read_dada2_params <- function(path, paired) {
  p <- read_dada2_yaml(path)
  unk <- setdiff(names(p), OA_DADA2_FIELDS)
  if (length(unk)) {
    stop("dada2_params: campo desconocido '", unk[1], "' (campos: ", paste(OA_DADA2_FIELDS, collapse = ", "), ").",
         call. = FALSE)
  }
  for (k in c("silva_train_set", "primer_fwd", "primers_in_reads")) {
    if (is.null(p[[k]])) stop("dada2_params: falta el campo obligatorio '", k, "'.", call. = FALSE)
  }
  silva <- dada2_silva_from(p, path)
  if (!file.exists(silva)) stop("dada2_params: no existe el fichero de SILVA (silva_train_set): ", silva, call. = FALSE)
  dada2_primer_ok(p$primer_fwd, "primer_fwd")
  if (paired && is.null(p$primer_rev)) {
    stop("dada2_params: con lecturas pareadas falta el campo obligatorio 'primer_rev'.", call. = FALSE)
  }
  if (!is.null(p$primer_rev)) dada2_primer_ok(p$primer_rev, "primer_rev")
  if (!is.logical(p$primers_in_reads) || length(p$primers_in_reads) != 1L || is.na(p$primers_in_reads)) {
    stop("dada2_params: primers_in_reads debe ser true o false.", call. = FALSE)
  }
  in_reads <- p$primers_in_reads
  plen <- c(nchar(p$primer_fwd), if (paired) nchar(p$primer_rev))
  pool <- if (is.null(p$pool)) FALSE else p$pool
  if (!(isTRUE(pool) || isFALSE(pool) || identical(pool, "pseudo"))) {
    stop("dada2_params: pool debe ser false, true o pseudo.", call. = FALSE)
  }
  list(
    silva = silva, primer_fwd = p$primer_fwd, primer_rev = p$primer_rev, primers_in_reads = in_reads,
    trim_left = dada2_pair(p$trim_left, "trim_left", paired, if (in_reads) plen else if (paired) c(0, 0) else 0),
    trunc_len = dada2_pair(p$trunc_len, "trunc_len", paired, if (paired) c(0, 0) else 0),
    max_ee = dada2_pair(p$max_ee, "max_ee", paired, if (paired) c(2, 2) else 2, int = FALSE),
    trunc_q = dada2_num(p$trunc_q %||% 2, "trunc_q"), min_len = dada2_num(p$min_len %||% 50, "min_len"),
    min_overlap = dada2_num(p$min_overlap %||% 12, "min_overlap"), min_boot = dada2_num(p$min_boot %||% 50, "min_boot"),
    pool = pool, seed = dada2_num(p$seed %||% 100, "seed", min = -.Machine$integer.max),
    threads = dada2_num(p$threads %||% 1, "threads", min = 1)
  )
}

# Tabla de runs leida y con las rutas de los FASTQ resueltas (path_1, path_2), sin comprobar que existan. La usan la
# importacion y oa_import_paths (M13-14): una sola lectura de la tabla.
dada2_runs_table <- function(file) {
  df <- read_tsv_chr(file, "dada2_16s")
  if (anyDuplicated(names(df))) {
    stop("dada2_16s: la tabla de runs tiene columnas repetidas (", names(df)[duplicated(names(df))][1], ").",
         call. = FALSE)
  }
  need_cols(df, c("sample_id", "fastq_1"), "dada2_16s")
  df$sample_id <- trimws(df$sample_id)
  if (!nrow(df)) stop("dada2_16s: la tabla de runs no tiene filas.", call. = FALSE)
  if (anyNA(df$sample_id) || any(!nzchar(df$sample_id))) stop("dada2_16s: hay filas sin sample_id.", call. = FALSE)
  check_unique(df$sample_id, "sample_id")
  if (!"fastq_2" %in% names(df)) df$fastq_2 <- NA_character_
  df$fastq_1 <- trimws(df$fastq_1)
  df$fastq_2 <- trimws(df$fastq_2)
  df$fastq_2[!is.na(df$fastq_2) & !nzchar(df$fastq_2)] <- NA_character_
  if (anyNA(df$fastq_1)) stop("dada2_16s: hay filas sin fastq_1.", call. = FALSE)
  n2 <- sum(!is.na(df$fastq_2))
  if (n2 > 0L && n2 < nrow(df)) {
    stop("dada2_16s: la tabla mezcla lecturas simples y pareadas (fastq_2 vac\u00edo en ",
         paste(df$sample_id[is.na(df$fastq_2)], collapse = ", "), ").", call. = FALSE)
  }
  base <- dirname(file)
  resolve <- function(p) {
    abs <- grepl("^(/|~|[A-Za-z]:[\\\\/])", p)
    ifelse(is.na(p), NA_character_, ifelse(abs, path.expand(p), file.path(base, p)))
  }
  df$path_1 <- resolve(df$fastq_1)
  df$path_2 <- resolve(df$fastq_2)
  df
}

read_dada2_runs <- function(file) {
  df <- dada2_runs_table(file)
  for (col in c("path_1", "path_2")) {
    miss <- !is.na(df[[col]]) & !file.exists(df[[col]])
    if (any(miss)) {
      stop("dada2_16s: no existe el FASTQ de la muestra ", df$sample_id[miss][1], ": ", df[[col]][miss][1],
           call. = FALSE)
    }
  }
  df <- df[order(df$sample_id, method = "radix"), , drop = FALSE]
  rownames(df) <- NULL
  df
}

# Fraccion de las primeras `n` lecturas del FASTQ que empiezan por el primer (IUPAC, sin desemparejamientos).
dada2_primer_fraction <- function(path, primer, n = 2000L) {
  lines <- readLines(path, n = 4L * n, warn = FALSE)
  if (length(lines) < 2L) return(NA_real_)
  seqs <- toupper(lines[seq(2L, length(lines), by = 4L)])
  re <- paste0("^", paste(vapply(strsplit(toupper(primer), "")[[1]], function(x) {
    paste0("[", OA_IUPAC[[x]], "]")
  }, ""), collapse = ""))
  mean(grepl(re, seqs))
}

dada2_quiet <- function(expr) {
  utils::capture.output(res <- suppressMessages(expr))
  res
}

# Evalua `expr` con set.seed(seed) y deja el generador de la sesion como estaba (exista o no .Random.seed).
with_restored_seed <- function(seed, expr) {
  had <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  old <- if (had) get(".Random.seed", envir = globalenv(), inherits = FALSE)
  on.exit(if (had) {
    assign(".Random.seed", old, envir = globalenv())
  } else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
    rm(".Random.seed", envir = globalenv())
  })
  set.seed(seed)
  expr
}

# Carpeta de trabajo de dada2_16s (H-M14, M14-3). Con `workdir` cada paso deja su resultado en ella (por muestra
# donde el paso es por muestra) y una importacion posterior con la misma carpeta, los mismos FASTQ y los mismos
# parametros lo reutiliza; si cambia algo de eso (no cuenta `threads`), lo anterior se descarta. Sin `workdir` se usa
# una carpeta temporal que se borra al acabar: el codigo es el mismo y el bloque tambien.
OA_DADA2_WORK_ITEMS <- c("firma.txt", "filtrado", "ruido", "errores_1.rds", "errores_2.rds", "ruido_1.rds",
                         "ruido_2.rds", "quimeras.rds", "taxonomia.rds")

dada2_work_open <- function(workdir, ids, fastq_sha, p, silva_sha) {
  temp <- is.null(workdir)
  dir <- if (temp) tempfile("oa_dada2_") else workdir
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  key <- p[setdiff(names(p), c("threads", "silva"))]
  firma <- digest::digest(list(ids = ids, fastq = fastq_sha, params = key, silva = silva_sha,
                               dada2 = as.character(utils::packageVersion("dada2"))), algo = "sha256")
  f <- file.path(dir, "firma.txt")
  if (!temp && (!file.exists(f) || !identical(readLines(f, warn = FALSE), firma))) {
    unlink(file.path(dir, c(OA_DADA2_WORK_ITEMS, "progress.jsonl")), recursive = TRUE)
  }
  writeLines(firma, f)
  for (d in c("filtrado", "ruido")) dir.create(file.path(dir, d), showWarnings = FALSE)
  list(dir = dir, temp = temp, progress = if (!temp) file.path(dir, "progress.jsonl"))
}

# Un evento de progreso: al worker (notify_progress) y, con carpeta de trabajo, una linea de progress.jsonl.
dada2_event <- function(w, stage, done, total, reused, sample = NULL) {
  ev <- list(ts = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), stage = stage, done = as.integer(done),
             total = as.integer(total), reused = isTRUE(reused))
  if (!is.null(sample)) ev$sample <- sample
  do.call(notify_progress, c(list(event = "dada2"), ev))
  if (!is.null(w$progress)) {
    cat(jsonlite::toJSON(ev, auto_unbox = TRUE), "\n", file = w$progress, append = TRUE, sep = "")
  }
}

# Valor guardado en `path` si ya esta (y `valid` lo acepta); si no, evalua `expr` y lo guarda de forma atomica.
dada2_cached <- function(path, expr, valid = function(v) TRUE) {
  if (file.exists(path)) {
    v <- tryCatch(readRDS(path), error = function(e) NULL)
    if (!is.null(v) && valid(v)) return(list(value = v, reused = TRUE))
  }
  v <- expr
  tmp <- paste0(path, ".tmp")
  saveRDS(v, tmp)
  if (!file.rename(tmp, path)) {
    unlink(tmp)
    warning("dada2_16s: no se pudo guardar ", basename(path), " en la carpeta de trabajo (no se podr\u00e1 reanudar ",
            "desde ese paso).", call. = FALSE)
  }
  list(value = v, reused = FALSE)
}

# filterAndTrim avisa cuando ningun fichero de la llamada conserva lecturas. Con una llamada por muestra ese aviso
# saltaria por cada muestra vacia, que ya va a la tabla de control y a `warning`; con todas vacias, la importacion se
# para con su propio error.
dada2_no_empty_warning <- function(expr) {
  withCallingHandlers(expr, warning = function(w) {
    if (grepl("No reads passed the filter", conditionMessage(w), fixed = TRUE)) invokeRestart("muffleWarning")
  })
}

# Filtrado muestra a muestra (filterAndTrim trata cada fichero por separado: el resultado es el de una sola llamada).
dada2_filter <- function(w, runs, p, paired, tags) {
  n <- nrow(runs)
  f1 <- file.path(w$dir, "filtrado", paste0(tags, "_1.fastq.gz"))
  f2 <- file.path(w$dir, "filtrado", paste0(tags, "_2.fastq.gz"))
  out <- matrix(0, n, 2L, dimnames = list(NULL, c("reads.in", "reads.out")))
  for (i in seq_len(n)) {
    files_ok <- function(v) v[2] == 0 || (file.exists(f1[i]) && (!paired || file.exists(f2[i])))
    r <- dada2_cached(file.path(w$dir, "filtrado", paste0(tags[i], ".rds")), {
      unlink(c(f1[i], f2[i]))
      o <- dada2_no_empty_warning(if (paired) {
        dada2_quiet(dada2::filterAndTrim(runs$path_1[i], f1[i], runs$path_2[i], f2[i], truncLen = p$trunc_len,
                                         trimLeft = p$trim_left, maxN = 0, maxEE = p$max_ee, truncQ = p$trunc_q,
                                         minLen = p$min_len, rm.phix = TRUE, multithread = p$threads))
      } else {
        dada2_quiet(dada2::filterAndTrim(runs$path_1[i], f1[i], truncLen = p$trunc_len, trimLeft = p$trim_left,
                                         maxN = 0, maxEE = p$max_ee, truncQ = p$trunc_q, minLen = p$min_len,
                                         rm.phix = TRUE, multithread = p$threads))
      })
      unname(o[1, c("reads.in", "reads.out")])
    }, valid = files_ok)
    out[i, ] <- r$value
    dada2_event(w, "filtrado", i, n, r$reused, runs$sample_id[i])
  }
  list(out = out, f1 = f1, f2 = f2)
}

# Modelos de errores (con las lecturas filtradas de todas las muestras; evento `errores` al tenerlos) y eliminacion de
# ruido. Con pool = false va muestra a muestra, las dos lecturas de cada una seguidas, con su evento `ruido` al acabar
# la muestra (dada() trata cada muestra por separado con el mismo modelo de errores); con pool true o pseudo, todas a
# la vez y un solo evento.
dada2_denoise <- function(w, k, kid, ktag, p) {
  th <- p$threads
  reads <- seq_along(k)
  err <- lapply(reads, function(r) {
    dada2_cached(file.path(w$dir, sprintf("errores_%d.rds", r)),
                 dada2_quiet(dada2::learnErrors(k[[r]], multithread = th)))
  })
  dada2_event(w, "errores", 1L, 1L, all(vapply(err, function(e) e$reused, TRUE)))
  run_dada <- function(files, r, pool) {
    dada2_quiet(dada2::dada(files, err = err[[r]]$value, pool = pool, multithread = th, verbose = FALSE))
  }
  if (!isFALSE(p$pool)) {
    res <- lapply(reads, function(r) {
      dada2_cached(file.path(w$dir, sprintf("ruido_%d.rds", r)), as_dada_list(run_dada(k[[r]], r, p$pool), kid))
    })
    dada2_event(w, "ruido", 1L, 1L, all(vapply(res, function(x) x$reused, TRUE)))
    return(lapply(res, function(x) x$value))
  }
  dd <- lapply(reads, function(r) setNames(vector("list", length(kid)), kid))
  for (j in seq_along(kid)) {
    reused <- TRUE
    for (r in reads) {
      x <- dada2_cached(file.path(w$dir, "ruido", sprintf("%s_%d.rds", ktag[j], r)), run_dada(k[[r]][j], r, FALSE))
      dd[[r]][[j]] <- x$value
      reused <- reused && x$reused
    }
    dada2_event(w, "ruido", j, length(kid), reused, kid[j])
  }
  dd
}

# Quimeras y taxonomia (pasos comunes a todas las muestras), con su evento al acabar cada uno.
dada2_chimeras_taxonomy <- function(w, tab, p) {
  nc <- dada2_cached(file.path(w$dir, "quimeras.rds"),
                     dada2::removeBimeraDenovo(tab, method = "consensus", multithread = p$threads, verbose = FALSE))
  dada2_event(w, "quimeras", 1L, 1L, nc$reused)
  if (all(rowSums(nc$value) == 0)) {
    stop("dada2_16s: ninguna muestra conserva lecturas tras quitar las quimeras.", call. = FALSE)
  }
  tx <- dada2_cached(file.path(w$dir, "taxonomia.rds"),
                     with_restored_seed(p$seed, dada2::assignTaxonomy(colnames(nc$value), p$silva,
                                                                     minBoot = p$min_boot, multithread = p$threads)))
  dada2_event(w, "taxonomia", 1L, 1L, tx$reused)
  list(nochim = nc$value, tax = tx$value)
}

# Campo `prep` del bloque: los parametros efectivos (M13-4).
dada2_prep <- function(p, paired, silva_sha) {
  list(tool = "dada2", version = as.character(utils::packageVersion("dada2")), paired = paired,
       primer_fwd = p$primer_fwd, primer_rev = p$primer_rev, primers_in_reads = p$primers_in_reads,
       trim_left = as.integer(p$trim_left), trunc_len = as.integer(p$trunc_len), max_ee = p$max_ee,
       trunc_q = as.integer(p$trunc_q), min_len = as.integer(p$min_len),
       min_overlap = as.integer(p$min_overlap), min_boot = as.integer(p$min_boot), pool = p$pool,
       seed = as.integer(p$seed), threads = as.integer(p$threads),
       silva_train_set = list(name = basename(p$silva), sha256 = silva_sha))
}

# Entradas de dada2_16s leidas y comprobadas: runs, parametros, huellas de los FASTQ y de SILVA y comprobacion de
# primers (M13-1, M13-2).
dada2_inputs <- function(file, dada2_params) {
  runs <- read_dada2_runs(file)
  paired <- !anyNA(runs$path_2)
  p <- read_dada2_params(dada2_params, paired)
  if (!paired && !is.null(p$primer_rev)) {
    warn_rev <- "primer_rev no se usa con lecturas simples (se guarda tal como se dio)."
  } else {
    warn_rev <- NULL
  }
  if (!requireNamespace("dada2", quietly = TRUE)) {
    stop("dada2_16s: falta el paquete R 'dada2' (inst\u00e1lalo en la librer\u00eda del motor).", call. = FALSE)
  }
  ids <- runs$sample_id
  n <- length(ids)
  sha <- function(x) {
    vapply(x, function(f) if (is.na(f)) "" else digest::digest(file = f, algo = "sha256"), "", USE.NAMES = FALSE)
  }
  sha1 <- sha(runs$path_1)
  sha2 <- sha(runs$path_2)
  silva_sha <- digest::digest(file = p$silva, algo = "sha256")
  frac1 <- vapply(runs$path_1, dada2_primer_fraction, 0, primer = p$primer_fwd, USE.NAMES = FALSE)
  frac2 <- if (paired) vapply(runs$path_2, dada2_primer_fraction, 0, primer = p$primer_rev, USE.NAMES = FALSE) else
    rep(NA_real_, n)
  bad <- function(f) !is.na(f) & if (p$primers_in_reads) f < 0.5 else f > 0.5
  bad_ids <- ids[bad(frac1) | bad(frac2)]
  warn_primer <- if (length(bad_ids)) {
    sprintf("Primers: con primers_in_reads = %s no cuadra la comprobaci\u00f3n de primers en %s (no se cambia nada).",
            if (p$primers_in_reads) "true" else "false", paste(bad_ids, collapse = ", "))
  }
  list(runs = runs, paired = paired, p = p, ids = ids, n = n, sha1 = sha1, sha2 = sha2, silva_sha = silva_sha,
       frac1 = frac1, frac2 = frac2, warn = c(warn_primer, warn_rev))
}

# Matriz ASV x muestra en el orden de M13-4 (total decreciente y, en empate, secuencia) y su taxonomia hasta genero.
dada2_asv_matrix <- function(nochim, tax) {
  rs <- rowSums(nochim)
  ranks <- OA_TAX_RANKS[1:6]
  if (!all(ranks %in% colnames(tax))) {
    stop("dada2_16s: el fichero de SILVA no llega hasta g\u00e9nero (cabeceras con seis rangos).", call. = FALSE)
  }
  samples <- rownames(nochim)[rs > 0]
  samples <- samples[order(samples, method = "radix")]
  m <- t(nochim[samples, , drop = FALSE])
  m <- m[rowSums(m) > 0, , drop = FALSE]
  seqs <- rownames(m)
  ord <- order(-rowSums(m), seqs, method = "radix")
  m <- m[ord, , drop = FALSE]
  seqs <- seqs[ord]
  tx <- tax[match(seqs, rownames(tax)), ranks, drop = FALSE]
  width <- max(5L, nchar(as.character(nrow(m))))
  fid <- sprintf(paste0("ASV%0", width, "d"), seq_len(nrow(m)))
  fm <- data.frame(feature_id = fid, sequence = seqs, stringsAsFactors = FALSE)
  for (r in ranks) fm[[r]] <- unname(as.character(tx[, r]))
  rownames(m) <- fid
  storage.mode(m) <- "double"
  list(m = m, fm = fm, samples = samples)
}

# Lecturas -> bloque de ASV (M13-3, M13-4): las funciones de DADA2 en el orden de M13-3. `workdir` (H-M14): ver
# dada2_work_open.
read_dada2_16s <- function(file, dada2_params, workdir = NULL) {
  inp <- dada2_inputs(file, dada2_params)
  runs <- inp$runs
  paired <- inp$paired
  p <- inp$p
  ids <- inp$ids
  w <- dada2_work_open(workdir, ids, c(inp$sha1, inp$sha2), p, inp$silva_sha)
  if (w$temp) on.exit(unlink(w$dir, recursive = TRUE), add = TRUE)
  tags <- sprintf("%05d_%s", seq_len(inp$n), gsub("[^A-Za-z0-9._-]", "_", ids))
  flt <- dada2_filter(w, runs, p, paired, tags)
  out <- flt$out
  ctl <- data.frame(sample_id = ids, fastq_1_sha256 = inp$sha1, fastq_2_sha256 = inp$sha2,
                    reads_in = unname(out[, "reads.in"]), reads_filtered = unname(out[, "reads.out"]),
                    reads_denoised = 0, reads_merged = if (paired) 0 else NA_real_, reads_nonchim = 0,
                    reads_genus = 0, primer_fwd_frac = inp$frac1, primer_rev_frac = inp$frac2, entra = "no",
                    stringsAsFactors = FALSE)
  gone <- list()
  keep <- ctl$reads_filtered > 0 & file.exists(flt$f1) & (!paired | file.exists(flt$f2))
  gone$filtrado <- ids[!keep]
  if (!any(keep)) stop("dada2_16s: ninguna muestra conserva lecturas tras el filtrado.", call. = FALSE)
  k1 <- flt$f1[keep]
  k2 <- flt$f2[keep]
  kid <- ids[keep]
  ktag <- tags[keep]
  dd <- dada2_denoise(w, if (paired) list(k1, k2) else list(k1), kid, ktag, p)
  dd1 <- dd[[1]]
  dd2 <- if (paired) dd[[2]]
  ctl$reads_denoised[keep] <- vapply(dd1, function(d) sum(dada2::getUniques(d)), numeric(1))
  ok <- ctl$reads_denoised[keep] > 0
  gone$ASV <- kid[!ok]
  if (paired) {
    mg <- dada2_quiet(dada2::mergePairs(dd1, k1, dd2, k2, minOverlap = p$min_overlap, maxMismatch = 0,
                                        verbose = FALSE))
    if (inherits(mg, "data.frame")) mg <- list(mg)
    names(mg) <- kid
    merged <- vapply(mg, function(x) sum(x$abundance), numeric(1))
    ctl$reads_merged[keep] <- merged
    ok2 <- ok & merged > 0
    gone$`unión de pares` <- kid[ok & !ok2]
    tab <- if (any(ok2)) dada2::makeSequenceTable(mg[ok2])
  } else {
    ok2 <- ok
    tab <- if (any(ok2)) dada2::makeSequenceTable(dd1[ok2])
  }
  if (is.null(tab) || !ncol(tab)) stop("dada2_16s: ninguna muestra conserva lecturas tras DADA2.", call. = FALSE)
  ct <- dada2_chimeras_taxonomy(w, tab, p)
  nochim <- ct$nochim
  tax <- ct$tax
  rs <- rowSums(nochim)
  ctl$reads_nonchim[match(rownames(nochim), ids)] <- rs
  gone$quimeras <- rownames(nochim)[rs == 0]
  am <- dada2_asv_matrix(nochim, tax)
  m <- am$m
  fm <- am$fm
  samples <- am$samples
  has_genus <- !is.na(fm$Genus)
  ctl$reads_genus[match(samples, ids)] <- colSums(m[has_genus, , drop = FALSE])
  ctl$entra <- ifelse(ids %in% samples, "si", "no")
  gone <- Filter(length, gone)
  warn_gone <- if (length(gone)) {
    sprintf("Sin lecturas, no entran en el bloque (paso: %s).",
            paste(sprintf("%s: %s", names(gone), vapply(gone, paste, "", collapse = ", ")), collapse = "; "))
  }
  b <- micro_block(m, fm)
  b$control <- ctl
  b$prep <- dada2_prep(p, paired, inp$silva_sha)
  b$warning <- paste(c(warn_gone, inp$warn), collapse = " ")
  dada2_event(w, "hecho", 1L, 1L, FALSE)
  b
}

as_dada_list <- function(x, ids) {
  if (inherits(x, "dada")) x <- list(x)
  names(x) <- ids
  x
}

# Comprobaciones de dada2_16s que no ejecutan DADA2 (capa, proyecto, bloque, nombres en inputs/, tabla de runs, YAML y
# paquete): las usa la importacion y, con check_only (H-M14), el MCP antes de lanzarla en segundo plano.
dada2_16s_precheck <- function(project, proj, file, layer, block, dada2_params) {
  if (!identical(layer, "microbioma")) {
    stop("dada2_16s solo vale con la capa microbioma, no con ", layer, ".", call. = FALSE)
  }
  if (identical(proj$sensitivity, "clinical")) {
    stop("dada2_16s no se admite en un proyecto clinical: los FASTQ deben ser de acceso abierto (M13-1).",
         call. = FALSE)
  }
  if (is.null(dada2_params)) {
    stop("dada2_16s: hace falta dada2_params (YAML con ", paste(OA_DADA2_FIELDS, collapse = ", "), ").", call. = FALSE)
  }
  if (!is.null(proj$blocks[[block]])) {
    stop("El bloque '", block, "' ya existe en el proyecto; usa otro nombre con block.", call. = FALSE)
  }
  ctl_name <- paste0(block, "_dada2_control.tsv")
  for (f in c(basename(file), ctl_name)) {
    if (file.exists(file.path(project, "inputs", f))) {
      stop("Ya hay un fichero con ese nombre en inputs/: ", f, call. = FALSE)
    }
  }
  runs <- read_dada2_runs(file)
  read_dada2_params(dada2_params, !anyNA(runs$path_2))
  if (!requireNamespace("dada2", quietly = TRUE)) {
    stop("dada2_16s: falta el paquete R 'dada2' (inst\u00e1lalo en la librer\u00eda del motor).", call. = FALSE)
  }
  list(ok = TRUE, n_samples = nrow(runs), control = ctl_name)
}

import_dada2_16s <- function(project, proj, file, layer, block, dada2_params, workdir = NULL, check_only = FALSE) {
  chk <- dada2_16s_precheck(project, proj, file, layer, block, dada2_params)
  if (check_only) return(chk[c("ok", "n_samples")])
  ctl_name <- chk$control
  parsed <- read_dada2_16s(file, dada2_params, workdir)
  dir.create(file.path(project, "inputs"), showWarnings = FALSE)
  source <- copy_to_inputs(project, file)
  utils::write.table(parsed$control, file.path(project, "inputs", ctl_name), sep = "\t", quote = FALSE,
                     row.names = FALSE, na = "")
  write_block(project, block, parsed$assay, parsed$feature_meta, parsed$sample_meta)
  proj$blocks[[block]] <- list(
    layer = layer, format = "dada2_16s", source = source, sha256 = input_sha256(file), orientation = parsed$orientation,
    prior_state = list(proposed = "raw", confirmed = FALSE), n_features = nrow(parsed$assay),
    n_samples = ncol(parsed$assay), compositional = FALSE,
    control = list(source = file.path("inputs", ctl_name),
                   sha256 = digest::digest(file = file.path(project, "inputs", ctl_name), algo = "sha256")),
    prep = parsed$prep, validation = OA_FORMAT_VALIDATION[["dada2_16s"]]
  )
  write_project(project, proj)
  list(block = block, n_features = nrow(parsed$assay), n_samples = ncol(parsed$assay), prior_state = "raw",
       warning = if (nzchar(parsed$warning)) parsed$warning else NULL,
       validation = OA_FORMAT_VALIDATION[["dada2_16s"]])
}
