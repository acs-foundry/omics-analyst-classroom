#' Lee una tabla de una sola ómica
#'
#' CSV, TSV, TXT o XLSX; separador y coma decimal detectados; muestras en filas o en columnas. La primera columna
#' son los identificadores. Con muestras en filas, las columnas no numéricas que no son la primera se devuelven como
#' metadatos de muestra.
#'
#' @param path Fichero.
#' @param orientation `auto`, `features_rows` o `samples_rows`.
#' @param sheet Hoja de Excel (nombre o número); por defecto, la primera.
#' @return Lista con `assay` (matriz features x muestras), `orientation`, `sample_meta` y `feature_meta`.
#' @export
oa_read_omics_table <- function(path, orientation = c("auto", "features_rows", "samples_rows"), sheet = NULL) {
  orientation <- match.arg(orientation)
  df <- read_any_table(path, sheet)
  if (ncol(df) < 2L) stop("La tabla necesita una columna de identificadores y al menos una de datos.", call. = FALSE)
  ids <- as.character(df[[1]])
  rest <- df[-1]
  numeric_cols <- vapply(rest, is_numeric_like, logical(1))
  if (!any(numeric_cols)) stop("No hay columnas num\u00e9ricas en la tabla.", call. = FALSE)
  if (orientation == "auto") {
    orientation <- if (length(ids) > sum(numeric_cols)) "features_rows" else "samples_rows"
  }
  values <- as.matrix(as.data.frame(lapply(rest[numeric_cols], as_number), check.names = FALSE))
  if (orientation == "features_rows") {
    assay <- values
    dimnames(assay) <- list(ids, names(rest)[numeric_cols])
    sample_meta <- data.frame(sample_id = colnames(assay), stringsAsFactors = FALSE)
    feature_meta <- data.frame(feature_id = ids, rest[!numeric_cols], check.names = FALSE, stringsAsFactors = FALSE)
  } else {
    assay <- t(values)
    dimnames(assay) <- list(names(rest)[numeric_cols], ids)
    sample_meta <- data.frame(sample_id = ids, rest[!numeric_cols], check.names = FALSE, stringsAsFactors = FALSE)
    feature_meta <- data.frame(feature_id = rownames(assay), stringsAsFactors = FALSE)
  }
  check_unique(rownames(assay), "identificadores de feature")
  check_unique(colnames(assay), "identificadores de muestra")
  list(assay = assay, orientation = orientation, sample_meta = sample_meta, feature_meta = feature_meta)
}

#' Propone el estado previo de un bloque (regla 10 de la SPEC)
#'
#' Propone `log` si el percentil 99 de los valores > 0 es < 50 y el cociente máximo/mínimo de esos valores es
#' < 1e3. Si hay valores ≤ 0 no propone `log` y avisa.
#'
#' @param assay Matriz numérica.
#' @return Lista con `proposed` (`raw` o `log`) y `warning` (texto o `NULL`).
#' @export
oa_detect_prior_state <- function(assay) {
  v <- assay[!is.na(assay)]
  if (any(v <= 0)) {
    return(list(proposed = "raw", warning = "Hay valores \u2264 0: no se propone escala log; revisa el estado previo."))
  }
  p99 <- stats::quantile(v, 0.99, names = FALSE)
  ratio <- max(v) / min(v)
  list(proposed = if (p99 < 50 && ratio < 1e3) "log" else "raw", warning = NULL)
}

#' Importa un fichero como bloque de un proyecto
#'
#' Copia el original sin tocar a `inputs/`, registra su SHA-256 y escribe la matriz en
#' `data/<bloque>/assay.parquet` (`feature_id` + una columna por muestra), con `features.parquet` y
#' `samples.parquet`. El estado previo queda propuesto y sin confirmar.
#'
#' @param project Carpeta del proyecto.
#' @param file Fichero a importar.
#' @param layer Capa: `proteomica`, `metabolomica`, `transcriptomica` o `microbioma`.
#' @param block Nombre del bloque (por defecto, la capa).
#' @param format `table`, `pd` (Proteome Discoverer), `fragpipe`, `maxquant`, `diann`, `msdial`, `mzmine`,
#'   `metaboanalyst` (formato genérico: clase tras el nombre de la
#'   muestra, muestras en filas o columnas, etiquetas QC y BLANK) o `mixed` (muestras en filas con columnas de roles
#'   distintos: ómica, clínica y diseño; los roles quedan propuestos y se confirman con [oa_confirm_roles()]).
#' @param orientation Para `table`: `auto`, `features_rows` o `samples_rows`.
#' @param sheet Hoja de Excel.
#' @param pd_columns Para `pd`: `abundance` (estado `raw`) o `normalized` (estado `normalized`).
#' @param tx_counts Para `salmon` y `kallisto` (un `.zip` o una carpeta con una subcarpeta por muestra que contiene
#'   `quant.sf` o `abundance.tsv`, y opcionalmente `tx2gene.csv` en la raiz): `countsFromAbundance` de tximport.
#'   Los conteos estimados se redondean al entero.
#'
#'   Salmon se ejecuta en Galaxy (M11-13), no en el equipo. Ademas de la carpeta por muestra, `salmon` acepta la
#'   exportacion de una coleccion de Galaxy: un `.zip` con un `quant.sf` por elemento, dentro de su carpeta
#'   (`<elemento>/quant.sf`) o con el identificador del elemento como prefijo (`<elemento>_quant.sf`,
#'   `<elemento>.quant.sf` o `<elemento>-quant.sf`). El nombre de la muestra es el identificador del elemento.
#'   `tx2gene.csv|tsv|txt` (transcrito, gen; de la misma version de GENCODE) va en la raiz del `.zip`; sin el, la
#'   importacion queda a nivel de transcrito. Por M11-10 el gen es el `gene_name` de la cabecera GENCODE (sexto campo
#'   separado por `|`) o, si falta, el `gene_id`; tximport suma los simbolos repetidos (p. ej. PAR_Y).
#' @param galaxy_provenance Ruta de un JSON con la procedencia de la ejecucion en Galaxy (claves `server`,
#'   `workflow_version`, `salmon_version` y `gencode_reference`, todas con texto). Obligatorio con `salmon` cuando el
#'   `.zip` tiene la forma de una coleccion de Galaxy (nombre de elemento como prefijo); si se da, se valida siempre y
#'   se guarda en el bloque (`galaxy`) y en `kb_provenance.json` de cada run. Solo vale con `salmon`, `galaxy_rma`,
#'   `mirdeep2` y `metaphlan` (obligatoria con los tres ultimos).
#'   Con `galaxy_rma` (M11-14) las claves son `server`, `workflow_version`, `cdf_package`, `cdf_version` y
#'   `rma_package_version`, y es obligatoria.
#' @param hgnc_table Para `galaxy_rma` (obligatoria): TSV de HGNC (`hgnc_complete_set`) con las columnas `symbol` y
#'   `entrez_id`. Los probesets `<entrez>_at` pasan a simbolo HGNC si su Entrez tiene exactamente un simbolo y ningun
#'   otro Entrez del mismo chip lo comparte; si no, no entran y se cuentan por motivo en `warning`. Los probesets de
#'   control (`AFFX`) tampoco entran. Se copia a `inputs/` con su huella.
#' @param probe_map Para `galaxy_rma` (opcional): TSV con las columnas `probeset` y `entrez_id` (de la version del CDF
#'   usado). Hace falta si el CDF no es ENTREZG y los probesets no son `<entrez>_at`. Con varias sondas por gen se
#'   queda la de mayor expresion media.
#' @param cel_control Para `galaxy_rma` (obligatoria): tabla de control que saca el flujo `affy_rma.ga` (TSV con
#'   `fichero`, `chip`, `entra` y, ademas, CDF y su version, fecha de escaneo y `motivo`). `file` es la matriz log2 de
#'   un chip (probeset x muestra); el chip sale de esta tabla, nunca del nombre, y el bloque se llama
#'   `<block>_<chip>`. Si las muestras de la matriz mezclan chips, error. Los ficheros que no entran se quitan y se
#'   avisan en `warning`. El estado previo propuesto es `normalized`.
#' @param dada2_params Para `dada2_16s` (obligatorio): ruta de un YAML con los parametros de DADA2 (M13-2):
#'   `silva_train_set`, `primer_fwd`, `primer_rev` (solo pareadas), `primers_in_reads`, `trim_left`, `trunc_len`,
#'   `max_ee`, `trunc_q`, `min_len`, `min_overlap`, `min_boot`, `pool`, `seed` y `threads`. `file` es la tabla de runs
#'   (TSV con `sample_id`, `fastq_1` y `fastq_2` opcional; rutas absolutas o relativas a la carpeta de la tabla).
#'   DADA2 y la asignacion con SILVA se ejecutan en el equipo (M13-3); el bloque es ASV x muestra con taxonomia hasta
#'   genero, y se escribe `inputs/<bloque>_dada2_control.tsv`. La procedencia queda en el campo `prep` del bloque.
#'   Una ruta relativa de `silva_train_set` se resuelve respecto a la carpeta del YAML.
#' @param workdir Para `dada2_16s` (opcional, H-M14): carpeta de trabajo. Cada paso deja alli su resultado (el filtrado
#'   y la eliminacion de ruido, por muestra) y una linea por muestra y por paso en `progress.jsonl` (`ts`, `stage`,
#'   `sample`, `done`, `total`, `reused`). Una importacion posterior con la misma carpeta, los mismos FASTQ y los mismos
#'   parametros reutiliza lo terminado; si cambia algo (no cuenta `threads`), se descarta y se empieza. El bloque es
#'   el mismo con carpeta de trabajo que sin ella.
#' @param check_only Para `dada2_16s` (H-M14): solo las comprobaciones que no ejecutan DADA2 (capa, proyecto, bloque,
#'   tabla de runs, FASTQ que existen, YAML y paquete); no escribe nada y devuelve `ok` y `n_samples`. El MCP la usa
#'   antes de lanzar la importacion en segundo plano.
#' @param mirbase_mature Para `mirdeep2` (obligatorio): el `mature.fa` (o `.fa.gz`) de miRBase usado en Galaxy. De su
#'   cabecera sale el MIMAT de cada miARN (`features.parquet` lleva `mimat`); un nombre que no esta en el fichero es un
#'   error. Se copia a `inputs/` con su huella.
#' @param mirna_control Para `mirdeep2` (obligatoria): TSV con `sample_id`, `reads_total` y `reads_trimmed` (del informe
#'   de cutadapt en Galaxy). Sus muestras deben ser las de las tablas. oa anade `reads_mirna` (suma de los recuentos del
#'   bloque) y `pct_mirna` (100 * `reads_mirna` / `reads_trimmed`, vacio si `reads_trimmed` es 0) y la escribe en
#'   `inputs/<bloque>_mirna_control.tsv`.
#'
#'   Con `mirdeep2` (M13-6), `file` es el `.zip` de la coleccion de Galaxy (o una carpeta) con una tabla de miRDeep2
#'   Quantifier por muestra (`#miRNA`, `read_count`, `precursor`, separadas por tabulador; el nombre de la muestra es el
#'   del fichero sin su extension `.tabular`, `.tsv`, `.csv` o `.txt`). El recuento de un miARN maduro es el maximo de
#'   `read_count` entre sus precursores; los recuentos deben ser enteros y todas las tablas traer los mismos miARN.
#'   `galaxy_provenance` es obligatoria, con `server`, `workflow_version`, `cutadapt_version`, `mirdeep2_version`,
#'   `mirbase_version` y `adapter_3p`. Solo capa `transcriptomica` y proyectos no `clinical`; estado previo propuesto
#'   `raw`.
#' @param metaphlan_level Para `metaphlan` (M15-4): `g` (por defecto; filas cuyo ultimo rango es `g__`) o `s`
#'   (filas `s__` sin `t__`). Con `metaphlan`, `file` es la tabla de `merge_metaphlan_tables` (abundancias relativas);
#'   las filas `UNCLASSIFIED` no entran. `galaxy_provenance` es obligatoria, con `server`, `workflow_version`,
#'   `metaphlan_version`, `metaphlan_db` y `parameters`.
#' @return Lista con `block`, `n_features`, `n_samples`, `prior_state` y `warning` (con `galaxy_rma`,
#'   tambien `chip`; con `dada2_16s`, `mirdeep2` y `metaphlan`, tambien `validation`: `status`, `report` y `date`,
#'   M13-7 y M15-4).
#' @export
oa_import <- function(project, file, layer, block = layer,
                      format = c("table", "pd", "mixed", "metaboanalyst", "fragpipe", "maxquant", "diann", "msdial",
                                 "mzmine", "counts", "featurecounts", "salmon", "kallisto", "asv", "biom",
                                 "qza", "taxonomy", "metaphlan", "humann", "galaxy_rma", "dada2_16s", "mirdeep2"),
                      orientation = "auto", sheet = NULL, pd_columns = c("abundance", "normalized"),
                      tx_counts = c("lengthScaledTPM", "no", "scaledTPM"), galaxy_provenance = NULL,
                      hgnc_table = NULL, probe_map = NULL, cel_control = NULL, dada2_params = NULL,
                      mirbase_mature = NULL, mirna_control = NULL, workdir = NULL, check_only = FALSE,
                      metaphlan_level = NULL) {
  format <- match.arg(format)
  if (!layer %in% OA_LAYERS) {
    stop("Capa desconocida: ", layer, ". Usa una de: ", paste(OA_LAYERS, collapse = ", "), ".", call. = FALSE)
  }
  profile_check_import(layer, format)
  if (!grepl("^[a-z][a-z0-9_]*$", block)) stop("Nombre de bloque no v\u00e1lido: ", block, call. = FALSE)
  proj <- oa_read_project(project)
  if (!file.exists(file)) stop("No existe el fichero: ", file, call. = FALSE)
  if (!is.null(metaphlan_level) && format != "metaphlan") {
    stop("metaphlan_level solo vale con format = metaphlan.", call. = FALSE)
  }
  galaxy <- NULL
  if (!is.null(galaxy_provenance)) {
    if (!format %in% c("salmon", "galaxy_rma", "mirdeep2", "metaphlan")) {
      stop("galaxy_provenance solo vale con format = salmon, galaxy_rma, mirdeep2 o metaphlan.", call. = FALSE)
    }
    galaxy <- read_galaxy_provenance(galaxy_provenance, switch(format, galaxy_rma = OA_GALAXY_RMA_FIELDS,
                                                               mirdeep2 = OA_GALAXY_MIRDEEP2_FIELDS,
                                                               metaphlan = OA_GALAXY_METAPHLAN_FIELDS,
                                                               OA_GALAXY_FIELDS))
  }
  if (format == "metaphlan") {
    metaphlan_level <- metaphlan_level %||% "g"
    if (!is.character(metaphlan_level) || length(metaphlan_level) != 1L || !metaphlan_level %in% c("g", "s")) {
      stop("metaphlan_level debe ser g (g\u00e9nero) o s (especie).", call. = FALSE)
    }
    if (is.null(galaxy)) {
      stop("metaphlan: hace falta galaxy_provenance (JSON con ", paste(OA_GALAXY_METAPHLAN_FIELDS, collapse = ", "),
           ").", call. = FALSE)
    }
  }
  if ((!is.null(mirbase_mature) || !is.null(mirna_control)) && format != "mirdeep2") {
    stop("mirbase_mature y mirna_control solo valen con format = mirdeep2.", call. = FALSE)
  }
  if (!is.null(dada2_params) && format != "dada2_16s") {
    stop("dada2_params solo vale con format = dada2_16s.", call. = FALSE)
  }
  if (format == "mirdeep2") {
    return(import_mirdeep2(project, proj, file, layer, block, galaxy, mirbase_mature, mirna_control))
  }
  if ((!is.null(workdir) || isTRUE(check_only)) && format != "dada2_16s") {
    stop("workdir y check_only solo valen con format = dada2_16s.", call. = FALSE)
  }
  if (format == "dada2_16s") {
    return(import_dada2_16s(project, proj, file, layer, block, dada2_params, workdir, isTRUE(check_only)))
  }
  if (format == "galaxy_rma") {
    if (is.null(galaxy)) {
      stop("galaxy_rma: hace falta galaxy_provenance (JSON con ", paste(OA_GALAXY_RMA_FIELDS, collapse = ", "), ").",
           call. = FALSE)
    }
    return(import_galaxy_rma(project, proj, file, layer, block, galaxy, hgnc_table, probe_map, cel_control))
  }
  if (!is.null(hgnc_table) || !is.null(probe_map) || !is.null(cel_control)) {
    stop("hgnc_table, probe_map y cel_control solo valen con format = galaxy_rma.", call. = FALSE)
  }
  if (format %in% c("mixed", "metaboanalyst")) {
    return(import_mixed(project, file, layer, block, sheet, metaboanalyst = format == "metaboanalyst",
                        orientation = orientation))
  }
  if (format == "taxonomy") return(attach_taxonomy(project, block, file))
  if (!is.null(proj$blocks[[block]])) {
    stop("El bloque '", block, "' ya existe en el proyecto; usa otro nombre con block.", call. = FALSE)
  }
  parsed <- switch(format,
    table = oa_read_omics_table(file, orientation = orientation, sheet = sheet),
    pd = read_pd(file, columns = match.arg(pd_columns), sheet = sheet),
    fragpipe = read_fragpipe(file),
    maxquant = read_maxquant(file),
    diann = read_diann(file),
    msdial = read_msdial(file),
    mzmine = read_mzmine(file),
    counts = read_counts(file),
    featurecounts = read_featurecounts(file),
    salmon = ,
    kallisto = read_tximport(file, format, match.arg(tx_counts), galaxy = galaxy),
    asv = read_asv(file),
    biom = biom_block(file),
    qza = read_qza(file),
    metaphlan = read_metaphlan(file, metaphlan_level),
    humann = read_humann(file)
  )
  state <- if (format == "pd" && identical(match.arg(pd_columns), "normalized")) {
    list(proposed = "normalized", warning = NULL)
  } else if (isTRUE(parsed$counts)) {
    list(proposed = "raw", warning = NULL)
  } else if (identical(parsed$counts, FALSE)) {
    list(proposed = "normalized", warning = "Abundancias relativas o normalizadas (composicionales): no son conteos.")
  } else {
    oa_detect_prior_state(parsed$assay)
  }
  source <- copy_to_inputs(project, file)
  write_block(project, block, parsed$assay, parsed$feature_meta, parsed$sample_meta)
  proj$blocks[[block]] <- list(
    layer = layer, format = format, source = source,
    sha256 = input_sha256(file), orientation = parsed$orientation,
    prior_state = list(proposed = state$proposed, confirmed = FALSE),
    n_features = nrow(parsed$assay), n_samples = ncol(parsed$assay)
  )
  if (!is.null(parsed$counts)) proj$blocks[[block]]$compositional <- !isTRUE(parsed$counts)
  if (!is.null(galaxy)) {
    if (!is.null(parsed$tx2gene_sha256)) galaxy$tx2gene_sha256 <- parsed$tx2gene_sha256
    proj$blocks[[block]]$galaxy <- galaxy
  }
  validation <- OA_FORMAT_VALIDATION[[format]] # solo los formatos con estado de validacion (M13-7, M15-4)
  if (format == "metaphlan") proj$blocks[[block]]$metaphlan_level <- metaphlan_level
  if (!is.null(validation)) proj$blocks[[block]]$validation <- validation
  write_project(project, proj)
  c(list(block = block, n_features = nrow(parsed$assay), n_samples = ncol(parsed$assay),
         prior_state = state$proposed, warning = paste(c(state$warning, parsed$warning), collapse = " ") %||% NULL),
    if (!is.null(validation)) list(validation = validation))
}

#' Rutas que leeria una importacion ademas de sus argumentos (M13-14)
#'
#' Para `dada2_16s`, los FASTQ de la tabla de runs `file` y, si se da `dada2_params`, el `silva_train_set` de su YAML,
#' resueltos con el mismo codigo que usa [oa_import()]. No comprueba que existan. Con cualquier otro formato no hay
#' rutas. Si la tabla o el YAML no se pueden leer, da el mismo error que la importacion. Lo usa el servidor MCP para
#' no dejar que el motor lea de una zona privada del FW.
#'
#' @param file Fichero que se importaria (con `dada2_16s`, la tabla de runs).
#' @param format Formato de la importacion.
#' @param dada2_params Ruta del YAML de parametros de DADA2 (solo cuenta con `dada2_16s`).
#' @return Lista con `paths`: vector de caracteres con las rutas, sin NA y sin repetir.
#' @export
oa_import_paths <- function(file, format, dada2_params = NULL) {
  paths <- character()
  if (identical(format, "dada2_16s")) {
    runs <- dada2_runs_table(file)
    paths <- c(runs$path_1, runs$path_2)
    if (!is.null(dada2_params)) paths <- c(paths, dada2_silva_path(dada2_params))
  }
  list(paths = unique(paths[!is.na(paths)]))
}

# ------------------------------------------------------------------ Proteome Discoverer

read_pd <- function(path, columns = c("abundance", "normalized"), sheet = NULL) {
  columns <- match.arg(columns)
  if (is.null(sheet)) {
    sheets <- readxl::excel_sheets(path)
    sheet <- if ("Proteins" %in% sheets) "Proteins" else sheets[[1]]
  }
  df <- as.data.frame(readxl::read_excel(path, sheet = sheet, guess_max = 10000), check.names = FALSE)
  if (!"Accession" %in% names(df)) {
    stop("La hoja '", sheet, "' no tiene columna Accession: \u00bfes una exportaci\u00f3n de PD?", call. = FALSE)
  }
  pattern <- if (columns == "abundance") "^Abundance: " else "^Abundances \\(Normalized\\): "
  cols <- grep(pattern, names(df), value = TRUE)
  if (!length(cols)) {
    stop("No encuentro columnas de abundancia (", pattern, ") en la hoja '", sheet, "'.", call. = FALSE)
  }
  m <- as.matrix(as.data.frame(lapply(df[cols], as_number)))
  m[!is.na(m) & m <= 0] <- NA
  dimnames(m) <- list(as.character(df$Accession), sub(pattern, "", cols))
  check_unique(rownames(m), "Accession")
  pick <- function(name) if (name %in% names(df)) df[[name]] else rep(NA, nrow(df))
  feature_meta <- data.frame(
    feature_id = rownames(m), description = as.character(pick("Description")),
    n_peptides = as.numeric(pick("# Peptides")), n_psms = as.numeric(pick("# PSMs")),
    gene_symbol = as.character(pick("Gene Symbol")), stringsAsFactors = FALSE
  )
  list(assay = m, orientation = "features_rows",
       sample_meta = data.frame(sample_id = colnames(m), stringsAsFactors = FALSE), feature_meta = feature_meta)
}

# ------------------------------------------------------------------ utilidades de lectura

read_any_table <- function(path, sheet = NULL) {
  ext <- tolower(tools::file_ext(path))
  if (ext %in% c("xlsx", "xls")) {
    df <- readxl::read_excel(path, sheet = if (is.null(sheet)) 1L else sheet, guess_max = 10000)
    return(as.data.frame(df, check.names = FALSE, stringsAsFactors = FALSE))
  }
  if (!ext %in% c("csv", "tsv", "txt")) stop("Extensi\u00f3n no admitida: .", ext, call. = FALSE)
  first <- readLines(path, n = 50L, warn = FALSE)
  sep <- detect_sep(first)
  dec <- if (sep == ";" && any(grepl("[0-9],[0-9]", first[-1]))) "," else "."
  df <- utils::read.table(path, sep = sep, dec = dec, header = TRUE, quote = "\"", comment.char = "",
                          check.names = FALSE, na.strings = c("", "NA", "NaN", "#N/A"), stringsAsFactors = FALSE)
  df
}

detect_sep <- function(lines) {
  header <- lines[[1]]
  counts <- c("\t" = lengths(regmatches(header, gregexpr("\t", header))),
              ";" = lengths(regmatches(header, gregexpr(";", header))),
              "," = lengths(regmatches(header, gregexpr(",", header))))
  names(counts)[which.max(counts)]
}

is_numeric_like <- function(x) {
  if (is.numeric(x)) return(TRUE)
  v <- x[!is.na(x) & nzchar(trimws(x))]
  !length(v) || !anyNA(suppressWarnings(as.numeric(v))) # una columna vacía cuenta como numérica
}

as_number <- function(x) if (is.numeric(x)) as.numeric(x) else suppressWarnings(as.numeric(x))

check_unique <- function(x, what) {
  dup <- unique(x[duplicated(x)])
  if (length(dup)) {
    stop("Hay ", what, " repetidos: ", paste(utils::head(dup, 5), collapse = ", "), call. = FALSE)
  }
}

# ------------------------------------------------------------------ importadores de proteómica y metabolómica

read_tsv_raw <- function(path, skip = 0L) {
  utils::read.delim(path, sep = "\t", header = TRUE, check.names = FALSE, quote = "", comment.char = "",
                    na.strings = c("", "NA", "NaN"), stringsAsFactors = FALSE, skip = skip)
}

as_assay <- function(df, cols, ids, names = cols) {
  m <- as.matrix(as.data.frame(lapply(df[cols], as_number)))
  m[!is.na(m) & m <= 0] <- NA
  dimnames(m) <- list(ids, names)
  check_unique(ids, "identificadores de feature")
  m
}

parsed_block <- function(m, feature_meta) {
  list(assay = m, orientation = "features_rows",
       sample_meta = data.frame(sample_id = colnames(m), stringsAsFactors = FALSE), feature_meta = feature_meta)
}

# FragPipe combined_protein.tsv: MaxLFQ si existe, si no Intensity; se quitan los contaminantes (contam_).
read_fragpipe <- function(path) {
  df <- read_tsv_raw(path)
  if (!"Protein ID" %in% names(df)) {
    stop("No parece un combined_protein.tsv de FragPipe (falta Protein ID).", call. = FALSE)
  }
  cols <- grep(" MaxLFQ Intensity$", names(df), value = TRUE)
  suffix <- " MaxLFQ Intensity"
  if (!length(cols)) {
    cols <- setdiff(grep(" Intensity$", names(df), value = TRUE), grep("Unique|Total|Razor", names(df), value = TRUE))
    suffix <- " Intensity"
  }
  if (!length(cols)) stop("No encuentro columnas de intensidad en el fichero de FragPipe.", call. = FALSE)
  contam <- grepl("^contam_|^Cont_", df$Protein)
  df <- df[!contam, , drop = FALSE]
  pick <- function(n) if (n %in% names(df)) df[[n]] else rep(NA, nrow(df))
  m <- as_assay(df, cols, df[["Protein ID"]], sub(suffix, "", cols, fixed = TRUE))
  parsed_block(m, data.frame(feature_id = rownames(m), gene_symbol = as.character(pick("Gene")),
                             description = as.character(pick("Description")),
                             n_peptides = as.numeric(pick("Combined Total Peptides")), stringsAsFactors = FALSE))
}

# MaxQuant proteinGroups.txt: LFQ si existe, si no Intensity; fuera reversos, contaminantes y «solo por sitio».
read_maxquant <- function(path) {
  df <- read_tsv_raw(path)
  if (!"Majority protein IDs" %in% names(df)) stop("No parece un proteinGroups.txt de MaxQuant.", call. = FALSE)
  plus <- function(n) if (n %in% names(df)) !is.na(df[[n]]) & df[[n]] == "+" else rep(FALSE, nrow(df))
  drop <- plus("Reverse") | plus("Potential contaminant") | plus("Only identified by site")
  df <- df[!drop, , drop = FALSE]
  cols <- grep("^LFQ intensity ", names(df), value = TRUE)
  prefix <- "LFQ intensity "
  if (!length(cols)) {
    cols <- grep("^Intensity ", names(df), value = TRUE)
    prefix <- "Intensity "
  }
  if (!length(cols)) stop("No encuentro columnas LFQ intensity ni Intensity en proteinGroups.txt.", call. = FALSE)
  ids <- vapply(strsplit(df[["Majority protein IDs"]], ";", fixed = TRUE), `[`, "", 1)
  m <- as_assay(df, cols, ids, sub(prefix, "", cols, fixed = TRUE))
  pick <- function(n) if (n %in% names(df)) df[[n]] else rep(NA, nrow(df))
  parsed_block(m, data.frame(feature_id = rownames(m), gene_symbol = as.character(pick("Gene names")),
                             description = as.character(pick("Protein names")),
                             n_peptides = as.numeric(pick("Peptides")), stringsAsFactors = FALSE))
}

# DIA-NN pg_matrix.tsv: columnas de anotación fijas y una columna por fichero de muestra.
read_diann <- function(path) {
  df <- read_tsv_raw(path)
  if (!"Protein.Group" %in% names(df)) {
    stop("No parece un pg_matrix.tsv de DIA-NN (falta Protein.Group).", call. = FALSE)
  }
  ann <- c("Protein.Group", "Protein.Ids", "Protein.Names", "Genes", "First.Protein.Description", "N.Sequences",
           "N.Proteotypic.Sequences")
  cols <- setdiff(names(df), ann)
  nm <- sub("\\.(raw|d|wiff|mzML|dia)$", "", basename(gsub("\\\\", "/", cols)), ignore.case = TRUE)
  m <- as_assay(df, cols, df$Protein.Group, nm)
  pick <- function(n) if (n %in% names(df)) df[[n]] else rep(NA, nrow(df))
  parsed_block(m, data.frame(feature_id = rownames(m), gene_symbol = as.character(pick("Genes")),
                             description = as.character(pick("First.Protein.Description")), stringsAsFactors = FALSE))
}

# MS-DIAL (alignment result): filas de metadatos (Class, File type...) encima de la cabecera «Alignment ID».
read_msdial <- function(path) {
  lines <- readLines(path, n = 50L, warn = FALSE)
  h <- grep("^Alignment ID\t", lines)[1]
  if (is.na(h)) {
    stop("No parece una tabla de alineamiento de MS-DIAL (falta la fila \u00abAlignment ID\u00bb).", call. = FALSE)
  }
  meta <- utils::read.delim(path, header = FALSE, nrows = h - 1L, sep = "\t", quote = "", colClasses = "character",
                            na.strings = "")
  df <- read_tsv_raw(path, skip = h - 1L)
  has_meta <- function(j) j <= ncol(meta) && any(!is.na(meta[[j]]) & nzchar(meta[[j]]))
  is_sample <- vapply(seq_along(df), function(j) has_meta(j) && is_numeric_like(df[[j]]), logical(1))
  is_sample[seq_len(match("Alignment ID", names(df)))] <- FALSE
  cols <- names(df)[is_sample]
  cols <- setdiff(cols, c("Average Rt(min)", "Average Mz", "Fill %", "Total score", "S/N average"))
  if (!length(cols)) stop("No encuentro columnas de muestras en la tabla de MS-DIAL.", call. = FALSE)
  ids <- paste0("ID", df[["Alignment ID"]])
  m <- as_assay(df, cols, ids)
  pick <- function(n) if (n %in% names(df)) df[[n]] else rep(NA, nrow(df))
  parsed_block(m, data.frame(feature_id = ids, name = as.character(pick("Metabolite name")),
                             mz = as.numeric(pick("Average Mz")), rt = as.numeric(pick("Average Rt(min)")),
                             adduct = as.character(pick("Adduct type")), stringsAsFactors = FALSE))
}

# MZmine feature list (CSV): columnas «datafile:<muestra>:area» (MZmine 3) o «<muestra> Peak area» (MZmine 2).
read_mzmine <- function(path) {
  df <- utils::read.csv(path, check.names = FALSE, stringsAsFactors = FALSE, na.strings = c("", "NA"))
  cols <- grep("^datafile:.*:area$", names(df), value = TRUE)
  nm <- sub("^datafile:(.*):area$", "\\1", cols)
  if (!length(cols)) {
    cols <- grep(" Peak area$", names(df), value = TRUE)
    nm <- sub(" Peak area$", "", cols)
  }
  if (!length(cols)) stop("No encuentro columnas de \u00e1rea de MZmine.", call. = FALSE)
  nm <- sub("\\.(mzML|mzXML|raw)$", "", nm, ignore.case = TRUE)
  idc <- intersect(c("id", "row ID"), names(df))[1]
  mzc <- intersect(c("mz", "row m/z"), names(df))[1]
  rtc <- intersect(c("rt", "row retention time"), names(df))[1]
  ids <- sprintf("M%s_%.4f_%.2f", df[[idc]], as.numeric(df[[mzc]]), as.numeric(df[[rtc]]))
  m <- as_assay(df, cols, ids, nm)
  parsed_block(m, data.frame(feature_id = ids, mz = as.numeric(df[[mzc]]), rt = as.numeric(df[[rtc]]),
                             stringsAsFactors = FALSE))
}

# ------------------------------------------------------------------ conteos (RNA-seq)

counts_block <- function(m, feature_meta) {
  if (any(m < 0, na.rm = TRUE) || any(m != round(m), na.rm = TRUE)) {
    stop("Una matriz de conteos debe tener enteros \u2265 0 (\u00bfson datos ya normalizados? usa el formato table).",
         call. = FALSE)
  }
  n_na <- sum(is.na(m))
  m[is.na(m)] <- 0
  list(assay = m, orientation = "features_rows",
       sample_meta = data.frame(sample_id = colnames(m), stringsAsFactors = FALSE), feature_meta = feature_meta,
       warning = if (n_na) sprintf("%d celdas vac\u00edas de la matriz de conteos se toman como 0.", n_na))
}

# Matriz de conteos con genes en filas (primera columna = id del gen).
read_counts <- function(path) {
  t <- oa_read_omics_table(path, orientation = "features_rows")
  counts_block(t$assay, t$feature_meta)
}

# Salida de featureCounts: Geneid, Chr, Start, End, Strand, Length y una columna por BAM.
read_featurecounts <- function(path) {
  df <- utils::read.delim(path, comment.char = "#", check.names = FALSE, stringsAsFactors = FALSE)
  if (!"Geneid" %in% names(df)) stop("No parece una salida de featureCounts (falta Geneid).", call. = FALSE)
  ann <- c("Geneid", "Chr", "Start", "End", "Strand", "Length")
  cols <- setdiff(names(df), ann)
  nm <- sub("\\.(bam|sam)$", "", basename(cols), ignore.case = TRUE)
  m <- as.matrix(df[cols])
  storage.mode(m) <- "numeric"
  dimnames(m) <- list(df$Geneid, nm)
  check_unique(df$Geneid, "Geneid")
  counts_block(m, data.frame(feature_id = df$Geneid, length = df$Length, stringsAsFactors = FALSE))
}

# ------------------------------------------------------------------ salmon y kallisto con tximport

# Huella de un fichero o de una carpeta (huella de las huellas de sus ficheros, en orden).
input_sha256 <- function(path) {
  if (!dir.exists(path)) return(digest::digest(file = path, algo = "sha256"))
  fs <- sort(list.files(path, recursive = TRUE))
  digest::digest(paste(fs, vapply(file.path(path, fs), digest::digest, "", file = TRUE, algo = "sha256")),
                 algo = "sha256")
}

# Descomprime un .zip en una carpeta temporal sin dejar escapar rutas (zip slip) ni bombas de descompresion.
safe_unzip <- function(zip, max_bytes = 2 * 1024^3, max_files = 5000L) {
  lst <- utils::unzip(zip, list = TRUE)
  bad <- grepl("^(/|[A-Za-z]:)", lst$Name) | grepl("(^|[/\\\\])\\.\\.([/\\\\]|$)", lst$Name)
  if (any(bad)) stop("El .zip contiene rutas no permitidas: ", lst$Name[bad][1], call. = FALSE)
  if (nrow(lst) > max_files || sum(lst$Length) > max_bytes) {
    stop("El .zip es demasiado grande (ficheros o tama\u00f1o descomprimido).", call. = FALSE)
  }
  out <- tempfile("tximport-")
  dir.create(out)
  utils::unzip(zip, exdir = out)
  out
}

OA_GALAXY_FIELDS <- c("server", "workflow_version", "salmon_version", "gencode_reference")
OA_GALAXY_RMA_FIELDS <- c("server", "workflow_version", "cdf_package", "cdf_version", "rma_package_version")
OA_GALAXY_MIRDEEP2_FIELDS <- c("server", "workflow_version", "cutadapt_version", "mirdeep2_version", "mirbase_version",
                               "adapter_3p")
OA_GALAXY_METAPHLAN_FIELDS <- c("server", "workflow_version", "metaphlan_version", "metaphlan_db", "parameters")

# Procedencia de la ejecucion en Galaxy (M11-13, M11-14): JSON plano con los campos de `fields`, todos con texto.
read_galaxy_provenance <- function(path, fields = OA_GALAXY_FIELDS) {
  if (!is.character(path) || length(path) != 1L || !file.exists(path)) {
    stop("galaxy_provenance: no existe el fichero de procedencia: ", paste(path, collapse = ""), call. = FALSE)
  }
  j <- tryCatch(jsonlite::read_json(path), error = function(e) {
    stop("galaxy_provenance: el fichero no es un JSON v\u00e1lido (", path, ").", call. = FALSE)
  })
  out <- lapply(stats::setNames(fields, fields), function(k) {
    v <- j[[k]]
    if (is.null(v) || !is.character(v) || length(v) != 1L || is.na(v) || !nzchar(trimws(v))) {
      stop("galaxy_provenance: falta '", k, "' (se necesitan ", paste(fields, collapse = ", "), ").",
           call. = FALSE)
    }
    trimws(v)
  })
  c(out, list(sha256 = digest::digest(file = path, algo = "sha256")))
}

read_tximport <- function(path, type, counts_from = "lengthScaledTPM", galaxy = NULL) {
  if (!requireNamespace("tximport", quietly = TRUE)) stop("Falta el paquete tximport.", call. = FALSE)
  dir <- if (dir.exists(path)) {
    path
  } else if (grepl("\\.zip$", path, ignore.case = TRUE)) {
    tmp <- safe_unzip(path)
    on.exit(unlink(tmp, recursive = TRUE), add = TRUE) # hasta 2 GB descomprimidos: no se dejan en tmp
    tmp
  } else {
    stop("Para salmon o kallisto sube un .zip (o una carpeta) con una subcarpeta por muestra.", call. = FALSE)
  }
  # salmon: ademas de <muestra>/quant.sf, la coleccion de Galaxy puede traer <elemento>_quant.sf (prefijo)
  target <- if (type == "salmon") "(^|[._-])quant\\.sf$" else "^abundance\\.tsv$"
  files <- sort(list.files(dir, pattern = target, recursive = TRUE, full.names = TRUE))
  files <- files[!grepl("(^|/)__MACOSX/", files)]
  if (!length(files)) {
    stop("No hay ficheros ", if (type == "salmon") "quant.sf" else "abundance.tsv",
         " en el .zip (una subcarpeta por muestra).", call. = FALSE)
  }
  prefixed <- type == "salmon" & basename(files) != "quant.sf"
  if (any(prefixed) && is.null(galaxy)) {
    stop("El .zip tiene la forma de una colecci\u00f3n de Galaxy (", basename(files[prefixed][1]),
         "): hace falta galaxy_provenance (JSON con ", paste(OA_GALAXY_FIELDS, collapse = ", "), ").", call. = FALSE)
  }
  names(files) <- ifelse(prefixed, sub("[._-]quant\\.sf$", "", basename(files)), basename(dirname(files)))
  check_unique(names(files), "nombres de muestra (subcarpetas o prefijos)")
  t2g <- list.files(dir, pattern = "^tx2gene\\.(csv|tsv|txt)$", recursive = TRUE, full.names = TRUE)
  tx2gene <- NULL
  if (length(t2g)) {
    tx2gene <- utils::read.delim(t2g[[1]], sep = if (grepl("csv$", t2g[[1]])) "," else "\t",
                                 stringsAsFactors = FALSE, check.names = FALSE)[, 1:2]
  }
  txi <- suppressMessages(tximport::tximport(files, type = type, tx2gene = tx2gene, txOut = is.null(tx2gene),
                                             countsFromAbundance = counts_from))
  m <- round(txi$counts)
  storage.mode(m) <- "double"
  res <- counts_block(m, data.frame(feature_id = rownames(m), stringsAsFactors = FALSE))
  if (!is.null(galaxy)) { # M11-13: tx2gene con su huella; sin ella, aviso (la matriz queda por transcrito)
    if (length(t2g)) {
      res$tx2gene_sha256 <- digest::digest(file = t2g[[1]], algo = "sha256")
    } else {
      res$warning <- paste(c(res$warning, paste0("El .zip de Galaxy no trae tx2gene: los recuentos quedan por ",
                                                 "tr\u00e1nscrito, no por gen (M11-13).")), collapse = " ")
    }
  }
  res
}

# ------------------------------------------------------------------ RMA de CEL hecho en Galaxy (M11-14)

read_tsv_chr <- function(path, what) {
  tryCatch(
    utils::read.delim(path, sep = "\t", header = TRUE, check.names = FALSE, quote = "", comment.char = "",
                      colClasses = "character", na.strings = c("", "NA"), stringsAsFactors = FALSE),
    error = function(e) stop(what, ": no se puede leer como TSV (", basename(path), ").", call. = FALSE)
  )
}

need_cols <- function(df, cols, what) {
  miss <- setdiff(cols, names(df))
  if (length(miss)) {
    stop(what, ": falta la columna '", miss[1], "' (se necesitan ", paste(cols, collapse = ", "), ").", call. = FALSE)
  }
}

rma_sample_name <- function(x) sub("\\.cel(\\.gz)?$", "", trimws(x), ignore.case = TRUE)

# Tabla de control del flujo: fichero, chip, entra (si/no) y motivo; chip -> nombre de bloque (M11-9).
read_cel_control <- function(path) {
  ctl <- read_tsv_chr(path, "cel_control")
  need_cols(ctl, c("fichero", "chip", "entra"), "cel_control")
  if (anyNA(ctl$fichero) || anyNA(ctl$chip)) stop("cel_control: hay filas sin fichero o sin chip.", call. = FALSE)
  ctl$chip <- trimws(ctl$chip)
  ctl$sample_id <- rma_sample_name(ctl$fichero)
  check_unique(ctl$sample_id, "nombres de muestra en cel_control")
  e <- tolower(trimws(ctl$entra))
  yes <- e %in% c("si", "s\u00ed", "yes", "y", "true", "1")
  if (!all(yes | e %in% c("no", "n", "false", "0"))) {
    stop("cel_control: la columna 'entra' solo admite s\u00ed o no.", call. = FALSE)
  }
  ctl$entra_ok <- yes
  ctl$suffix <- gsub("[^a-z0-9]", "_", tolower(ctl$chip))
  chips <- unique(ctl[c("chip", "suffix")])
  dup <- chips$suffix[duplicated(chips$suffix)]
  if (length(dup)) {
    stop("cel_control: chips distintos dan el mismo nombre de bloque (", dup[1], ").", call. = FALSE)
  }
  ctl
}

# Matriz log2 de un chip (probeset x muestra) + tabla de control + tabla de HGNC (+ mapa de sondas).
read_galaxy_rma <- function(path, cel_control, hgnc_table, probe_map = NULL) {
  ctl <- read_cel_control(cel_control)
  df <- read_tsv_chr(path, "galaxy_rma")
  if (ncol(df) < 2L) stop("galaxy_rma: la matriz necesita los probesets y al menos una muestra.", call. = FALSE)
  probes <- df[[1]]
  if (anyNA(probes)) stop("galaxy_rma: hay probesets sin identificador.", call. = FALSE)
  check_unique(probes, "probesets")
  samples <- rma_sample_name(names(df)[-1])
  check_unique(samples, "nombres de muestra")
  m <- vapply(df[-1], function(v) suppressWarnings(as.numeric(v)), numeric(nrow(df)))
  m <- matrix(m, nrow = nrow(df), dimnames = list(probes, samples))
  if (any(!is.finite(m))) stop("galaxy_rma: la matriz tiene valores vac\u00edos o no num\u00e9ricos.", call. = FALSE)
  row <- match(samples, ctl$sample_id)
  if (anyNA(row)) {
    stop("galaxy_rma: muestras de la matriz que no est\u00e1n en cel_control: ",
         paste(utils::head(names(df)[-1][is.na(row)], 5), collapse = ", "), ".", call. = FALSE)
  }
  chip <- unique(ctl$chip[row])
  if (length(chip) > 1L) {
    stop("galaxy_rma: la matriz mezcla muestras de varios chips (", paste(chip, collapse = ", "),
         "); importa una matriz por chip.", call. = FALSE)
  }
  keep <- ctl$entra_ok[row]
  if (!any(keep)) stop("galaxy_rma: ninguna muestra de la matriz entra seg\u00fan cel_control.", call. = FALSE)
  m <- m[, keep, drop = FALSE]
  off <- ctl[ctl$chip == chip & !ctl$entra_ok, , drop = FALSE]
  ids <- id_rma_features(m, hgnc_table, probe_map)
  warning <- c(
    if (nrow(off)) {
      motivo <- ifelse(is.na(off$motivo %||% NA_character_) | !nzchar(off$motivo %||% ""), "sin motivo", off$motivo)
      sprintf("No entran %d ficheros del chip %s: %s.", nrow(off), chip,
              paste0(off$fichero, " (", motivo, ")", collapse = "; "))
    },
    ids$warning
  )
  list(assay = ids$assay, orientation = "features_rows",
       sample_meta = data.frame(sample_id = colnames(ids$assay), stringsAsFactors = FALSE),
       feature_meta = ids$feature_meta, warning = paste(warning, collapse = " "), chip = chip,
       suffix = ctl$suffix[match(chip, ctl$chip)])
}

# Identificadores (M11-5, M11-9, M11-14): sin AFFX; probeset -> Entrez (por <entrez>_at o por probe_map); una sonda por
# Entrez (la de mayor media); Entrez -> simbolo HGNC si tiene uno solo y ningun otro Entrez del chip lo comparte.
id_rma_features <- function(m, hgnc_table, probe_map) {
  probes <- rownames(m)
  affx <- startsWith(probes, "AFFX")
  rest <- probes[!affx]
  n_nomap <- 0L
  n_multi_probe <- 0L
  if (!is.null(probe_map)) {
    pm <- read_tsv_chr(probe_map, "probe_map")
    need_cols(pm, c("probeset", "entrez_id"), "probe_map")
    pm <- unique(pm[!is.na(pm$probeset) & !is.na(pm$entrez_id), c("probeset", "entrez_id")])
    pm$entrez_id <- trimws(pm$entrez_id)
    n_ent <- table(pm$probeset)
    ambiguous <- names(n_ent)[n_ent > 1L]
    entrez <- pm$entrez_id[match(rest, pm$probeset)]
    n_multi_probe <- sum(rest %in% ambiguous)
    entrez[rest %in% ambiguous] <- NA
    n_nomap <- sum(is.na(entrez)) - n_multi_probe
  } else {
    ok <- grepl("^[0-9]+_at$", rest)
    if (!all(ok)) {
      stop("galaxy_rma: los probesets no son <entrez>_at (p. ej. ", rest[!ok][1],
           "): hace falta probe_map (TSV probeset, entrez_id de la misma versi\u00f3n del CDF).", call. = FALSE)
    }
    entrez <- sub("_at$", "", rest)
  }
  sel <- data.frame(probeset = rest, entrez = entrez, stringsAsFactors = FALSE)
  sel <- sel[!is.na(sel$entrez), , drop = FALSE]
  sel$mean <- rowMeans(m[sel$probeset, , drop = FALSE])
  best <- vapply(split(seq_len(nrow(sel)), sel$entrez), function(i) i[which.max(sel$mean[i])], 1L)
  n_dropped <- nrow(sel) - length(best)
  sel <- sel[sort(unname(best)), , drop = FALSE]

  hg <- read_tsv_chr(hgnc_table, "hgnc_table")
  need_cols(hg, c("symbol", "entrez_id"), "hgnc_table")
  hg <- unique(data.frame(symbol = trimws(hg$symbol), entrez = trimws(hg$entrez_id), stringsAsFactors = FALSE))
  hg <- hg[!is.na(hg$symbol) & !is.na(hg$entrez) & nzchar(hg$symbol), , drop = FALSE]
  hg <- hg[hg$entrez %in% sel$entrez, , drop = FALSE]
  syms <- split(hg$symbol, hg$entrez)[sel$entrez]
  n_sym <- vapply(syms, length, 1L)
  holders <- tapply(hg$entrez, hg$symbol, function(x) length(unique(x))) # Entrez del chip que llevan cada simbolo
  one <- n_sym == 1L
  shared <- one & vapply(syms, function(s) length(s) == 1L && holders[[s]] > 1L, logical(1))
  enter <- one & !shared
  new_id <- vapply(syms[enter], `[`, "", 1L)
  ft <- data.frame(feature_id = unname(new_id), entrez_id = sel$entrez[enter], probeset = sel$probeset[enter],
                   stringsAsFactors = FALSE)
  if (!nrow(ft)) stop("galaxy_rma: ning\u00fan probeset llega a s\u00edmbolo HGNC.", call. = FALSE)
  assay <- m[ft$probeset, , drop = FALSE]
  rownames(assay) <- ft$feature_id
  count <- function(label, n) sprintf("%s: %d", label, n)
  reasons <- c(
    count("sondas de control AFFX", sum(affx)),
    if (!is.null(probe_map)) {
      c(count("sin Entrez en el mapa", n_nomap), count("sonda con varios Entrez", n_multi_probe))
    },
    count("Entrez sin s\u00edmbolo", sum(n_sym == 0L)),
    count("Entrez con varios s\u00edmbolos", sum(n_sym > 1L)),
    count("Entrez con s\u00edmbolo compartido", sum(shared))
  )
  list(assay = assay, feature_meta = ft,
       warning = c(sprintf("No entran, por motivo: %s.", paste(reasons, collapse = "; ")),
                   if (n_dropped > 0L || !is.null(probe_map)) {
                     sprintf("Varias sondas por gen (se queda la de mayor media): %s.",
                             count("sondas descartadas por gen", n_dropped))
                   }))
}

# Copia a inputs/ con un nombre dado; si ya esta con la misma huella (tabla compartida entre chips), la reutiliza.
rma_input_plan <- function(project, file, name) {
  dest <- file.path(project, "inputs", name)
  sha <- digest::digest(file = file, algo = "sha256")
  if (file.exists(dest) && !identical(digest::digest(file = dest, algo = "sha256"), sha)) {
    stop("Ya hay un fichero distinto con ese nombre en inputs/: ", name, call. = FALSE)
  }
  list(file = file, dest = dest, source = file.path("inputs", name), sha256 = sha)
}

import_galaxy_rma <- function(project, proj, file, layer, block, galaxy, hgnc_table, probe_map, cel_control) {
  if (!identical(layer, "transcriptomica")) {
    stop("galaxy_rma solo vale con la capa transcriptomica (RMA de microarrays de expresi\u00f3n), no con ", layer,
         ".", call. = FALSE)
  }
  if (is.null(hgnc_table)) {
    stop("galaxy_rma: hace falta hgnc_table (TSV de HGNC con symbol y entrez_id).", call. = FALSE)
  }
  if (is.null(cel_control)) stop("galaxy_rma: hace falta cel_control (tabla de control del flujo).", call. = FALSE)
  for (f in c(hgnc_table, probe_map, cel_control)) {
    if (!file.exists(f)) stop("No existe el fichero: ", f, call. = FALSE)
  }
  parsed <- read_galaxy_rma(file, cel_control, hgnc_table, probe_map)
  name <- paste0(block, "_", parsed$suffix)
  if (!grepl("^[a-z][a-z0-9_]*$", name)) stop("Nombre de bloque no v\u00e1lido: ", name, call. = FALSE)
  if (!is.null(proj$blocks[[name]])) {
    stop("El bloque '", name, "' ya existe en el proyecto; usa otro nombre con block.", call. = FALSE)
  }
  plan <- list(
    cel_control = rma_input_plan(project, cel_control, paste0(name, "_cel_control.tsv")),
    hgnc_table = rma_input_plan(project, hgnc_table, basename(hgnc_table)),
    probe_map = if (!is.null(probe_map)) rma_input_plan(project, probe_map, basename(probe_map))
  )
  if (file.exists(file.path(project, "inputs", basename(file)))) {
    stop("Ya hay un fichero con ese nombre en inputs/: ", basename(file), call. = FALSE)
  }
  dir.create(file.path(project, "inputs"), showWarnings = FALSE)
  source <- copy_to_inputs(project, file)
  for (p in Filter(Negate(is.null), plan)) {
    if (!file.exists(p$dest) && !isTRUE(file.copy(p$file, p$dest))) {
      stop("No pude copiar ", basename(p$file), " a inputs/ (\u00bfespacio o permisos?).", call. = FALSE)
    }
  }
  write_block(project, name, parsed$assay, parsed$feature_meta, parsed$sample_meta)
  proj$blocks[[name]] <- c(
    list(layer = layer, format = "galaxy_rma", source = source, sha256 = input_sha256(file),
         orientation = parsed$orientation, prior_state = list(proposed = "normalized", confirmed = FALSE),
         n_features = nrow(parsed$assay), n_samples = ncol(parsed$assay), chip = parsed$chip),
    lapply(Filter(Negate(is.null), plan), function(p) list(source = p$source, sha256 = p$sha256)),
    list(galaxy = galaxy)
  )
  write_project(project, proj)
  list(block = name, n_features = nrow(parsed$assay), n_samples = ncol(parsed$assay), prior_state = "normalized",
       warning = parsed$warning, chip = parsed$chip)
}

# Estado de validacion de los formatos que parten de lecturas (M13-7): mismos campos que `validation` de un module.yaml.
# Fijado en el codigo del motor; `date` va vacia mientras el estado es `experimental`. `dada2_16s` paso a `validated`
# con el contraste de su ficha (MiSeq SOP, SILVA 138.2, DADA2 a mano); `mirdeep2`, con los tres pasos de la suya
# (FASTQ sintetico, dos runs de PRJNA590749 y el flujo real de Galaxy; H-M14).
OA_FORMAT_VALIDATION <- list(
  dada2_16s = list(status = "validated", report = "docs/validation/m13/dada2_16s.md", date = "2026-12-14"),
  mirdeep2 = list(status = "validated", report = "docs/validation/m13/mirdeep2.md", date = "2026-12-16"),
  metaphlan = list(status = "experimental", report = "docs/validation/m15/metaphlan.md", date = "")
)

# ------------------------------------------------------------------ miARN por secuenciacion: miRDeep2 en Galaxy (M13-6)

# mature.fa (o .fa.gz) de miRBase: nombre -> MIMAT, de la cabecera (`>hsa-miR-21-5p MIMAT0000076 Homo sapiens ...`).
read_mirbase_mature <- function(path) {
  lines <- tryCatch({
    con <- gzfile(path, "rt")
    on.exit(close(con))
    readLines(con, warn = FALSE)
  }, error = function(e) {
    stop("mirbase_mature: no se puede leer ", basename(path), ".", call. = FALSE)
  })
  hdr <- sub("^>", "", lines[startsWith(lines, ">")])
  if (!length(hdr)) stop("mirbase_mature: ", basename(path), " no tiene cabeceras FASTA.", call. = FALSE)
  parts <- strsplit(trimws(hdr), "[[:space:]]+")
  name <- vapply(parts, `[`, "", 1L)
  mimat <- vapply(parts, function(p) if (length(p) >= 2L) p[[2]] else NA_character_, "")
  bad <- is.na(mimat) | !grepl("^MIMAT[0-9]+$", mimat)
  if (any(bad)) {
    stop("mirbase_mature: la cabecera de '", name[bad][1], "' no trae el identificador MIMAT.", call. = FALSE)
  }
  stats::setNames(mimat, name)
}

# Una tabla de Quantifier por muestra -> lista (por muestra) de recuentos por miARN maduro: maximo entre precursores.
mirdeep2_tables <- function(path) {
  dir <- if (dir.exists(path)) {
    path
  } else if (grepl("\\.zip$", path, ignore.case = TRUE)) {
    tmp <- safe_unzip(path)
    on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
    tmp
  } else {
    stop("mirdeep2: sube un .zip (la coleccion de Galaxy) o una carpeta con una tabla por muestra.", call. = FALSE)
  }
  ext <- "\\.(tabular|tsv|csv|txt)$"
  files <- list.files(dir, pattern = ext, recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
  rel <- substring(files, nchar(dir) + 2L)
  files <- files[!grepl("(^|/)(__MACOSX|\\.)", rel)]
  files <- files[order(basename(files), method = "radix")]
  if (!length(files)) stop("mirdeep2: no hay tablas (.tabular, .tsv, .csv o .txt) en la entrada.", call. = FALSE)
  samples <- sub(ext, "", basename(files), ignore.case = TRUE)
  check_unique(samples, "nombres de muestra (ficheros)")
  one <- lapply(seq_along(files), function(i) {
    what <- paste0("mirdeep2 (", samples[i], ")")
    tb <- read_tsv_chr(files[i], what)
    need_cols(tb, c("#miRNA", "read_count", "precursor"), what)
    if (!nrow(tb)) stop(what, ": la tabla no tiene filas.", call. = FALSE)
    rc <- suppressWarnings(as.numeric(tb$read_count))
    if (anyNA(rc) || any(rc < 0) || any(rc != round(rc))) {
      stop(what, ": read_count debe ser entero (\u00bfse us\u00f3 la opci\u00f3n de pesos de miRDeep2?).",
           call. = FALSE)
    }
    nm <- trimws(tb[["#miRNA"]])
    if (anyNA(nm) || !all(nzchar(nm))) stop(what, ": hay filas sin nombre de miARN.", call. = FALSE)
    keys <- sort(unique(nm), method = "radix")
    vapply(stats::setNames(keys, keys), function(k) max(rc[nm == k]), 0)
  })
  names(one) <- samples
  one
}

read_mirna_control <- function(path, samples) {
  ctl <- read_tsv_chr(path, "mirna_control")
  need_cols(ctl, c("sample_id", "reads_total", "reads_trimmed"), "mirna_control")
  ctl <- ctl[, c("sample_id", "reads_total", "reads_trimmed")]
  ctl[] <- lapply(ctl, trimws)
  if (anyNA(ctl$sample_id) || !all(nzchar(ctl$sample_id))) {
    stop("mirna_control: hay filas sin sample_id.", call. = FALSE)
  }
  check_unique(ctl$sample_id, "sample_id en mirna_control")
  for (k in c("reads_total", "reads_trimmed")) {
    v <- suppressWarnings(as.numeric(ctl[[k]]))
    if (anyNA(v) || any(v < 0) || any(v != round(v))) {
      stop("mirna_control: '", k, "' debe tener enteros \u2265 0 en todas las filas.", call. = FALSE)
    }
  }
  extra <- setdiff(ctl$sample_id, samples)
  if (length(extra)) {
    stop("mirna_control: muestras que no est\u00e1n en las tablas: ", paste(utils::head(extra, 5), collapse = ", "),
         ".", call. = FALSE)
  }
  falta <- setdiff(samples, ctl$sample_id)
  if (length(falta)) {
    stop("mirna_control: faltan muestras de las tablas: ", paste(utils::head(falta, 5), collapse = ", "), ".",
         call. = FALSE)
  }
  ctl[match(samples, ctl$sample_id), , drop = FALSE]
}

read_mirdeep2 <- function(path, mirbase_mature, mirna_control) {
  tabs <- mirdeep2_tables(path)
  first <- names(tabs[[1]])
  for (s in names(tabs)) {
    if (!setequal(names(tabs[[s]]), first)) {
      stop("mirdeep2: la tabla de '", s, "' no trae los mismos mi\u00c1RN que la de '", names(tabs)[1], "'.",
           call. = FALSE)
    }
  }
  mimat <- read_mirbase_mature(mirbase_mature)
  unknown <- setdiff(first, names(mimat))
  if (length(unknown)) {
    stop("mirdeep2: el miARN '", unknown[1], "' no est\u00e1 en mirbase_mature (", length(unknown), " en total).",
         call. = FALSE)
  }
  m <- vapply(tabs, function(v) v[first], numeric(length(first)))
  dim(m) <- c(length(first), length(tabs))
  dimnames(m) <- list(first, names(tabs))
  ctl <- read_mirna_control(mirna_control, colnames(m))
  reads_mirna <- colSums(m)
  trimmed <- as.numeric(ctl$reads_trimmed)
  ctl$reads_mirna <- format(reads_mirna, scientific = FALSE, trim = TRUE)
  pct <- ifelse(trimmed > 0, 100 * reads_mirna / trimmed, NA_real_)
  ctl$pct_mirna <- ifelse(is.na(pct), "", as.character(pct))
  res <- counts_block(m, data.frame(feature_id = first, mimat = unname(mimat[first]), stringsAsFactors = FALSE))
  res$control <- ctl
  res
}

import_mirdeep2 <- function(project, proj, file, layer, block, galaxy, mirbase_mature, mirna_control) {
  if (!identical(layer, "transcriptomica")) {
    stop("mirdeep2 solo vale con la capa transcriptomica (miARN por secuenciaci\u00f3n), no con ", layer, ".",
         call. = FALSE)
  }
  if (identical(proj$sensitivity, "clinical")) {
    stop("mirdeep2 no se admite en un proyecto clinical: las lecturas deben ser de acceso abierto (M13-6).",
         call. = FALSE)
  }
  if (is.null(galaxy)) {
    stop("mirdeep2: hace falta galaxy_provenance (JSON con ", paste(OA_GALAXY_MIRDEEP2_FIELDS, collapse = ", "), ").",
         call. = FALSE)
  }
  if (is.null(mirbase_mature)) {
    stop("mirdeep2: hace falta mirbase_mature (el mature.fa usado en Galaxy).", call. = FALSE)
  }
  if (is.null(mirna_control)) {
    stop("mirdeep2: hace falta mirna_control (TSV con sample_id, reads_total y reads_trimmed).", call. = FALSE)
  }
  for (f in c(mirbase_mature, mirna_control)) {
    if (!file.exists(f)) stop("No existe el fichero: ", f, call. = FALSE)
  }
  if (!is.null(proj$blocks[[block]])) {
    stop("El bloque '", block, "' ya existe en el proyecto; usa otro nombre con block.", call. = FALSE)
  }
  ctl_name <- paste0(block, "_mirna_control.tsv")
  if (file.exists(file.path(project, "inputs", ctl_name))) {
    stop("Ya hay un fichero con ese nombre en inputs/: ", ctl_name, call. = FALSE)
  }
  parsed <- read_mirdeep2(file, mirbase_mature, mirna_control)
  mature_plan <- rma_input_plan(project, mirbase_mature, basename(mirbase_mature))
  dir.create(file.path(project, "inputs"), showWarnings = FALSE)
  source <- copy_to_inputs(project, file)
  if (!file.exists(mature_plan$dest) && !isTRUE(file.copy(mature_plan$file, mature_plan$dest))) {
    stop("No pude copiar ", basename(mirbase_mature), " a inputs/ (\u00bfespacio o permisos?).", call. = FALSE)
  }
  ctl_path <- file.path(project, "inputs", ctl_name)
  utils::write.table(parsed$control, ctl_path, sep = "\t", quote = FALSE, row.names = FALSE, na = "")
  write_block(project, block, parsed$assay, parsed$feature_meta, parsed$sample_meta)
  proj$blocks[[block]] <- list(
    layer = layer, format = "mirdeep2", source = source, sha256 = input_sha256(file), orientation = parsed$orientation,
    prior_state = list(proposed = "raw", confirmed = FALSE), n_features = nrow(parsed$assay),
    n_samples = ncol(parsed$assay), compositional = FALSE,
    mirbase_mature = list(source = mature_plan$source, sha256 = mature_plan$sha256),
    control = list(source = file.path("inputs", ctl_name), sha256 = digest::digest(file = ctl_path, algo = "sha256")),
    galaxy = galaxy, validation = OA_FORMAT_VALIDATION[["mirdeep2"]]
  )
  write_project(project, proj)
  list(block = block, n_features = nrow(parsed$assay), n_samples = ncol(parsed$assay), prior_state = "raw",
       warning = parsed$warning, validation = OA_FORMAT_VALIDATION[["mirdeep2"]])
}
