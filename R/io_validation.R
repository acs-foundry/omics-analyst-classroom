# Universal tabular ingestion (CSV with comma/semicolon/European decimals, TSV/TXT, XLSX)
# and ProteoAnalyst / MetaboAnalyst data QC & missingness filtering.

detect_delimiter <- function(path) {
  lines <- readLines(path, n = 10, warn = FALSE, encoding = "UTF-8")
  lines <- lines[nzchar(trimws(lines))]
  if (!length(lines)) return(list(sep = ",", dec = "."))
  hdr <- lines[1]
  counts <- c(
    "\t" = lengths(regmatches(hdr, gregexpr("\t", hdr, fixed = TRUE))),
    ";"  = lengths(regmatches(hdr, gregexpr(";", hdr, fixed = TRUE))),
    ","  = lengths(regmatches(hdr, gregexpr(",", hdr, fixed = TRUE)))
  )
  sep <- names(counts)[which.max(counts)]
  if (counts[[sep]] == 0) sep <- ","

  # Detect European decimal comma when semicolon or tab separated
  dec <- "."
  if (sep %in% c(";", "\t") && length(lines) >= 2) {
    sample_body <- paste(lines[-1], collapse = " ")
    comma_nums <- lengths(regmatches(sample_body, gregexpr("[0-9],[0-9]", sample_body)))
    dot_nums <- lengths(regmatches(sample_body, gregexpr("[0-9]\\.[0-9]", sample_body)))
    if (comma_nums > dot_nums) dec <- ","
  }
  list(sep = sep, dec = dec)
}

read_tabular_file <- function(path, filename = basename(path)) {
  ext <- tolower(tools::file_ext(filename))
  if (ext %in% c("xlsx", "xls")) {
    if (!requireNamespace("readxl", quietly = TRUE)) {
      stop("Package 'readxl' is required to read Excel files (.xlsx/.xls).")
    }
    raw <- as.data.frame(readxl::read_excel(path, sheet = 1, .name_repair = "minimal"), stringsAsFactors = FALSE)
    return(list(raw = raw, format_note = sprintf("Excel (%s)", ext)))
  }

  fmt <- detect_delimiter(path)
  raw <- utils::read.delim(
    path,
    sep = fmt$sep,
    dec = fmt$dec,
    header = TRUE,
    check.names = FALSE,
    stringsAsFactors = FALSE,
    quote = "\"",
    comment.char = "",
    na.strings = c("", "NA", "NaN", "N/A", "null", "NULL", "#N/A", "NaN", "Inf", "-Inf")
  )
  sep_label <- if (fmt$sep == "\t") "TSV (tab)" else if (fmt$sep == ";") "CSV (semicolon)" else "CSV (comma)"
  dec_label <- if (fmt$dec == ",") "decimal comma" else "decimal dot"
  list(raw = raw, format_note = sprintf("%s, %s", sep_label, dec_label))
}

# Transpose proteomics-style tables (Features in rows, Samples in columns) when the
# first row holds Class labels (e.g. Row 1: "Class", "Control", "Control", "Treated", ...).
orient_dataset <- function(raw, orientation = c("samples_rows", "features_rows")) {
  orientation <- match.arg(orientation)
  if (orientation == "samples_rows") {
    return(list(df = raw, transposed = FALSE, note = NULL))
  }
  if (!is.data.frame(raw) || nrow(raw) < 3 || ncol(raw) < 3) {
    stop("Features-in-rows layout requires a Feature ID column, a first row named 'Class'/'Group' with sample groups, and at least 2 features.")
  }

  first_col <- trimws(as.character(raw[[1]]))
  class_row_idx <- which(tolower(first_col) %in% c("class", "group", "condition", "label"))
  if (!length(class_row_idx)) {
    # Fallback: treat row 1 as class labels if values are non-numeric strings
    row1_vals <- as.character(unlist(raw[1, -1, drop = TRUE]))
    if (all(is.na(suppressWarnings(as.numeric(row1_vals))))) {
      class_row_idx <- 1L
    } else {
      stop("In 'Features in rows' layout, include a row labeled 'Class' (or 'Group') containing each sample's class.")
    }
  }
  ci <- class_row_idx[1]
  sample_names <- colnames(raw)[-1]
  class_labels <- trimws(as.character(unlist(raw[ci, -1, drop = TRUE])))
  feat_rows <- raw[-ci, , drop = FALSE]
  feat_names <- trimws(as.character(feat_rows[[1]]))
  val_mat <- t(as.matrix(feat_rows[, -1, drop = FALSE]))
  colnames(val_mat) <- feat_names
  out <- data.frame(
    Sample = sample_names,
    Class = class_labels,
    as.data.frame(val_mat, check.names = FALSE, stringsAsFactors = FALSE),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  rownames(out) <- NULL
  list(
    df = out,
    transposed = TRUE,
    note = sprintf("Transposed features-in-rows table (%d samples x %d features) using row '%s' as class labels.",
                   nrow(out), ncol(out) - 2L, first_col[ci])
  )
}

read_omics_table <- function(
  path,
  filename = basename(path),
  orientation = "samples_rows",
  omics_type = "metabolomics_linear",
  max_missing_pct = 50,
  min_valid_per_group = 0,
  limits = get_brand_config()
) {
  loaded <- read_tabular_file(path, filename = filename)
  oriented <- orient_dataset(loaded$raw, orientation = orientation)
  res <- validate_dataset(
    oriented$df,
    omics_type = omics_type,
    max_missing_pct = max_missing_pct,
    min_valid_per_group = min_valid_per_group,
    limits = limits
  )
  res$format_note <- loaded$format_note
  if (!is.null(oriented$note)) {
    res$info <- c(oriented$note, res$info)
  }
  res
}

# Backward-compatible alias
read_metabo_csv <- function(path) {
  read_omics_table(path, filename = basename(path), orientation = "samples_rows", max_missing_pct = 100)
}

validate_dataset <- function(
  raw,
  omics_type = "metabolomics_linear",
  max_missing_pct = 50,
  min_valid_per_group = 0,
  limits = get_brand_config()
) {
  errors <- character()
  warnings <- character()
  info <- character()

  if (!is.data.frame(raw) || ncol(raw) < 3) {
    return(list(
      ok = FALSE,
      errors = "The table must contain at least Sample, Class, and one numeric feature column.",
      warnings = character(),
      info = character(),
      raw = raw,
      data = NULL,
      class = factor(),
      class_summary = data.frame(),
      summary = data.frame(),
      missing_by_feature = data.frame(),
      missing_by_sample = data.frame(),
      scale_hint = list(likely_log2 = FALSE, reason = ""),
      is_log2_input = identical(omics_type, "proteomics_log2"),
      omics_type = omics_type
    ))
  }

  if (nrow(raw) > limits$max_samples) {
    errors <- c(errors, sprintf("Dataset has %d samples, exceeding the classroom safety limit (%d).", nrow(raw), limits$max_samples))
  }
  if ((ncol(raw) - 2L) > limits$max_features) {
    errors <- c(errors, sprintf("Dataset has %d features, exceeding the classroom safety limit (%d).", ncol(raw) - 2L, limits$max_features))
  }

  names(raw)[1:2] <- c("Sample", "Class")
  raw$Sample <- trimws(as.character(raw$Sample))
  raw$Class <- trimws(as.character(raw$Class))

  if (any(is.na(raw$Sample) | raw$Sample == "")) {
    errors <- c(errors, "Sample names cannot be empty.")
  }
  if (anyDuplicated(raw$Sample)) {
    warnings <- c(warnings, "Duplicate sample names were detected; unique suffixes were added internally.")
    raw$Sample <- make.unique(raw$Sample, sep = "_")
  }
  if (any(is.na(raw$Class) | raw$Class == "")) {
    errors <- c(errors, "Class labels cannot be empty.")
  }

  feature_names <- trimws(as.character(names(raw)[-(1:2)]))
  if (any(is.na(feature_names) | feature_names == "")) {
    blank <- is.na(feature_names) | feature_names == ""
    feature_names[blank] <- paste0("Feature_", which(blank))
    warnings <- c(warnings, sprintf("%d unnamed feature column(s) were automatically named.", sum(blank)))
  }
  if (anyDuplicated(feature_names)) {
    warnings <- c(warnings, "Duplicate feature names were detected; unique suffixes were added internally.")
    feature_names <- make.unique(feature_names, sep = "_")
  }
  names(raw)[-(1:2)] <- feature_names

  feature_df <- raw[, -(1:2), drop = FALSE]
  non_numeric_cells <- 0L
  numeric_list <- lapply(feature_df, function(x) {
    if (is.numeric(x)) return(as.numeric(x))
    txt <- trimws(as.character(x))
    old_na <- is.na(txt) | txt == ""
    suppressWarnings(num <- as.numeric(txt))
    # Fallback for European decimal commas inside mixed columns
    retry <- !old_na & is.na(num) & grepl("^-?[0-9]+,[0-9]+([eE][+-]?[0-9]+)?$", txt)
    if (any(retry)) {
      suppressWarnings(num[retry] <- as.numeric(sub(",", ".", txt[retry], fixed = TRUE)))
    }
    non_numeric_cells <<- non_numeric_cells + sum(!old_na & is.na(num))
    num
  })
  numeric_df <- as.data.frame(numeric_list, check.names = FALSE)
  rownames(numeric_df) <- raw$Sample
  class <- factor(raw$Class, levels = unique(raw$Class))
  class_counts <- table(class)

  if (nlevels(class) < 2) {
    errors <- c(errors, "At least two classes are required.")
  }
  if (any(class_counts < 2)) {
    warnings <- c(warnings, "One or more classes have fewer than 2 samples; inferential tests may be unstable.")
  }
  if (non_numeric_cells > 0) {
    warnings <- c(warnings, sprintf("%d non-numeric feature cell(s) were converted to NA.", non_numeric_cells))
  }

  # In proteomics linear LFQ tables, exact 0 often represents undetected signal (convert 0 -> NA optional)
  n_zeros_raw <- sum(numeric_df == 0, na.rm = TRUE)
  if (identical(omics_type, "proteomics_linear") && n_zeros_raw > 0) {
    numeric_df[numeric_df == 0] <- NA_real_
    info <- c(info, sprintf("Proteomics linear mode: %d zero intensity cell(s) treated as missing (below detection limit).", n_zeros_raw))
  }

  n_features_initial <- ncol(numeric_df)

  # Remove all-missing features
  all_missing <- vapply(numeric_df, function(x) all(is.na(x)), logical(1))
  if (any(all_missing)) {
    warnings <- c(warnings, sprintf("%d feature(s) with 100%% missing values were removed.", sum(all_missing)))
    numeric_df <- numeric_df[, !all_missing, drop = FALSE]
  }

  # Missingness filter (% NA across all samples)
  if (ncol(numeric_df) > 0 && is.finite(max_missing_pct) && max_missing_pct < 100) {
    miss_pct <- colMeans(is.na(numeric_df)) * 100
    drop_miss <- miss_pct > max_missing_pct
    if (any(drop_miss)) {
      info <- c(info, sprintf("%d feature(s) exceeded %.0f%% missing values and were filtered out.", sum(drop_miss), max_missing_pct))
      numeric_df <- numeric_df[, !drop_miss, drop = FALSE]
    }
  }

  # Optional proteomics per-group valid value filter (keep feature if at least 1 group has >= K valid values)
  if (ncol(numeric_df) > 0 && is.finite(min_valid_per_group) && min_valid_per_group > 0) {
    valid_ok <- vapply(seq_len(ncol(numeric_df)), function(j) {
      x <- numeric_df[[j]]
      any(vapply(levels(class), function(lv) sum(!is.na(x[class == lv])) >= min_valid_per_group, logical(1)))
    }, logical(1))
    if (any(!valid_ok)) {
      info <- c(info, sprintf("%d feature(s) lacked >= %d valid values in at least one group and were filtered out.", sum(!valid_ok), as.integer(min_valid_per_group)))
      numeric_df <- numeric_df[, valid_ok, drop = FALSE]
    }
  }

  # Remove constant features
  if (ncol(numeric_df) > 0) {
    zero_var <- vapply(numeric_df, function(x) {
      v <- stats::var(x, na.rm = TRUE)
      is.na(v) || v == 0
    }, logical(1))
    if (any(zero_var)) {
      warnings <- c(warnings, sprintf("%d constant (zero-variance) feature(s) were removed.", sum(zero_var)))
      numeric_df <- numeric_df[, !zero_var, drop = FALSE]
    }
  }

  if (ncol(numeric_df) < 2) {
    errors <- c(errors, "At least 2 non-constant numeric features must remain after QC filtering.")
  }

  mat <- as.matrix(numeric_df)
  storage.mode(mat) <- "numeric"

  scale_hint <- detect_log2_scale(mat)
  is_log2_input <- identical(omics_type, "proteomics_log2")
  if (isTRUE(scale_hint$likely_log2) && !is_log2_input) {
    warnings <- c(
      warnings,
      paste("Scale check:", scale_hint$reason, "Consider selecting 'Proteomics / Omics (already log2-transformed)' to avoid double-log distortion in Volcano FC.")
    )
  } else if (!isTRUE(scale_hint$likely_log2) && is_log2_input && any(mat > 50, na.rm = TRUE)) {
    warnings <- c(
      warnings,
      "Scale check: values exceed 50 while 'already log2' mode is active. Verify whether your input table is still in linear intensity scale."
    )
  }

  total_cells <- max(1L, nrow(mat) * ncol(mat))
  n_missing <- sum(is.na(mat))
  missing_by_sample <- data.frame(
    Sample = rownames(mat),
    Class = as.character(class),
    MissingCount = rowSums(is.na(mat)),
    MissingPct = round(rowMeans(is.na(mat)) * 100, 1),
    check.names = FALSE
  )
  missing_by_feature <- data.frame(
    Feature = colnames(mat),
    MissingCount = colSums(is.na(mat)),
    MissingPct = round(colMeans(is.na(mat)) * 100, 1),
    check.names = FALSE
  )
  missing_by_feature <- missing_by_feature[order(missing_by_feature$MissingPct, decreasing = TRUE), , drop = FALSE]

  summary <- data.frame(
    Metric = c(
      "Samples",
      "Classes",
      "Initial features",
      "Retained features (after QC)",
      "Missing values (%)",
      "Zero values",
      "Negative values",
      "Non-numeric cells converted to NA"
    ),
    Value = c(
      as.character(nrow(raw)),
      as.character(nlevels(class)),
      as.character(n_features_initial),
      as.character(ncol(mat)),
      sprintf("%d (%.1f%%)", n_missing, 100 * n_missing / total_cells),
      as.character(sum(mat == 0, na.rm = TRUE)),
      as.character(sum(mat < 0, na.rm = TRUE)),
      as.character(non_numeric_cells)
    ),
    check.names = FALSE
  )

  class_summary <- data.frame(
    Class = names(class_counts),
    Samples = as.integer(class_counts),
    SharePct = round(100 * as.numeric(class_counts) / sum(class_counts), 1),
    check.names = FALSE
  )

  list(
    ok = length(errors) == 0,
    errors = errors,
    warnings = warnings,
    info = info,
    raw = raw,
    data = mat,
    class = class,
    class_summary = class_summary,
    summary = summary,
    missing_by_sample = missing_by_sample,
    missing_by_feature = missing_by_feature,
    scale_hint = scale_hint,
    is_log2_input = is_log2_input,
    omics_type = omics_type
  )
}

plot_missingness_qc <- function(checked) {
  df <- checked$missing_by_sample
  if (is.null(df) || !nrow(df)) return(NULL)
  pal <- get_class_palette(checked$class)
  df$Sample <- factor(df$Sample, levels = rev(df$Sample))
  ggplot2::ggplot(df, ggplot2::aes(x = Sample, y = MissingPct, fill = Class)) +
    ggplot2::geom_col(width = 0.72, alpha = 0.9) +
    ggplot2::coord_flip() +
    ggplot2::scale_fill_manual(values = pal) +
    ggplot2::scale_y_continuous(limits = c(0, max(10, max(df$MissingPct, na.rm = TRUE) * 1.15))) +
    ggplot2::labs(
      title = "Sample Missingness QC",
      subtitle = sprintf("Retained features: %d | Overall missingness: %.1f%%",
                         ncol(checked$data), mean(is.na(checked$data)) * 100),
      x = NULL,
      y = "Missing features (%)"
    ) +
    theme_omics()
}
