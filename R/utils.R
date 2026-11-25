# Core utilities, colorblind-safe palettes, branding config, and safe exports.

`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0 || (length(x) == 1 && is.na(x))) y else x
}

# Environment-driven branding so the public repo stays neutral while university
# deployments (e.g. UAX classrooms) can configure institutional branding via .env.
get_brand_config <- function() {
  get_env <- function(key, default) {
    val <- Sys.getenv(key, unset = "")
    if (nzchar(trimws(val))) trimws(val) else default
  }
  accent <- get_env("APP_ACCENT_COLOR", "#0F5C78")
  if (!grepl("^#[0-9A-Fa-f]{6}$", accent)) {
    accent <- "#0F5C78"
  }
  list(
    title = get_env("APP_TITLE", "OmicsAnalyst Classroom"),
    subtitle = get_env("APP_SUBTITLE", "Open teaching platform for proteomics & metabolomics analysis"),
    institution = get_env("APP_INSTITUTION", "Open Omics Education"),
    badge = get_env("APP_BADGE", "R + Shiny + Bioconductor"),
    logo_primary = get_env("APP_LOGO_PRIMARY", "OMICS"),
    logo_accent = get_env("APP_LOGO_ACCENT", "LAB"),
    accent_color = accent,
    max_upload_mb = suppressWarnings(as.numeric(get_env("APP_MAX_UPLOAD_MB", "50"))) %||% 50,
    max_samples = suppressWarnings(as.integer(get_env("APP_MAX_SAMPLES", "2000"))) %||% 2000L,
    max_features = suppressWarnings(as.integer(get_env("APP_MAX_FEATURES", "20000"))) %||% 20000L,
    max_permutations = suppressWarnings(as.integer(get_env("APP_MAX_PERMUTATIONS", "200"))) %||% 200L
  )
}

# Okabe-Ito colorblind-safe base palette, smoothly extended if > 8 classes.
get_class_palette <- function(classes) {
  lv <- if (is.factor(classes)) levels(classes) else unique(as.character(classes))
  n <- length(lv)
  base_cols <- c(
    "#0072B2", # blue
    "#D55E00", # vermilion
    "#009E73", # bluish green
    "#CC79A7", # reddish purple
    "#E69F00", # orange
    "#56B4E9", # sky blue
    "#6B4C9A", # violet
    "#7F7F7F"  # neutral gray
  )
  cols <- if (n <= length(base_cols)) {
    base_cols[seq_len(n)]
  } else {
    c(base_cols, grDevices::hcl.colors(n - length(base_cols), palette = "Dark 3"))
  }
  stats::setNames(cols, lv)
}

theme_omics <- function(base_size = 12.5) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(color = "#E6EDF3", linewidth = 0.4),
      axis.title = ggplot2::element_text(color = "#132A3E", face = "bold"),
      axis.text = ggplot2::element_text(color = "#334E68"),
      plot.title = ggplot2::element_text(color = "#132A3E", face = "bold", size = base_size + 2),
      plot.subtitle = ggplot2::element_text(color = "#486581", size = base_size - 1.5),
      legend.title = ggplot2::element_text(color = "#132A3E", face = "bold"),
      strip.text = ggplot2::element_text(color = "#132A3E", face = "bold"),
      plot.background = ggplot2::element_rect(fill = "white", color = NA),
      panel.background = ggplot2::element_rect(fill = "white", color = NA)
    )
}

# Neutralize spreadsheet formula injection when exporting CSV files.
sanitize_csv_df <- function(df) {
  out <- as.data.frame(df, check.names = FALSE, stringsAsFactors = FALSE)
  for (j in seq_len(ncol(out))) {
    col <- out[[j]]
    if (is.character(col) || is.factor(col)) {
      txt <- as.character(col)
      bad <- !is.na(txt) & grepl("^[=+@\t\r-]", txt)
      if (any(bad)) {
        txt[bad] <- paste0("'", txt[bad])
      }
      out[[j]] <- txt
    }
  }
  out
}

save_plot_png <- function(plot_obj, file, width = 9, height = 6, dpi = 300) {
  grDevices::png(filename = file, width = width, height = height, units = "in", res = dpi, bg = "white")
  on.exit(grDevices::dev.off(), add = TRUE)
  if (inherits(plot_obj, "pheatmap")) {
    grid::grid.newpage()
    grid::grid.draw(plot_obj$gtable)
  } else {
    print(plot_obj)
  }
}

save_plot_svg <- function(plot_obj, file, width = 9, height = 6) {
  if (requireNamespace("svglite", quietly = TRUE)) {
    svglite::svglite(filename = file, width = width, height = height, bg = "white")
  } else {
    grDevices::svg(filename = file, width = width, height = height, bg = "white")
  }
  on.exit(grDevices::dev.off(), add = TRUE)
  if (inherits(plot_obj, "pheatmap")) {
    grid::grid.newpage()
    grid::grid.draw(plot_obj$gtable)
  } else {
    print(plot_obj)
  }
}

safe_cor_dist <- function(x, method = "pearson") {
  cmat <- suppressWarnings(stats::cor(t(x), method = method, use = "pairwise.complete.obs"))
  cmat[!is.finite(cmat)] <- 0
  diag(cmat) <- 1
  d <- 1 - cmat
  d[d < 0] <- 0
  stats::as.dist(d)
}

detect_log2_scale <- function(mat) {
  vals <- as.numeric(mat)
  vals <- vals[is.finite(vals)]
  if (length(vals) < 10) {
    return(list(likely_log2 = FALSE, reason = "Insufficient finite values for automatic scale detection."))
  }
  q <- stats::quantile(vals, probs = c(0.01, 0.5, 0.99), na.rm = TRUE)
  has_neg <- any(vals < 0)
  if (has_neg && q[1] >= -15 && q[3] <= 40) {
    return(list(
      likely_log2 = TRUE,
      reason = sprintf("Contains negative values in [%.2f, %.2f] — typical of log2-transformed or centered proteomics data.", q[1], q[3])
    ))
  }
  if (!has_neg && q[1] >= 4 && q[3] <= 42 && (q[3] - q[1]) <= 25 && mean(abs(vals - round(vals)) > 1e-6) > 0.5) {
    return(list(
      likely_log2 = TRUE,
      reason = sprintf("Values lie in [%.2f, %.2f] with continuous decimals — typical of log2 LFQ/TMT proteomics intensities.", q[1], q[3])
    ))
  }
  list(
    likely_log2 = FALSE,
    reason = sprintf("Values span [%.2f, %.2f] — consistent with linear intensities or concentrations.", q[1], q[3])
  )
}
