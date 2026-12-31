OA_PRESETS <- list(
  default = list(base_size = 9, width_mm = 120, point_size = 1.2, line = 0.4, frame = TRUE),
  nature = list(base_size = 7, width_mm = 89, point_size = 0.8, line = 0.25, frame = FALSE),
  cell = list(base_size = 8, width_mm = 85, point_size = 1.0, line = 0.35, frame = TRUE),
  classic = list(base_size = 9, width_mm = 120, point_size = 1.4, line = 0.5, frame = TRUE, box = TRUE),
  science = list(base_size = 7, width_mm = 55, point_size = 0.8, line = 0.3, frame = TRUE),
  lancet = list(base_size = 8, width_mm = 75, point_size = 1.0, line = 0.3, frame = TRUE),
  poster = list(base_size = 16, width_mm = 250, point_size = 2.5, line = 0.8, frame = TRUE)
)

OA_PALETTES <- list(
  okabe_ito = c(up = "#D55E00", down = "#0072B2", ns = "#BBBBBB"),
  viridis = c(up = "#FDE725", down = "#440154", ns = "#C8C8C8"),
  cividis = c(up = "#FFEA46", down = "#00204D", ns = "#C8C8C8"),
  nature_blue_coral = c(up = "#E64B35", down = "#3C5488", ns = "#B0B0B0"),
  classic = c(up = "#E8318A", down = "#E8318A", ns = "#8A8A8A", g1 = "#FF0000", g2 = "#00C000"),
  tol_bright = c(up = "#EE6677", down = "#4477AA", ns = "#BBBBBB", g1 = "#4477AA", g2 = "#EE6677"),
  tol_muted = c(up = "#CC6677", down = "#332288", ns = "#DDDDDD", g1 = "#332288", g2 = "#CC6677"),
  tableau10 = c(up = "#E15759", down = "#4E79A7", ns = "#BAB0AC", g1 = "#4E79A7", g2 = "#F28E2B"),
  npg = c(up = "#E64B35", down = "#4DBBD5", ns = "#B0B0B0", g1 = "#E64B35", g2 = "#4DBBD5")
)

#' Estilos de figura disponibles
#' @return Lista con `presets` y `palettes`.
#' @export
oa_styles <- function() list(presets = names(OA_PRESETS), palettes = names(OA_PALETTES))

resolve_style <- function(style) {
  style <- utils::modifyList(list(preset = "default", palette = "okabe_ito", theme = "light"), style %||% list())
  if (!style$preset %in% names(OA_PRESETS)) {
    stop("Preset de estilo desconocido: ", style$preset, ". Usa: ", paste(names(OA_PRESETS), collapse = ", "),
         call. = FALSE)
  }
  if (!style$palette %in% names(OA_PALETTES)) {
    stop("Paleta desconocida: ", style$palette, ". Usa: ", paste(names(OA_PALETTES), collapse = ", "), call. = FALSE)
  }
  style
}

style_objects <- function(style) {
  p <- OA_PRESETS[[style$preset]]
  dark <- identical(style$theme, "dark")
  fg <- if (dark) "#E6E6E6" else "#1A1A1A"
  bg <- if (dark) "#1E1E1E" else "#FFFFFF"
  theme <- ggplot2::theme_minimal(base_size = p$base_size, base_family = "sans") +
    ggplot2::theme(
      text = ggplot2::element_text(colour = fg), axis.text = ggplot2::element_text(colour = fg),
      plot.background = ggplot2::element_rect(fill = bg, colour = NA),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = if (p$frame) ggplot2::element_blank() else
        ggplot2::element_line(linewidth = p$line / 2, colour = if (dark) "#3A3A3A" else "#E5E5E5"),
      axis.line = if (p$frame) ggplot2::element_line(linewidth = p$line, colour = fg) else ggplot2::element_blank(),
      legend.position = "top", plot.title = ggplot2::element_text(face = "bold", size = p$base_size + 1)
    )
  if (isTRUE(p$box)) { # aspecto «classic» de las figuras de XiaLab: marco completo y fondo blanco
    theme <- theme + ggplot2::theme(panel.border = ggplot2::element_rect(colour = fg, fill = NA, linewidth = p$line),
                                    axis.line = ggplot2::element_blank())
  }
  pal_base <- c("#0072B2", "#D55E00", "#009E73", "#CC79A7", "#E69F00", "#56B4E9", "#F0E442", "#000000")
  palette_fn <- function(n) {
    n <- max(1L, as.integer(n))
    if (n <= length(pal_base)) pal_base[seq_len(n)] else grDevices::colorRampPalette(pal_base)(n)
  }
  list(theme = theme, colors = OA_PALETTES[[style$palette]], palette_fn = palette_fn,
       point_size = p$point_size, width_mm = p$width_mm, clinical = isTRUE(style$clinical))
}

render_python_figures <- function(mod_dir, results, params, so, run_dir, step_id,
                                  figure = NULL, format = NULL, dpi = 300, width_mm = NULL,
                                  python_env = "default") {
  plot_py <- file.path(mod_dir, "plot.py")
  if (!file.exists(plot_py) || !length(results)) return(list())
  td <- tempfile("oa_pyplot_")
  dir.create(td, recursive = TRUE)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)
  res_paths <- list()
  for (nm in names(results)) {
    p <- file.path(td, paste0(nm, ".csv"))
    utils::write.csv(as.data.frame(results[[nm]], stringsAsFactors = FALSE), p, row.names = FALSE, na = "")
    res_paths[[nm]] <- p
  }
  style_json <- list(
    width_mm = width_mm %||% so$width_mm,
    point_size = so$point_size,
    colors = as.list(so$colors),
    palette = so$palette_fn(8L),
    clinical = isTRUE(so$clinical)
  )
  req <- list(
    step_id = step_id,
    out_dir = file.path(run_dir, "figures"),
    results = res_paths,
    params = params,
    style = style_json,
    figure = figure,
    format = format,
    dpi = as.integer(dpi)
  )
  writeLines(jsonlite::toJSON(req, auto_unbox = TRUE, null = "null", digits = NA), file.path(td, "plot_request.json"))
  log_file <- file.path(td, "pyplot.log")
  py_bin <- if (identical(python_env, "vision")) python_vision_bin() else python_sci_bin()
  suppressWarnings(system2(
    py_bin,
    c(shQuote(py_runner_path()), "--mode", "plot", "--module-dir", shQuote(mod_dir), "--workdir", shQuote(td)),
    stdout = log_file, stderr = log_file
  ))
  resp_path <- file.path(td, "plot_response.json")
  if (!file.exists(resp_path)) {
    err <- if (file.exists(log_file)) paste(utils::tail(readLines(log_file, warn = FALSE), 6), collapse = " ") else ""
    stop("Error al generar figura Python: ", err, call. = FALSE)
  }
  resp <- jsonlite::read_json(resp_path, simplifyVector = FALSE)
  if (!isTRUE(resp$ok)) stop("Error en plot.py: ", resp$error %||% "desconocido", call. = FALSE)
  lapply(resp$figures, function(v) as.character(unlist(v)))
}

render_figures <- function(module, results, params, style, run_dir, step_id) {
  mod_dir <- module$dir %||% file.path(modules_dir(), module$id)
  if (identical(module$runtime, "python")) {
    return(render_python_figures(mod_dir, results, params, style_objects(style), run_dir, step_id,
                                 python_env = module$python_env %||% "default"))
  }
  plot_file <- file.path(mod_dir, "plot.R")
  if (!file.exists(plot_file) || !length(results)) return(list())
  env <- plot_env()
  eval(parse(file = plot_file), envir = env)
  so <- style_objects(style)
  figs <- env$plot(results, params, so)
  dir.create(file.path(run_dir, "figures"), showWarnings = FALSE)
  out <- list()
  w <- so$width_mm / 25.4
  for (name in names(figs)) {
    base <- file.path(run_dir, "figures", paste0(step_id, "__", name))
    p <- figs[[name]]$plot
    h <- w * (figs[[name]]$height_ratio %||% 0.85)
    svglite::svglite(paste0(base, ".svg"), width = w, height = h)
    suppressMessages(suppressWarnings(print(p)))
    grDevices::dev.off()
    grDevices::pdf(paste0(base, ".pdf"), width = w, height = h, useDingbats = FALSE)
    suppressMessages(suppressWarnings(print(p)))
    grDevices::dev.off()
    ragg::agg_png(paste0(base, ".png"), width = w, height = h, units = "in", res = 600)
    suppressMessages(suppressWarnings(print(p)))
    grDevices::dev.off()
    spec <- c(figs[[name]]$spec, list(style = style, colors = as.list(so$colors), width_mm = so$width_mm))
    spec$data <- file.path("results", paste0(step_id, "__", sub("^results/", "", sub("\\.parquet$", "",
                                                                                      spec$data)), ".parquet"))
    writeLines(jsonlite::toJSON(spec, auto_unbox = TRUE, pretty = TRUE), paste0(base, ".json"))
    out[[name]] <- paste0("figures/", basename(base), c(".svg", ".pdf", ".png", ".json"))
  }
  out
}

#' Vuelve a pintar una figura de un run con otro formato, resolución o ancho (Graphics center)
#'
#' @param project Carpeta del proyecto.
#' @param run_id Identificador del run.
#' @param step_id Paso que produjo la figura.
#' @param figure Nombre de la figura (p. ej. `volcano_B_vs_A`).
#' @param format `png`, `tiff`, `svg` o `pdf`.
#' @param dpi Resolución (72 a 600; solo PNG y TIFF).
#' @param width_mm Ancho en mm (40 a 400). El alto sigue la proporción del preset.
#' @param style Estilo opcional (`preset`, `palette`, `theme`); por defecto, el del run.
#' @return Ruta relativa al run del fichero creado.
#' @export
oa_render_figure <- function(project, run_id, step_id, figure, format = c("png", "tiff", "svg", "pdf"), dpi = 300,
                             width_mm = 120, style = NULL) {
  format <- match.arg(format)
  if (!grepl("^[0-9]{8}-[0-9]{6}-[0-9a-f]{6}$", run_id)) stop("Run no v\u00e1lido.", call. = FALSE)
  if (!grepl("^[A-Za-z0-9_]+$", step_id) || !grepl("^[A-Za-z0-9_.-]+$", figure)) {
    stop("Nombre de paso o figura no v\u00e1lido.", call. = FALSE)
  }
  dpi <- as.numeric(dpi)
  width_mm <- as.numeric(width_mm)
  if (dpi < 72 || dpi > 600) stop("La resoluci\u00f3n debe estar entre 72 y 600 ppp.", call. = FALSE)
  if (width_mm < 40 || width_mm > 400) stop("El ancho debe estar entre 40 y 400 mm.", call. = FALSE)
  run_dir <- file.path(project, "runs", run_id)
  man <- jsonlite::read_json(file.path(run_dir, "manifest.json"))
  st <- Filter(function(s) identical(s$id, step_id), man$steps)
  if (!length(st)) stop("El run no tiene el paso ", step_id, call. = FALSE)
  st <- st[[1]]
  results <- lapply(st$outputs, function(o) as.data.frame(nanoparquet::read_parquet(file.path(run_dir, o$file))))
  style <- resolve_style(utils::modifyList(man$style %||% list(), style %||% list()))
  style$clinical <- !identical(oa_read_project(project)$sensitivity, "internal") # regla 24: sin etiquetas de muestra
  mod <- oa_module(st$module)
  so <- style_objects(style)
  if (identical(mod$runtime, "python")) {
    emitted <- render_python_figures(mod$dir, results, st$params, so, run_dir, step_id,
                                     figure = figure, format = format, dpi = dpi, width_mm = width_mm,
                                     python_env = mod$python_env %||% "default")
    if (is.null(emitted[[figure]]) || !length(emitted[[figure]])) {
      stop("El paso no tiene la figura ", figure, call. = FALSE)
    }
    return(emitted[[figure]][1])
  }
  env <- plot_env()
  eval(parse(file = file.path(mod$dir, "plot.R")), envir = env)
  figs <- env$plot(results, st$params, so)
  if (is.null(figs[[figure]])) stop("El paso no tiene la figura ", figure, call. = FALSE)
  w <- width_mm / 25.4
  h <- w * (figs[[figure]]$height_ratio %||% 0.85)
  rel <- file.path("figures", sprintf("%s__%s_%gmm_%gdpi.%s", step_id, figure, width_mm, dpi, format))
  out <- file.path(run_dir, rel)
  dir.create(dirname(out), showWarnings = FALSE)
  switch(format,
    png = ragg::agg_png(out, width = w, height = h, units = "in", res = dpi),
    tiff = ragg::agg_tiff(out, width = w, height = h, units = "in", res = dpi, compression = "lzw"),
    svg = svglite::svglite(out, width = w, height = h),
    pdf = grDevices::pdf(out, width = w, height = h, useDingbats = FALSE)
  )
  suppressMessages(suppressWarnings(print(figs[[figure]]$plot)))
  grDevices::dev.off()
  rel
}

# Entorno de un plot.R: base + gráficos compartidos de _shared/plots.R.
plot_env <- function() {
  env <- new.env(parent = baseenv())
  shared <- file.path(modules_dir(), "_shared", "plots.R")
  if (file.exists(shared)) eval(parse(file = shared), envir = env)
  env
}
