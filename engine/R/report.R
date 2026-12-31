# Informe (HTML/DOCX con Quarto) y presentación (PPTX con officer) a partir de un run. Todo sale del manifiesto y de
# los ficheros del run: el informe no recalcula nada.

run_path <- function(project, run_id) {
  if (!grepl("^[0-9]{8}-[0-9]{6}-[0-9a-f]{6}$", run_id)) stop("Run no v\u00e1lido.", call. = FALSE)
  d <- file.path(project, "runs", run_id)
  if (!dir.exists(d)) stop("No existe el run ", run_id, call. = FALSE)
  d
}

# Texto de métodos de cada paso: módulo, versión, parámetros efectivos y citas.
step_methods <- function(st) {
  info <- tryCatch(oa_module_info(st$module), error = function(e) list(title = st$module, citations = list()))
  params <- st$params[setdiff(names(st$params), "block")]
  ptxt <- if (length(params)) {
    paste(vapply(names(params), function(k) {
      v <- unlist(params[[k]])
      sprintf("%s = %s", escape_md(k), if (length(v)) escape_md(paste(v, collapse = ", ")) else "\u2014")
    }, ""), collapse = "; ")
  } else {
    "par\u00e1metros por defecto"
  }
  list(title = info$title, text = sprintf("%s (m\u00f3dulo `%s` v%s): %s.", info$title, st$module, st$version, ptxt),
       citations = unlist(info$citations))
}

# Escapa HTML y caracteres de Markdown activos en texto que viene de los datos (nombres de feature, parámetros, avisos):
# el informe HTML no debe ejecutar nada que venga del fichero subido (regla 23).
escape_md <- function(x) {
  x <- gsub("&", "&amp;", as.character(x), fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub("`", "&#96;", x, fixed = TRUE)
  gsub("|", "\\|", x, fixed = TRUE)
}

table_markdown <- function(df, n = 15) {
  df <- utils::head(df, n)
  if (!nrow(df)) return("*(tabla vac\u00eda)*")
  fmt <- function(v) if (is.numeric(v)) formatC(v, digits = 4, format = "g") else escape_md(v)
  cells <- vapply(df, fmt, character(nrow(df)))
  if (is.null(dim(cells))) cells <- matrix(cells, nrow = 1)
  header <- paste0("| ", paste(escape_md(names(df)), collapse = " | "), " |")
  sep <- paste0("|", paste(rep("---", ncol(df)), collapse = "|"), "|")
  rows <- apply(cells, 1, function(r) paste0("| ", paste(r, collapse = " | "), " |"))
  paste(c(header, sep, rows), collapse = "\n")
}

#' Informe del run (HTML autocontenido o DOCX) con métodos autogenerados desde el manifiesto
#'
#' @param project Carpeta del proyecto.
#' @param run_id Run.
#' @param format `html` o `docx`.
#' @return Ruta relativa al run del informe.
#' @export
oa_report <- function(project, run_id, format = c("html", "docx")) {
  format <- match.arg(format)
  rd <- run_path(project, run_id)
  man <- jsonlite::read_json(file.path(rd, "manifest.json"))
  proj <- oa_read_project(project)
  dir.create(file.path(rd, "report"), showWarnings = FALSE)
  md <- c(
    "---", sprintf("title: \"Omics Analyst \u00b7 informe del run %s\"", run_id), "lang: es",
    if (format == "html") c("format:", "  html:", "    embed-resources: true", "    toc: true") else
      c("format:", "  docx:", "    toc: true"),
    "---", "",
    "## Proyecto", "",
    sprintf("- Organismo: %s \u00b7 sensibilidad: %s", proj$organism, proj$sensitivity),
    sprintf("- Bloques: %s", paste(vapply(names(proj$blocks), function(b) {
      sprintf("%s (%s, %d features \u00d7 %d muestras)", b, proj$blocks[[b]]$layer, proj$blocks[[b]]$n_features,
              proj$blocks[[b]]$n_samples)
    }, ""), collapse = "; ")),
    sprintf("- Run: %s \u00b7 %s \u00b7 %s", run_id, man$created,
            if (isTRUE(man$confirmatory)) "**confirmatorio** (receta congelada)" else "exploratorio"),
    if (!is.null(man$motivo)) sprintf("- Motivo de la desviaci\u00f3n: %s", man$motivo),
    "", "## M\u00e9todos", ""
  )
  cites <- character(0)
  for (st in man$steps) {
    m <- step_methods(st)
    md <- c(md, paste0("- ", m$text))
    cites <- c(cites, m$citations)
  }
  pk <- man$packages
  md <- c(md, "", sprintf("An\u00e1lisis ejecutado con Omics Analyst %s sobre R %s (%s). Semilla global %s.",
                          man$omics_analyst, pk$R,
                          paste(sprintf("%s %s", names(pk)[-1], unlist(pk[-1])), collapse = ", "), man$seed),
          "", "## Resultados", "")
  for (st in man$steps) {
    m <- step_methods(st)
    figs <- unlist(st$figures)
    outs <- st$outputs
    if (!length(figs) && !length(outs)) next
    md <- c(md, sprintf("### %s", m$title), "")
    if (length(unlist(st$warnings))) md <- c(md, paste0("> \u26a0 ", escape_md(unlist(st$warnings))), "")
    for (f in figs[grepl("\\.png$", figs)]) md <- c(md, sprintf("![](../%s){width=85%%}", f), "")
    for (o in names(outs)) {
      df <- as.data.frame(nanoparquet::read_parquet(file.path(rd, outs[[o]]$file)))
      if (nrow(df) > 0 && ncol(df) <= 12) md <- c(md, sprintf("**%s** (primeras filas de %d)", o, nrow(df)), "",
                                                   table_markdown(df), "")
    }
  }
  if (length(cites)) md <- c(md, "## Referencias", "", paste0("- ", unique(cites)))
  md <- c(md, "", "## Reproducibilidad", "",
          "El script `commands.R` del run reproduce todas las tablas sin Omics Analyst; `recipe.yaml` y",
          "`manifest.json` recogen la receta, las versiones, los hashes y las semillas.")
  qmd <- file.path(rd, "report", "report.qmd")
  writeLines(md, qmd)
  quarto <- Sys.which("quarto")
  if (!nzchar(quarto)) stop("No encuentro Quarto para generar el informe.", call. = FALSE)
  out <- system2(quarto, c("render", shQuote(qmd), "--to", format, "--quiet"), stdout = TRUE, stderr = TRUE)
  target <- file.path(rd, "report", paste0("report.", format))
  if (!file.exists(target)) {
    stop("Quarto no gener\u00f3 el informe: ", paste(utils::tail(out, 5), collapse = " "), call. = FALSE)
  }
  file.path("report", basename(target))
}

#' Presentación PPTX del run: portada, proceso, una diapositiva por figura y R command history
#'
#' @param project Carpeta del proyecto.
#' @param run_id Run.
#' @param figures Figuras a incluir (nombres de fichero PNG de `figures/`); `NULL` = todas.
#' @return Ruta relativa al run de la presentación.
#' @export
oa_export_pptx <- function(project, run_id, figures = NULL) {
  rd <- run_path(project, run_id)
  man <- jsonlite::read_json(file.path(rd, "manifest.json"))
  pptx <- officer::read_pptx()
  lay <- "Title and Content"
  pptx <- officer::add_slide(pptx, layout = "Title Slide", master = "Office Theme")
  pptx <- officer::ph_with(pptx, sprintf("Omics Analyst \u00b7 %s", basename(project)),
                           location = officer::ph_location_type("ctrTitle"))
  pptx <- officer::ph_with(pptx, sprintf("Run %s \u00b7 %s", run_id, substr(man$created, 1, 10)),
                           location = officer::ph_location_type("subTitle"))
  steps_txt <- vapply(man$steps, function(st) step_methods(st)$text, "")
  pptx <- officer::add_slide(pptx, layout = lay, master = "Office Theme")
  pptx <- officer::ph_with(pptx, "Processing and analyses", location = officer::ph_location_type("title"))
  pptx <- officer::ph_with(pptx, officer::block_list(.list = lapply(steps_txt, function(t) {
    officer::fpar(officer::ftext(t, officer::fp_text(font.size = 11)))
  })), location = officer::ph_location_type("body"))
  all_png <- unlist(lapply(man$steps, function(st) unlist(st$figures)))
  all_png <- basename(all_png[grepl("\\.png$", all_png)])
  use <- if (is.null(figures)) all_png else intersect(unlist(figures), all_png)
  for (f in use) {
    pptx <- officer::add_slide(pptx, layout = "Title Only", master = "Office Theme")
    pptx <- officer::ph_with(pptx, sub("\\.png$", "", sub("^[^_]+__", "", f)),
                             location = officer::ph_location_type("title"))
    pptx <- officer::ph_with(pptx, officer::external_img(file.path(rd, "figures", f)),
                             location = officer::ph_location(left = 1.2, top = 1.5, width = 7.6, height = 5.4))
  }
  cmd <- readLines(file.path(rd, "commands.R"), warn = FALSE)
  steps_cmd <- grep("^# --- paso", cmd, value = TRUE)
  pptx <- officer::add_slide(pptx, layout = lay, master = "Office Theme")
  pptx <- officer::ph_with(pptx, "R command history", location = officer::ph_location_type("title"))
  pptx <- officer::ph_with(pptx, officer::block_list(.list = lapply(c(
    "Rscript commands.R reproduce todas las tablas del run sin Omics Analyst.", steps_cmd
  ), function(t) officer::fpar(officer::ftext(t, officer::fp_text(font.size = 11, font.family = "Courier New"))))),
  location = officer::ph_location_type("body"))
  dir.create(file.path(rd, "report"), showWarnings = FALSE)
  out <- file.path(rd, "report", "presentation.pptx")
  print(pptx, target = out)
  file.path("report", "presentation.pptx")
}
