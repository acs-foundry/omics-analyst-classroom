# ------------------------------------------------------------------ KB de PathCraft (solo lectura; T24)

# Conexión de solo lectura a la KB que el ejecutor inyecta en params$kb (ruta y huella).
oa_kb_con <- function(params) {
  if (is.null(params$kb$sha256)) stop("Este módulo necesita classroom_kb.sqlite.", call. = FALSE)
  env_kb <- trimws(Sys.getenv("OA_CLASSROOM_KB", ""))
  path <- if (nzchar(env_kb)) env_kb else as.character(getOption("oac.classroom_kb", ""))
  if (!nzchar(path) || !file.exists(path)) {
    stop("No encuentro classroom_kb.sqlite.", call. = FALSE)
  }
  # la ruta no está en los parámetros (la semilla no depende de ella): se comprueba que es la misma KB
  if (!identical(digest::digest(file = path, algo = "sha256"), params$kb$sha256)) {
    stop("La KB de PathCraft no es la de este paso (huella distinta): vuelve a ejecutar la receta.", call. = FALSE)
  }
  DBI::dbConnect(RSQLite::SQLite(), path, flags = RSQLite::SQLITE_RO)
}

oa_kb_query <- function(con, sql, params = NULL) {
  if (is.null(params)) DBI::dbGetQuery(con, sql) else DBI::dbGetQuery(con, sql, params = params)
}

# Mapeo de identificadores guardado por id_mapping para un bloque (una fila por par feature -> símbolo).
oa_id_map <- function(ds, block) {
  mp <- ds$blocks[[block]]$id_map
  if (is.null(mp)) stop("Falta el mapeo de identificadores: añade antes el paso ID mapping (id_mapping).", call. = FALSE)
  mp
}

# Pares feature -> símbolo según la política de ambigüedad (regla 20): drop (por defecto), keep_first o expand.
oa_mapped_pairs <- function(mp, ambiguous = "drop") {
  ok <- mp[!is.na(mp$symbol), c("feature_id", "symbol", "status"), drop = FALSE]
  if (ambiguous == "drop") ok <- ok[ok$status == "mapped", , drop = FALSE]
  if (ambiguous == "keep_first") {
    ok <- ok[order(ok$feature_id, ok$symbol), , drop = FALSE]
    ok <- ok[!duplicated(ok$feature_id) & !duplicated(ok$symbol), , drop = FALSE]
  }
  ok[c("feature_id", "symbol")]
}

# ------------------------------------------------------------------ enriquecimiento (T25)

# Tabla de diferencial que dejó un paso anterior (núcleo: ds$stats), normalizada a feature_id, contrast, lfc, stat, p, q.
oa_de_table <- function(ds, from = "", contrast = "") {
  st <- ds$stats
  if (!length(st)) stop("No hay ningún análisis diferencial antes de este paso.", call. = FALSE)
  if (!nzchar(from)) from <- names(st)[length(st)]
  if (is.null(st[[from]])) {
    stop("El paso '", from, "' no dejó una tabla de diferencial. Hay: ", paste(names(st), collapse = ", "), call. = FALSE)
  }
  df <- st[[from]][[1]]
  pick <- function(cands) {
    c <- intersect(cands, names(df))
    if (length(c)) df[[c[1]]] else rep(NA_real_, nrow(df))
  }
  out <- data.frame(feature_id = df$feature_id,
                    contrast = if ("contrast" %in% names(df)) as.character(df$contrast) else "",
                    lfc = pick(c("logFC", "log2fc")), stat = pick(c("t", "stat", "statistic")),
                    p = pick(c("P.Value", "p.value", "pvalue")), q = pick(c("adj.P.Val", "FDR", "fdr")),
                    stringsAsFactors = FALSE)
  cons <- unique(out$contrast)
  if (!nzchar(contrast)) contrast <- cons[1]
  if (!contrast %in% cons) stop("No existe el contraste '", contrast, "'. Hay: ", paste(cons, collapse = ", "), call. = FALSE)
  out <- out[out$contrast == contrast, , drop = FALSE]
  if (all(is.na(out$stat))) out$stat <- sign(out$lfc) * -log10(out$p)
  attr(out, "from") <- from
  attr(out, "contrast") <- contrast
  out
}

# Conjuntos de la KB: lista nombrada pathway_id -> símbolos, con nombre y colección.
oa_kb_sets <- function(con, collections, kinds = NULL) {
  ph <- paste(rep("?", length(collections)), collapse = ",")
  sql <- paste0("SELECT p.pathway_id, p.name, p.source_db, m.symbol FROM pathways p JOIN pathway_members m ",
                "ON p.pathway_id = m.pathway_id WHERE p.source_db IN (", ph, ")")
  if (!is.null(kinds)) {
    sql <- paste0(sql, " AND m.symbol IN (SELECT symbol FROM entities WHERE entity_kind IN (",
                  paste(rep("?", length(kinds)), collapse = ","), "))")
  }
  r <- oa_kb_query(con, sql, as.list(c(collections, kinds)))
  if (!nrow(r)) stop("La KB no tiene conjuntos en: ", paste(collections, collapse = ", "), call. = FALSE)
  r <- r[order(r$pathway_id, r$symbol), , drop = FALSE]
  list(sets = split(r$symbol, r$pathway_id),
       info = unique(r[c("pathway_id", "name", "source_db")]))
}

# ------------------------------------------------------------------ conjuntos locales (T55, M9-11 y M9-17)

# Lee un .gmt (nombre, descripción, símbolos separados por tabulador) o un .json {nombre: [símbolos]}. Misma forma de
# salida que oa_kb_sets(): `sets` (nombre -> símbolos HGNC en mayúsculas, sin repetidos) e `info` con source_db LOCAL.
# Un nombre repetido dentro del fichero es un error que lo nombra.
oa_sets_from_file <- function(path) {
  ext <- tolower(tools::file_ext(path))
  nm <- basename(path)
  raw <- if (identical(ext, "gmt")) {
    ln <- trimws(readLines(path, warn = FALSE), which = "right")
    ln <- ln[nzchar(ln) & !startsWith(ln, "#")]
    f <- strsplit(ln, "\t", fixed = FALSE)
    stats::setNames(lapply(f, function(x) if (length(x) > 2L) x[-(1:2)] else character(0)),
                    vapply(f, function(x) trimws(x[1]), ""))
  } else if (identical(ext, "json")) {
    j <- jsonlite::fromJSON(path, simplifyVector = FALSE)
    if (!is.list(j) || (length(j) && is.null(names(j)))) {
      stop("El JSON de conjuntos debe ser un objeto {nombre: [símbolos]}: ", nm, call. = FALSE)
    }
    stats::setNames(lapply(j, function(x) as.character(unlist(x))), trimws(names(j)))
  } else {
    stop("gene_sets_file debe ser un fichero .gmt o .json: ", nm, call. = FALSE)
  }
  if (!length(raw)) stop("El fichero de conjuntos no tiene ningún conjunto: ", nm, call. = FALSE)
  ids <- names(raw)
  if (any(is.na(ids) | !nzchar(ids))) stop("El fichero de conjuntos tiene un conjunto sin nombre: ", nm, call. = FALSE)
  dup <- unique(ids[duplicated(ids)])
  if (length(dup)) {
    stop("Nombre de conjunto repetido en ", nm, ": ", paste(dup, collapse = ", "), call. = FALSE)
  }
  sets <- lapply(raw, function(x) sort(unique(toupper(trimws(x[!is.na(x) & nzchar(trimws(x))])))))
  sets <- sets[order(names(sets))]
  list(sets = sets, info = data.frame(pathway_id = names(sets), name = names(sets), source_db = "LOCAL",
                                      stringsAsFactors = FALSE))
}

# Conjuntos de un paso: los de las colecciones de la KB (como oa_kb_sets) más los del `gene_sets_file` de
# <proyecto>/inputs/, si lo hay. `universe` son los símbolos medidos: un conjunto local sin ninguno se descarta con
# aviso. Un nombre local que ya está en la KB es un error. Devuelve `sets`, `info` y `local` (file, sha256, n_sets) o
# NULL sin fichero. Con collections vacío y fichero, solo entran los locales.
oa_module_sets <- function(con, ds, params, ctx, universe, kinds = NULL) {
  gf <- params$gene_sets_file
  colls <- unlist(params$collections)
  if (is.null(gf) || !nzchar(trimws(gf))) {
    ks <- oa_kb_sets(con, colls, kinds)
    return(list(sets = ks$sets, info = ks$info, local = NULL))
  }
  gf <- trimws(gf)
  if (basename(gf) != gf || gf %in% c(".", "..")) {
    stop("gene_sets_file es un nombre de fichero dentro de inputs/ del proyecto: ", gf, call. = FALSE)
  }
  path <- file.path(ds$project_dir %||% "", "inputs", gf)
  if (!file.exists(path)) stop("No encuentro gene_sets_file en inputs/ del proyecto: ", gf, call. = FALSE)
  sha <- digest::digest(file = path, algo = "sha256")
  if (!is.null(params$gene_sets_sha256) && !identical(params$gene_sets_sha256, sha)) {
    stop("gene_sets_file cambió durante el run (huella distinta): vuelve a ejecutar la receta.", call. = FALSE)
  }
  ls <- oa_sets_from_file(path)
  ks <- if (length(colls)) oa_kb_sets(con, colls, kinds) else
    list(sets = list(), info = data.frame(pathway_id = character(0), name = character(0), source_db = character(0),
                                          stringsAsFactors = FALSE))
  clash <- intersect(ls$info$pathway_id, ks$info$pathway_id)
  if (length(clash)) {
    stop("Nombre de conjunto repetido entre la KB y ", gf, ": ", paste(clash, collapse = ", "), call. = FALSE)
  }
  empty <- names(ls$sets)[!vapply(ls$sets, function(s) any(s %in% universe), NA)]
  if (length(empty)) {
    ctx$warn(sprintf("Conjuntos locales sin ningún símbolo medido, descartados: %s.", paste(empty, collapse = ", ")))
    ls$sets <- ls$sets[setdiff(names(ls$sets), empty)]
    ls$info <- ls$info[!ls$info$pathway_id %in% empty, , drop = FALSE]
  }
  list(sets = c(ks$sets, ls$sets), info = rbind(ks$info, ls$info),
       local = list(file = gf, sha256 = sha, n_sets = length(ls$sets) + length(empty)))
}

# Símbolos del diferencial según el mapeo (política de ambigüedad); un símbolo con varias features se queda con la de
# |estadístico| mayor.
oa_de_symbols <- function(de, mp, ambiguous) {
  pr <- oa_mapped_pairs(mp, ambiguous)
  x <- merge(de, pr, by = "feature_id")
  x <- x[order(x$symbol, -abs(x$stat), x$feature_id), , drop = FALSE]
  x[!duplicated(x$symbol), , drop = FALSE]
}

# ORA hipergeométrica por colección; universo = símbolos medidos y mapeados.
oa_ora <- function(sel, universe, sets, info, min_size, max_size) {
  N <- length(universe)
  n <- length(sel)
  rows <- lapply(names(sets), function(id) {
    s <- intersect(sets[[id]], universe)
    K <- length(s)
    if (K < min_size || K > max_size) return(NULL)
    hit <- sort(intersect(s, sel))
    k <- length(hit)
    data.frame(pathway_id = id, size = K, overlap = k, expected = n * K / N,
               p = stats::phyper(k - 1, K, N - K, n, lower.tail = FALSE), members = paste(hit, collapse = ";"),
               stringsAsFactors = FALSE)
  })
  res <- do.call(rbind, rows)
  if (is.null(res)) return(NULL)
  res <- merge(info, res, by = "pathway_id")
  res$ratio <- ifelse(res$expected > 0, res$overlap / res$expected, NA_real_)
  res$q <- stats::ave(res$p, res$source_db, FUN = function(p) stats::p.adjust(p, "BH"))
  res[order(res$p, res$pathway_id), c("source_db", "pathway_id", "name", "size", "overlap", "expected", "ratio", "p",
                                      "q", "members")]
}

