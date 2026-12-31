run <- function(ds, params, ctx) {
  b <- oa_get_block(ds, params$block)
  species <- if (params$species == "auto") ds$organism %||% "human" else params$species
  if (!species %in% c("human", "mouse", "rat", "pig")) stop("Especie no admitida: ", species, call. = FALSE)
  con <- oa_kb_con(params)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  ent <- oa_kb_query(con, "SELECT symbol, uniprot_id, hmdb_id, kegg_id, chebi_id, lipidmaps_id FROM entities")
  ali <- oa_kb_query(con, "SELECT alias, symbol FROM entity_aliases")
  ids <- rownames(b$assay)
  fm <- b$features
  fm <- fm[match(ids, fm$feature_id), , drop = FALSE]
  # símbolo del gen: columna gene_symbol o GN= de la descripción (UniProt/PD)
  sym <- if (!is.null(fm$gene_symbol)) toupper(trimws(as.character(fm$gene_symbol))) else rep(NA_character_, length(ids))
  if (!is.null(fm$description)) {
    gn <- toupper(sub("^.*\\bGN=([^ ]+).*$", "\\1", as.character(fm$description)))
    gn[!grepl("\\bGN=", as.character(fm$description))] <- NA
    sym[is.na(sym) | !nzchar(sym)] <- gn[is.na(sym) | !nzchar(sym)]
  }
  up <- function(x) toupper(trimws(x))
  lut <- function(keys, values) {
    keys <- up(keys)
    ok <- !is.na(keys) & nzchar(keys)
    split(values[ok], keys[ok])
  }
  by_symbol <- lut(ent$symbol, ent$symbol)
  by_alias <- lut(ali$alias, ali$symbol)
  by_xref <- list()
  for (col in c("uniprot_id", "hmdb_id", "kegg_id", "chebi_id", "lipidmaps_id")) {
    by_xref <- c(by_xref, lut(ent[[col]], ent$symbol))
  }
  orth <- if (species != "human") {
    o <- oa_kb_query(con, "SELECT source_id, human_symbol FROM orthologs WHERE species = ?", list(species))
    lut(o$source_id, o$human_symbol)
  } else {
    list()
  }
  orgdb <- NULL
  if (params$use_orgdb && species %in% c("human", "mouse")) {
    pkg <- if (species == "human") "org.Hs.eg.db" else "org.Mm.eg.db"
    if (requireNamespace(pkg, quietly = TRUE)) orgdb <- getExportedValue(pkg, pkg)
  }
  orgdb_symbol <- function(keys, keytype) {
    if (is.null(orgdb) || !length(keys)) return(list())
    r <- suppressMessages(AnnotationDbi::select(orgdb, keys = unique(keys), columns = "SYMBOL", keytype = keytype))
    r <- r[!is.na(r$SYMBOL), , drop = FALSE]
    split(up(r$SYMBOL), r[[keytype]])
  }
  # candidatos de cada feature: grupos de proteínas «A;B» se separan
  parts <- strsplit(sub("-[0-9]+$", "", ids), "[;,]")
  parts <- lapply(parts, function(p) unique(sub("-[0-9]+$", "", trimws(p))))
  ens_keys <- unique(grep("^ENS[A-Z]*G[0-9]+", sub("\\..*$", "", unlist(parts)), value = TRUE))
  uni_keys <- unique(grep("^[OPQ][0-9][A-Z0-9]{3}[0-9]$|^[A-NR-Z][0-9]([A-Z][A-Z0-9]{2}[0-9]){1,2}$",
                          unlist(parts), value = TRUE))
  ens_map <- if (species == "human") orgdb_symbol(ens_keys, "ENSEMBL") else list()
  uni_map <- if (species == "mouse") orgdb_symbol(uni_keys, "UNIPROT") else list()
  in_kb <- function(s) s[s %in% names(by_symbol)]
  map_human <- function(q) {
    k <- up(q)
    if (!is.null(by_xref[[k]])) return(list(s = unique(by_xref[[k]]), m = "xref"))
    if (!is.null(by_symbol[[k]])) return(list(s = k, m = "symbol"))
    if (!is.null(by_alias[[k]])) return(list(s = unique(by_alias[[k]]), m = "alias"))
    e <- sub("\\..*$", "", k)
    if (!is.null(ens_map[[e]])) {
      s <- in_kb(ens_map[[e]])
      if (length(s)) return(list(s = s, m = "orgdb"))
    }
    NULL
  }
  map_other <- function(q, from_symbol) {
    k <- up(q)
    e <- sub("\\..*$", "", k)
    if (!is.null(orth[[k]])) return(list(s = unique(orth[[k]]), m = "hcop"))
    if (!is.null(orth[[e]])) return(list(s = unique(orth[[e]]), m = "hcop"))
    if (from_symbol && !is.null(by_symbol[[k]])) return(list(s = k, m = "hcop_same_symbol"))
    if (!is.null(uni_map[[k]])) {
      for (ms in uni_map[[k]]) {
        r <- map_other(ms, TRUE)
        if (!is.null(r)) return(list(s = r$s, m = paste0("orgdb+", r$m)))
      }
    }
    NULL
  }
  rows <- vector("list", length(ids))
  for (i in seq_along(ids)) {
    queries <- unique(c(parts[[i]], if (!is.na(sym[i]) && nzchar(sym[i])) strsplit(sym[i], "[;,]")[[1]]))
    hits <- list()
    for (q in queries) {
      r <- if (species == "human") map_human(q) else map_other(q, from_symbol = q %in% sym[i] || !q %in% uni_keys)
      if (!is.null(r)) hits[[length(hits) + 1L]] <- data.frame(query = q, symbol = r$s, method = r$m)
    }
    rows[[i]] <- if (length(hits)) {
      h <- do.call(rbind, hits)
      h <- h[!duplicated(h$symbol), , drop = FALSE]
      cbind(feature_id = ids[i], h)
    } else {
      data.frame(feature_id = ids[i], query = queries[1], symbol = NA_character_, method = NA_character_)
    }
  }
  mp <- do.call(rbind, rows)
  mp$n_targets <- as.integer(stats::ave(!is.na(mp$symbol), mp$feature_id, FUN = sum))
  ns <- table(unique(mp[!is.na(mp$symbol), c("feature_id", "symbol")])$symbol)
  mp$n_sources <- as.integer(ifelse(is.na(mp$symbol), 0L, ns[mp$symbol]))
  mp$status <- ifelse(is.na(mp$symbol), "unmapped", ifelse(mp$n_targets > 1 | mp$n_sources > 1, "ambiguous", "mapped"))
  rownames(mp) <- NULL
  mp <- mp[c("feature_id", "query", "symbol", "method", "status", "n_targets", "n_sources")]
  nf <- length(ids)
  n_amb <- length(unique(mp$feature_id[mp$status == "ambiguous"]))
  n_un <- length(unique(mp$feature_id[mp$status == "unmapped"]))
  if (n_un / nf > 0.3) ctx$warn(sprintf("%d de %d features (%.0f %%) sin mapear a la KB.", n_un, nf, 100 * n_un / nf))
  if (n_amb) ctx$warn(sprintf("%d features ambiguas (varios destinos o varios orígenes): se marcan, no se colapsan.", n_amb))
  if (species != "human") ctx$warn(sprintf("Especie %s: símbolos humanos vía ortología HCOP de la KB.", species))
  b$id_map <- mp
  b$id_species <- species
  ds$blocks[[params$block]] <- b
  list(ds = ds, results = list(id_mapping = mp))
}
