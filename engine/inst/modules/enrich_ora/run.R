run <- function(ds, params, ctx) {
  de <- oa_de_table(ds, params$from, params$contrast)
  mp <- oa_id_map(ds, params$block)
  x <- oa_de_symbols(de, mp, params$ambiguous)
  con <- oa_kb_con(params)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  kinds <- NULL
  universe <- x$symbol
  if (!is.null(kinds)) {
    met <- oa_kb_query(con, paste0("SELECT symbol FROM entities WHERE entity_kind IN (",
                                   paste(rep("?", length(kinds)), collapse = ","), ")"), as.list(kinds))$symbol
    universe <- intersect(universe, met)
  }
  if (length(universe) < 10) stop("Menos de 10 features mapeadas en el universo: revisa el ID mapping.", call. = FALSE)
  ctx$warn(sprintf("Universo no declarado: se usa el medido y mapeado (n = %d).", length(universe)))
  ks <- oa_module_sets(con, ds, params, ctx, universe, kinds)
  x <- x[x$symbol %in% universe, , drop = FALSE]
  sig <- !is.na(x$q) & x$q < params$fdr & (is.na(x$lfc) | abs(x$lfc) >= params$lfc)
  dirs <- switch(params$direction, up = "up", down = "down", both = c("up", "down"), all = "all")
  res <- list()
  uni <- list()
  for (dname in dirs) {
    keep <- sig & switch(dname, up = x$stat > 0, down = x$stat < 0, all = TRUE)
    sel <- x$symbol[keep]
    uni[[dname]] <- data.frame(n_universe = length(universe), n_selected = length(sel), direction = dname)
    if (!length(sel)) {
      ctx$warn(sprintf("Ningún significativo (%s) con FDR < %g.", dname, params$fdr))
      next
    }
    r <- oa_ora(sel, universe, ks$sets, ks$info, params$min_size, params$max_size)
    if (!is.null(r)) res[[dname]] <- cbind(direction = dname, r)
  }
  out <- if (length(res)) do.call(rbind, res) else
    data.frame(direction = character(0), source_db = character(0), pathway_id = character(0), name = character(0),
               size = integer(0), overlap = integer(0), expected = numeric(0), ratio = numeric(0), p = numeric(0),
               q = numeric(0), members = character(0))
  rownames(out) <- NULL
  list(ds = ds, results = list(enrichment = out, universe = do.call(rbind, uni)), local_sets = ks$local)
}
