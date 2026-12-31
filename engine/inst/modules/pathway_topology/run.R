run <- function(ds, params, ctx) {
  de <- oa_de_table(ds, params$from, params$contrast)
  x <- oa_de_symbols(de, oa_id_map(ds, params$block), params$ambiguous)
  universe <- x$symbol
  sel <- x$symbol[!is.na(x$q) & x$q < params$fdr]
  if (!length(sel)) stop("Ningún significativo con FDR < ", params$fdr, call. = FALSE)
  con <- oa_kb_con(params)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  ks <- oa_kb_sets(con, unlist(params$collections))
  ora <- oa_ora(sel, universe, ks$sets, ks$info, params$min_size, params$max_size)
  if (is.null(ora)) stop("Ningún conjunto con tamaño entre min_size y max_size.", call. = FALSE)
  e <- oa_kb_edges(con, unlist(params$databases))
  impact <- vapply(ora$pathway_id, function(id) {
    members <- ks$sets[[id]]
    sub <- e[e$source %in% members & e$target %in% members, , drop = FALSE]
    g <- igraph::graph_from_data_frame(sub[c("source", "target")], directed = FALSE,
                                       vertices = data.frame(name = sort(members)))
    cen <- if (params$centrality == "betweenness") igraph::betweenness(g, normalized = TRUE) else igraph::degree(g)
    tot <- sum(cen)
    if (tot <= 0) return(0)
    sum(cen[intersect(names(cen), sel)]) / tot
  }, numeric(1))
  ora$impact <- unname(impact)
  out <- ora[c("source_db", "pathway_id", "name", "size", "overlap", "expected", "p", "q", "impact", "members")]
  rownames(out) <- NULL
  list(ds = ds, results = list(topology = out))
}
