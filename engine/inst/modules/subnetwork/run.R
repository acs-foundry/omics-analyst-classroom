run <- function(ds, params, ctx) {
  de <- oa_de_table(ds, params$from, params$contrast)
  x <- oa_de_symbols(de, oa_id_map(ds, params$block), params$ambiguous)
  sig <- !is.na(x$q) & x$q < params$fdr & (is.na(x$lfc) | abs(x$lfc) >= params$lfc)
  seeds <- sort(x$symbol[sig])
  if (length(seeds) < 2) stop("Menos de 2 significativos mapeados: no hay subred.", call. = FALSE)
  con <- oa_kb_con(params)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  e <- oa_kb_edges(con, unlist(params$databases))
  core <- e[e$source %in% seeds & e$target %in% seeds, , drop = FALSE]
  nodes <- seeds
  if (params$neighbors == "connectors") {
    touch <- e[xor(e$source %in% seeds, e$target %in% seeds), , drop = FALSE]
    other <- ifelse(touch$source %in% seeds, touch$target, touch$source)
    n_links <- table(other)
    conn <- sort(names(n_links)[n_links >= 2])
    nodes <- sort(union(seeds, conn))
    core <- e[e$source %in% nodes & e$target %in% nodes, , drop = FALSE]
  }
  g <- igraph::graph_from_data_frame(core[c("source", "target")], directed = FALSE,
                                     vertices = data.frame(name = nodes))
  if (params$drop_isolated) g <- igraph::delete_vertices(g, igraph::V(g)[igraph::degree(g) == 0])
  if (igraph::vcount(g) == 0) stop("Ninguna interacción entre los significativos en esas bases.", call. = FALSE)
  if (igraph::vcount(g) > params$max_nodes) {
    deg <- igraph::degree(g)
    keep <- names(sort(-deg))[seq_len(params$max_nodes)]
    ctx$warn(sprintf("La subred tenía %d nodos; se conservan los %d de mayor grado.", igraph::vcount(g), params$max_nodes))
    g <- igraph::induced_subgraph(g, keep)
  }
  vn <- sort(igraph::V(g)$name)
  g <- igraph::permute(g, match(igraph::V(g)$name, vn))
  lay <- igraph::layout_with_fr(g, niter = 1000)
  comp <- igraph::components(g)$membership
  m <- match(vn, x$symbol)
  out_nodes <- data.frame(symbol = vn, feature_id = x$feature_id[m], logFC = x$lfc[m], q = x$q[m],
                          seed = vn %in% seeds, degree = as.integer(igraph::degree(g)),
                          betweenness = as.numeric(igraph::betweenness(g, normalized = TRUE)),
                          component = as.integer(comp), x = lay[, 1], y = lay[, 2], stringsAsFactors = FALSE)
  out_edges <- core[core$source %in% vn & core$target %in% vn, c("source", "target", "sign", "source_db", "confidence")]
  rownames(out_edges) <- NULL
  list(ds = ds, results = list(nodes = out_nodes, edges = out_edges))
}
