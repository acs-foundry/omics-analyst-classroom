# ------------------------------------------------------------------ redes (T27)

# Aristas de la KB entre símbolos (no dirigidas, sin duplicados ni bucles), de las bases indicadas.
oa_kb_edges <- function(con, databases) {
  ph <- paste(rep("?", length(databases)), collapse = ",")
  e <- oa_kb_query(con, paste0("SELECT source, target, sign, source_db, confidence FROM edges WHERE source_db IN (",
                               ph, ")"), as.list(databases))
  e <- e[e$source != e$target, , drop = FALSE]
  a <- pmin(e$source, e$target)
  b <- pmax(e$source, e$target)
  e$source <- a
  e$target <- b
  e <- e[order(e$source, e$target, -e$confidence, e$source_db), , drop = FALSE]
  e[!duplicated(e[c("source", "target")]), , drop = FALSE]
}

