# Functional Interpretation Modules (MetaboAnalyst orange modules):
# 1. Enrichment Analysis (ORA Fisher/Hypergeometric + threshold-free QEA/Wilcoxon directional NES)
# 2. Pathway Analysis (Enrichment -log10(p) vs Topology Pathway Impact Bubble Plot via igraph centrality)
# 3. Network Analysis (Debiased Feature Correlation Network + Feature-Pathway Bipartite Network,
#    with interactive visNetwork rendering, static ggplot2 export & standard differential TSV export
#    compatible with causal pathway tools such as PathCraft, IPA, Cytoscape, and STRING)

.norm_id <- function(x, synonyms = NULL) {
  k <- tolower(trimws(as.character(x)))
  k <- gsub("[^a-z0-9]+", "_", k)
  k <- gsub("^_+|_+$", "", k)
  if (!is.null(synonyms) && length(synonyms)) {
    hit <- k %in% names(synonyms)
    if (any(hit)) k[hit] <- unname(unlist(synonyms[k[hit]]))
  }
  k
}

load_pathway_kb <- function(kb_path = "data/pathway_kb.json", domain = c("auto", "metabolomics", "proteomics", "all")) {
  domain <- match.arg(domain)
  if (!file.exists(kb_path) && file.exists(file.path("..", kb_path))) {
    kb_path <- file.path("..", kb_path)
  }
  if (!file.exists(kb_path)) stop("Built-in pathway knowledge base not found: ", kb_path)
  raw <- jsonlite::fromJSON(kb_path, simplifyVector = FALSE)
  syns <- raw$synonyms %||% list()
  pws <- raw$pathways
  if (domain %in% c("metabolomics", "proteomics")) {
    pws <- Filter(function(p) identical(p$domain, domain), pws)
  }
  list(pathways = pws, synonyms = syns, version = raw$version %||% "1.1.0")
}

# Parse custom user-uploaded GMT or 2-column CSV/TSV pathway library (Pathway, Feature)
parse_custom_pathway_file <- function(path, filename = basename(path)) {
  ext <- tolower(tools::file_ext(filename))
  pws <- list()
  if (ext == "gmt") {
    lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
    lines <- lines[nzchar(trimws(lines))]
    for (i in seq_along(lines)) {
      parts <- strsplit(lines[i], "\t", fixed = TRUE)[[1]]
      if (length(parts) >= 3) {
        mems <- unique(trimws(parts[-(1:2)]))
        mems <- mems[nzchar(mems)]
        if (length(mems) >= 2) {
          pws[[length(pws) + 1L]] <- list(
            id = sprintf("USR%03d", i),
            name = trimws(parts[1]),
            domain = "custom",
            category = trimws(parts[2]),
            members = as.list(mems),
            edges = list()
          )
        }
      }
    }
  } else {
    tbl <- read_tabular_file(path, filename = filename)$raw
    if (ncol(tbl) < 2) stop("Custom pathway file must be GMT or a 2-column CSV/TSV (Pathway, Feature).")
    grp <- split(trimws(as.character(tbl[[2]])), trimws(as.character(tbl[[1]])))
    idx <- 0L
    for (nm in names(grp)) {
      mems <- unique(grp[[nm]][nzchar(grp[[nm]])])
      if (length(mems) >= 2) {
        idx <- idx + 1L
        pws[[idx]] <- list(
          id = sprintf("USR%03d", idx),
          name = nm,
          domain = "custom",
          category = "Custom Library",
          members = as.list(mems),
          edges = list()
        )
      }
    }
  }
  if (!length(pws)) stop("No valid pathways (>= 2 features) were found in the uploaded library.")
  list(pathways = pws, synonyms = list(), version = "custom")
}

.select_kb_for_features <- function(features, kb = NULL, domain = "auto") {
  if (!is.null(kb)) return(kb)
  full <- load_pathway_kb(domain = if (domain == "auto") "all" else domain)
  if (domain != "auto") return(full)
  f_norm <- .norm_id(features, full$synonyms)
  m_hits <- sum(vapply(Filter(function(p) p$domain == "metabolomics", full$pathways), function(p) {
    sum(.norm_id(unlist(p$members), full$synonyms) %in% f_norm)
  }, integer(1)))
  p_hits <- sum(vapply(Filter(function(p) p$domain == "proteomics", full$pathways), function(p) {
    sum(.norm_id(unlist(p$members), full$synonyms) %in% f_norm)
  }, integer(1)))
  chosen <- if (p_hits > m_hits) "proteomics" else if (m_hits > 0) "metabolomics" else "all"
  load_pathway_kb(domain = chosen)
}

# ---------------------------------------------------------------------------
# 1. ENRICHMENT ANALYSIS (ORA Hypergeometric + Threshold-free QEA)
# ---------------------------------------------------------------------------
run_enrichment_analysis <- function(
  volcano_table,
  mode = c("ora", "qea"),
  domain = "auto",
  custom_kb = NULL,
  p_cutoff = 0.05,
  fc_cutoff = 1.2,
  use_fdr_for_ora = FALSE
) {
  mode <- match.arg(mode)
  if (is.null(volcano_table) || !nrow(volcano_table)) {
    stop("Run Univariate / Volcano analysis first to supply feature statistics for enrichment.")
  }

  kb <- .select_kb_for_features(volcano_table$Feature, kb = custom_kb, domain = domain)
  syns <- kb$synonyms
  vt <- volcano_table
  vt$.key <- .norm_id(vt$Feature, syns)

  p_col <- if (isTRUE(use_fdr_for_ora)) vt$FDR else vt$p.value
  sig_mask <- !is.na(p_col) & p_col <= p_cutoff & is.finite(vt$log2FC) & abs(vt$log2FC) >= log2(max(fc_cutoff, 1.0))
  sig_keys <- unique(vt$.key[sig_mask])
  all_keys <- unique(vt$.key)

  # Universe for ORA = union of measured features and KB pathway members
  kb_universe <- unique(unlist(lapply(kb$pathways, function(p) .norm_id(unlist(p$members), syns))))
  bg_keys <- unique(c(all_keys, kb_universe))
  N_bg <- length(bg_keys)
  n_sig <- length(sig_keys)

  rows <- lapply(kb$pathways, function(pw) {
    mem_raw <- unlist(pw$members)
    mem_keys <- unique(.norm_id(mem_raw, syns))
    M_pw <- length(mem_keys)
    mapped_idx <- which(vt$.key %in% mem_keys)
    n_mapped <- length(unique(vt$.key[mapped_idx]))

    if (mode == "ora") {
      hit_keys <- intersect(mem_keys, sig_keys)
      k_hits <- length(hit_keys)
      expected <- if (N_bg > 0) (M_pw * n_sig) / N_bg else 0
      enrich_ratio <- if (expected > 0) k_hits / expected else 0
      pval <- if (k_hits > 0 && n_sig > 0) {
        stats::phyper(q = k_hits - 1L, m = M_pw, n = max(0L, N_bg - M_pw), k = n_sig, lower.tail = FALSE)
      } else {
        1.0
      }
      hit_names <- vt$Feature[vt$.key %in% hit_keys]
      mean_lfc <- if (length(hit_names)) mean(vt$log2FC[vt$.key %in% hit_keys], na.rm = TRUE) else 0
      data.frame(
        PathwayID = pw$id,
        Pathway = pw$name,
        Category = pw$category,
        Total = M_pw,
        Mapped = n_mapped,
        Hits = k_hits,
        Expected = round(expected, 2),
        EnrichmentRatio = round(enrich_ratio, 2),
        MeanLog2FC = round(mean_lfc, 3),
        p.value = pval,
        MatchedFeatures = paste(unique(hit_names), collapse = ", "),
        check.names = FALSE
      )
    } else {
      # QEA (Quantitative Enrichment Analysis): threshold-free Wilcoxon rank test on |Statistic| + signed mean log2FC
      stat_vec <- abs(vt$Statistic)
      stat_vec[!is.finite(stat_vec)] <- abs(vt$log2FC[!is.finite(stat_vec)])
      in_pw <- vt$.key %in% mem_keys
      if (sum(in_pw) >= 2 && sum(!in_pw) >= 2) {
        wt <- suppressWarnings(stats::wilcox.test(stat_vec[in_pw], stat_vec[!in_pw], alternative = "greater"))
        pval <- wt$p.value
        # Normalized Enrichment Score proxy (signed z-like magnitude)
        med_in <- stats::median(stat_vec[in_pw], na.rm = TRUE)
        med_out <- stats::median(stat_vec[!in_pw], na.rm = TRUE)
        ratio <- if (is.finite(med_out) && med_out > 0) med_in / med_out else 1
      } else {
        pval <- 1.0
        ratio <- 0
      }
      hit_names <- vt$Feature[in_pw]
      mean_lfc <- if (sum(in_pw) > 0) mean(vt$log2FC[in_pw], na.rm = TRUE) else 0
      data.frame(
        PathwayID = pw$id,
        Pathway = pw$name,
        Category = pw$category,
        Total = M_pw,
        Mapped = n_mapped,
        Hits = n_mapped,
        Expected = NA_real_,
        EnrichmentRatio = round(ratio, 2),
        MeanLog2FC = round(mean_lfc, 3),
        p.value = pval,
        MatchedFeatures = paste(unique(hit_names), collapse = ", "),
        check.names = FALSE
      )
    }
  })

  tbl <- do.call(rbind, rows)
  tbl <- tbl[tbl$Mapped > 0, , drop = FALSE]
  if (!nrow(tbl)) {
    stop("No features matched the selected pathway library. Check feature names or upload a custom GMT/CSV pathway file.")
  }
  tbl$FDR <- stats::p.adjust(tbl$p.value, method = "BH")
  tbl$minus.log10.p <- round(-log10(pmax(tbl$p.value, 1e-300)), 3)
  tbl <- tbl[order(tbl$p.value, -tbl$EnrichmentRatio), , drop = FALSE]
  tbl$p.value <- signif(tbl$p.value, 4)
  tbl$FDR <- signif(tbl$FDR, 4)

  top_df <- head(tbl, 15)
  p <- ggplot2::ggplot(top_df, ggplot2::aes(
    x = EnrichmentRatio,
    y = stats::reorder(Pathway, minus.log10.p),
    size = pmax(Hits, 1),
    color = minus.log10.p
  )) +
    ggplot2::geom_point(alpha = 0.92) +
    ggplot2::scale_color_gradient(low = "#FDE047", high = "#DC2626") +
    ggplot2::scale_size_continuous(range = c(3.2, 9.5)) +
    ggplot2::labs(
      title = if (mode == "ora") "Over-Representation Enrichment Analysis (ORA)" else "Quantitative Enrichment Analysis (QEA)",
      subtitle = sprintf("Matched %d pathways (%d significant features input for ORA)", nrow(tbl), n_sig),
      x = if (mode == "ora") "Enrichment Ratio (Observed / Expected)" else "Quantitative Statistic Enrichment Ratio",
      y = NULL,
      color = "-log10(p)",
      size = "Hits"
    ) +
    theme_omics()

  list(table = tbl, plot = p, mode = mode, n_sig_input = n_sig, kb_used = kb)
}

# ---------------------------------------------------------------------------
# 2. PATHWAY ANALYSIS (Enrichment -log10(p) vs Topology Pathway Impact Bubble Plot)
# ---------------------------------------------------------------------------
.compute_pathway_topology_weights <- function(pw, topology = c("betweenness", "degree"), syns = list()) {
  topology <- match.arg(topology)
  mems <- unique(.norm_id(unlist(pw$members), syns))
  n_m <- length(mems)
  if (n_m == 0L) return(numeric(0))

  edges <- pw$edges
  if (is.null(edges) || !length(edges) || !requireNamespace("igraph", quietly = TRUE)) {
    w <- rep(1 / n_m, n_m)
    names(w) <- mems
    return(w)
  }

  edge_df <- do.call(rbind, lapply(edges, function(e) {
    data.frame(from = .norm_id(e[[1]], syns), to = .norm_id(e[[2]], syns), stringsAsFactors = FALSE)
  }))
  g <- igraph::graph_from_data_frame(edge_df, directed = TRUE, vertices = data.frame(name = mems))
  if (topology == "betweenness") {
    raw_c <- igraph::betweenness(g, directed = TRUE, normalized = FALSE) + 0.1 * igraph::degree(g, mode = "all")
  } else {
    raw_c <- igraph::degree(g, mode = "out") + 0.25 * igraph::degree(g, mode = "in")
  }
  raw_c[!is.finite(raw_c)] <- 0
  if (sum(raw_c) <= 0) raw_c <- rep(1, length(mems))
  w <- raw_c / sum(raw_c)
  names(w) <- igraph::V(g)$name
  w
}

run_pathway_analysis <- function(
  volcano_table,
  enrichment_mode = c("ora", "qea"),
  topology_metric = c("betweenness", "degree"),
  domain = "auto",
  custom_kb = NULL,
  p_cutoff = 0.05,
  fc_cutoff = 1.2
) {
  enrichment_mode <- match.arg(enrichment_mode)
  topology_metric <- match.arg(topology_metric)

  enr <- run_enrichment_analysis(
    volcano_table,
    mode = enrichment_mode,
    domain = domain,
    custom_kb = custom_kb,
    p_cutoff = p_cutoff,
    fc_cutoff = fc_cutoff
  )
  kb <- enr$kb_used
  syns <- kb$synonyms
  vt <- volcano_table
  vt$.key <- .norm_id(vt$Feature, syns)

  sig_keys <- unique(vt$.key[!is.na(vt$p.value) & vt$p.value <= p_cutoff & is.finite(vt$log2FC) & abs(vt$log2FC) >= log2(max(fc_cutoff, 1.0))])
  all_keys <- unique(vt$.key)

  pw_map <- stats::setNames(kb$pathways, vapply(kb$pathways, `[[`, character(1), "id"))

  impacts <- vapply(enr$table$PathwayID, function(pid) {
    pw <- pw_map[[pid]]
    w <- .compute_pathway_topology_weights(pw, topology = topology_metric, syns = syns)
    active_keys <- if (enrichment_mode == "ora" && length(sig_keys) > 0) sig_keys else all_keys
    hit_w <- sum(w[intersect(names(w), active_keys)])
    round(min(1.0, max(0.0, hit_w)), 4)
  }, numeric(1))

  tbl <- enr$table
  tbl$PathwayImpact <- impacts
  tbl <- tbl[, c("PathwayID", "Pathway", "Category", "Total", "Mapped", "Hits", "p.value", "FDR", "minus.log10.p", "PathwayImpact", "MeanLog2FC", "MatchedFeatures")]
  tbl <- tbl[order(tbl$p.value, -tbl$PathwayImpact), , drop = FALSE]

  # Iconic MetaboAnalyst Pathway Analysis Bubble Plot (Impact vs -log10(p))
  p <- ggplot2::ggplot(tbl, ggplot2::aes(x = PathwayImpact, y = minus.log10.p, size = pmax(PathwayImpact, 0.05), fill = minus.log10.p)) +
    ggplot2::geom_hline(yintercept = -log10(0.05), linetype = "dashed", color = "#64748B", linewidth = 0.5) +
    ggplot2::geom_point(shape = 21, color = "#1E293B", stroke = 0.65, alpha = 0.92) +
    ggplot2::scale_fill_gradientn(colors = c("#FEF08A", "#FB923C", "#DC2626")) +
    ggplot2::scale_size_continuous(range = c(4, 14), guide = "none") +
    ggplot2::scale_x_continuous(limits = c(-0.02, max(0.35, max(tbl$PathwayImpact, na.rm = TRUE) * 1.15))) +
    ggplot2::labs(
      title = "Pathway Analysis Overview (Enrichment vs Topology Impact)",
      subtitle = sprintf("Enrichment: %s | Topology: Relative %s Centrality | Dashed line: p = 0.05",
                         toupper(enrichment_mode), tools::toTitleCase(topology_metric)),
      x = "Pathway Impact (Topology Centrality)",
      y = "-log10(p-value)",
      fill = "-log10(p)"
    ) +
    theme_omics()

  top_lbl <- head(tbl[order(-tbl$minus.log10.p, -tbl$PathwayImpact), , drop = FALSE], 8)
  if (nrow(top_lbl) > 0 && requireNamespace("ggrepel", quietly = TRUE)) {
    p <- p + ggrepel::geom_text_repel(
      data = top_lbl,
      ggplot2::aes(label = Pathway),
      size = 3.1,
      color = "#132A3E",
      box.padding = 0.45,
      max.overlaps = 20,
      show.legend = FALSE
    )
  }

  list(table = tbl, plot = p, kb_used = kb)
}

# ---------------------------------------------------------------------------
# 3. NETWORK ANALYSIS (Feature Correlation Network + Feature-Pathway Bipartite)
# ---------------------------------------------------------------------------
run_network_analysis <- function(
  norm,
  volcano_table = NULL,
  network_type = c("bipartite_pathway", "correlation"),
  cor_method = c("spearman", "pearson"),
  cor_threshold = 0.65,
  max_edges = 80L,
  top_pathways = 8L,
  domain = "auto",
  custom_kb = NULL
) {
  network_type <- match.arg(network_type)
  cor_method <- match.arg(cor_method)

  lfc_lookup <- if (!is.null(volcano_table) && nrow(volcano_table)) {
    stats::setNames(volcano_table$log2FC, volcano_table$Feature)
  } else {
    numeric(0)
  }

  nodes_df <- NULL
  edges_df <- NULL

  if (network_type == "bipartite_pathway") {
    if (is.null(volcano_table) || !nrow(volcano_table)) {
      stop("Feature-Pathway Network requires Univariate/Volcano statistics.")
    }
    pw_res <- run_pathway_analysis(volcano_table, enrichment_mode = "qea", domain = domain, custom_kb = custom_kb)
    top_pw <- head(pw_res$table, max(2L, as.integer(top_pathways)))
    kb <- pw_res$kb_used
    syns <- kb$synonyms
    pw_map <- stats::setNames(kb$pathways, vapply(kb$pathways, `[[`, character(1), "id"))

    vt <- volcano_table
    vt$.key <- .norm_id(vt$Feature, syns)

    e_list <- list()
    for (pid in top_pw$PathwayID) {
      pw <- pw_map[[pid]]
      mkeys <- unique(.norm_id(unlist(pw$members), syns))
      matched <- vt$Feature[vt$.key %in% mkeys]
      for (fn in unique(matched)) {
        e_list[[length(e_list) + 1L]] <- data.frame(
          from = pw$name,
          to = fn,
          weight = 1.0,
          sign = "membership",
          stringsAsFactors = FALSE
        )
      }
    }
    if (!length(e_list)) stop("No feature-pathway edges could be formed for this dataset.")
    edges_df <- do.call(rbind, e_list)

    pw_names <- unique(edges_df$from)
    feat_names <- unique(edges_df$to)
    nodes_df <- rbind(
      data.frame(
        id = pw_names, label = pw_names, type = "Pathway",
        log2FC = top_pw$MeanLog2FC[match(pw_names, top_pw$Pathway)],
        stringsAsFactors = FALSE
      ),
      data.frame(
        id = feat_names, label = feat_names, type = "Feature",
        log2FC = unname(lfc_lookup[feat_names]),
        stringsAsFactors = FALSE
      )
    )
    nodes_df$log2FC[!is.finite(nodes_df$log2FC)] <- 0
    net_title <- sprintf("Feature-Pathway Functional Network (Top %d Pathways)", length(pw_names))
    net_sub <- "Squares = enriched pathways | Circles = measured features (red = up, blue = down) | Bridges = multi-pathway hubs"
  } else {
    mat <- norm[, colSums(is.na(norm)) == 0, drop = FALSE]
    mat <- mat[, apply(mat, 2, stats::sd, na.rm = TRUE) > 0, drop = FALSE]
    if (ncol(mat) < 3) stop("Correlation network requires >= 3 complete non-constant features.")
    # Cap to top 60 most variable features for clean classroom readability
    if (ncol(mat) > 60) {
      keep <- head(names(sort(apply(mat, 2, stats::var), decreasing = TRUE)), 60)
      mat <- mat[, keep, drop = FALSE]
    }
    cmat <- suppressWarnings(stats::cor(mat, method = cor_method, use = "pairwise.complete.obs"))
    cmat[!is.finite(cmat)] <- 0
    ut <- which(upper.tri(cmat) & abs(cmat) >= cor_threshold, arr.ind = TRUE)
    if (!nrow(ut)) {
      stop(sprintf("No feature pairs reached |%s r| >= %.2f. Try lowering the correlation threshold.", cor_method, cor_threshold))
    }
    edges_df <- data.frame(
      from = colnames(cmat)[ut[, 1]],
      to = colnames(cmat)[ut[, 2]],
      weight = round(cmat[ut], 4),
      sign = ifelse(cmat[ut] >= 0, "positive", "negative"),
      stringsAsFactors = FALSE
    )
    edges_df <- head(edges_df[order(abs(edges_df$weight), decreasing = TRUE), , drop = FALSE], max(10L, as.integer(max_edges)))
    all_n <- unique(c(edges_df$from, edges_df$to))
    nodes_df <- data.frame(
      id = all_n,
      label = all_n,
      type = "Feature",
      log2FC = unname(lfc_lookup[all_n]),
      stringsAsFactors = FALSE
    )
    nodes_df$log2FC[!is.finite(nodes_df$log2FC)] <- 0
    net_title <- sprintf("Feature Co-Expression Network (|%s r| >= %.2f)", tools::toTitleCase(cor_method), cor_threshold)
    net_sub <- "Orange edges = positive correlation | Blue edges = negative correlation | Node color = log2FC"
  }

  # Compute network centrality metrics & deterministic Fruchterman-Reingold layout
  if (requireNamespace("igraph", quietly = TRUE)) {
    g <- igraph::graph_from_data_frame(edges_df, directed = FALSE, vertices = nodes_df)
    deg <- igraph::degree(g)
    betw <- igraph::betweenness(g, weights = NA, normalized = TRUE)
    clos <- suppressWarnings(igraph::closeness(g, weights = NA, normalized = TRUE))
    clos[!is.finite(clos)] <- 0
    set.seed(42L)
    lay <- igraph::layout_with_fr(g, weights = NA)
  } else {
    deg <- vapply(nodes_df$id, function(nid) sum(edges_df$from == nid | edges_df$to == nid), numeric(1))
    betw <- rep(0, nrow(nodes_df))
    clos <- rep(0, nrow(nodes_df))
    ang <- seq(0, 2 * pi, length.out = nrow(nodes_df) + 1L)[-1L]
    lay <- cbind(cos(ang), sin(ang))
  }

  nodes_df$Degree <- as.integer(deg)
  nodes_df$Betweenness <- round(as.numeric(betw), 4)
  nodes_df$Closeness <- round(as.numeric(clos), 4)
  nodes_df$x <- lay[, 1]
  nodes_df$y <- lay[, 2]

  # Build clean publication-ready static ggplot2 network (PNG 300 DPI / SVG)
  ep <- edges_df
  ep$x <- nodes_df$x[match(ep$from, nodes_df$id)]
  ep$y <- nodes_df$y[match(ep$from, nodes_df$id)]
  ep$xend <- nodes_df$x[match(ep$to, nodes_df$id)]
  ep$yend <- nodes_df$y[match(ep$to, nodes_df$id)]

  edge_colors <- c("positive" = "#EA580C", "negative" = "#0284C7", "membership" = "#94A3B8")

  p_net <- ggplot2::ggplot() +
    ggplot2::geom_segment(
      data = ep,
      ggplot2::aes(x = x, y = y, xend = xend, yend = yend, color = sign),
      linewidth = 0.65,
      alpha = 0.65
    ) +
    ggplot2::scale_color_manual(values = edge_colors, name = "Edge") +
    ggplot2::geom_point(
      data = nodes_df,
      ggplot2::aes(x = x, y = y, fill = log2FC, size = Degree, shape = type),
      color = "#132A3E",
      stroke = 0.7
    ) +
    ggplot2::scale_shape_manual(values = c("Pathway" = 22, "Feature" = 21), name = "Node") +
    ggplot2::scale_fill_gradient2(low = "#0072B2", mid = "#F8FAFC", high = "#D55E00", midpoint = 0, name = "log2FC") +
    ggplot2::scale_size_continuous(range = c(4.5, 11.5), name = "Degree") +
    ggplot2::labs(title = net_title, subtitle = net_sub, x = NULL, y = NULL) +
    theme_omics() +
    ggplot2::theme(
      panel.grid = ggplot2::element_blank(),
      axis.text = ggplot2::element_blank(),
      axis.ticks = ggplot2::element_blank()
    )

  if (requireNamespace("ggrepel", quietly = TRUE)) {
    p_net <- p_net + ggrepel::geom_text_repel(
      data = nodes_df,
      ggplot2::aes(x = x, y = y, label = label),
      size = 3.0,
      color = "#132A3E",
      max.overlaps = 35
    )
  }

  # Optional interactive visNetwork data (for drag-and-zoom in Shiny!)
  vis_nodes <- data.frame(
    id = nodes_df$id,
    label = nodes_df$label,
    group = nodes_df$type,
    value = pmax(nodes_df$Degree, 1),
    shape = ifelse(nodes_df$type == "Pathway", "box", "dot"),
    color.background = ifelse(
      nodes_df$type == "Pathway", "#F59E0B",
      ifelse(nodes_df$log2FC > 0.35, "#D55E00", ifelse(nodes_df$log2FC < -0.35, "#0072B2", "#CBD5E1"))
    ),
    color.border = "#132A3E",
    title = sprintf("<b>%s</b> (%s)<br>Degree: %d | Betweenness: %.3f | log2FC: %.2f",
                    .escape_html(nodes_df$label), nodes_df$type, nodes_df$Degree, nodes_df$Betweenness, nodes_df$log2FC),
    stringsAsFactors = FALSE
  )
  vis_edges <- data.frame(
    from = edges_df$from,
    to = edges_df$to,
    color = ifelse(edges_df$sign == "positive", "#EA580C", ifelse(edges_df$sign == "negative", "#0284C7", "#94A3B8")),
    width = ifelse(edges_df$sign == "membership", 1.5, pmax(1.2, abs(edges_df$weight) * 3.5)),
    title = ifelse(edges_df$sign == "membership", "Pathway membership", sprintf("r = %.3f", edges_df$weight)),
    stringsAsFactors = FALSE
  )

  metrics_tbl <- nodes_df[, c("label", "type", "Degree", "Betweenness", "Closeness", "log2FC")]
  names(metrics_tbl)[1:2] <- c("Node", "Type")
  metrics_tbl <- metrics_tbl[order(-metrics_tbl$Degree, -metrics_tbl$Betweenness), , drop = FALSE]

  list(
    nodes = metrics_tbl,
    edges = edges_df,
    plot = p_net,
    vis_nodes = vis_nodes,
    vis_edges = vis_edges,
    network_type = network_type
  )
}

# Standard causal-tool interchange table (compatible with PathCraft, IPA, Cytoscape, STRING, MetaboAnalyst)
build_causal_export_table <- function(volcano_table) {
  if (is.null(volcano_table) || !nrow(volcano_table)) {
    stop("Run Volcano analysis first.")
  }
  data.frame(
    Feature = volcano_table$Feature,
    log2FC = volcano_table$log2FC,
    p_value = volcano_table$p.value,
    FDR = volcano_table$FDR,
    Statistic = volcano_table$Statistic,
    Direction = volcano_table$Direction,
    check.names = FALSE
  )
}
