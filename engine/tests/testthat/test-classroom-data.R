test_that("M16-10 (R3): classroom_kb.sqlite y los 3 ejemplos funcionan sin CRAFT_DATA_DIR", {
  withr::local_envvar(OA_PROFILE = "classroom", CRAFT_DATA_DIR = NA_character_, OA_CLASSROOM_KB = NA_character_)

  # 1. Metadatos de KB y los 3 ficheros de ejemplo presentes en el paquete
  prof <- oa_profile_info()
  expect_true(prof$kb$available)
  coll_ids <- vapply(prof$kb$collections, `[[`, "", "id")
  expect_setequal(coll_ids, c("Classroom-Metabolomics", "Classroom-Proteomics"))
  expect_identical(unlist(prof$kb$edge_sources), "Classroom-MIT")

  ex_dir <- system.file("classroom", "examples", package = "omicsanalyst")
  expect_true(file.exists(file.path(ex_dir, "example_metabolomics_2groups.csv")))
  expect_true(file.exists(file.path(ex_dir, "example_metabolomics_3groups.csv")))
  expect_true(file.exists(file.path(ex_dir, "example_proteomics_lfq_log2.tsv")))

  # 2. Flujo completo sin CRAFT_DATA_DIR: id_mapping + enrich_ora + enrich_msea + pathway_topology + subnetwork
  root <- withr::local_tempdir()
  proj <- file.path(root, "cl_kb")
  oa_project_init(proj, organism = "human", sensitivity = "internal")
  oa_import(
    proj,
    file.path(ex_dir, "example_metabolomics_2groups.csv"),
    layer = "metabolomica",
    format = "metaboanalyst",
    orientation = "samples_rows"
  )
  oa_confirm_roles(proj, confirm_all = TRUE)

  grps <- sort(unique(as.character(nanoparquet::read_parquet(file.path(proj, "data", "design.parquet"))$group)))
  grps <- setdiff(grps, c("QC", "BLANK"))
  expect_true(length(grps) >= 2L)
  contrast_expr <- sprintf("c1 = %s - %s", grps[2], grps[1])

  rec <- list(
    seed = 2026L,
    steps = list(
      list(id = "n", module = "normalize", params = list(block = "metabolomica")),
      list(id = "de", module = "de_limma", input = "n",
           params = list(block = "metabolomica", contrasts = list(contrast_expr))),
      list(id = "im", module = "id_mapping", input = "de",
           params = list(block = "metabolomica")),
      list(id = "ora", module = "enrich_ora", input = "im",
           params = list(block = "metabolomica", from = "de", contrast = "c1",
                         collections = list("Classroom-Metabolomics"), fdr = 1.0, lfc = 0.0)),
      list(id = "msea", module = "enrich_msea", input = "im",
           params = list(block = "metabolomica", from = "de", contrast = "c1",
                         collections = list("Classroom-Metabolomics"), fdr = 1.0, lfc = 0.0)),
      list(id = "topo", module = "pathway_topology", input = "im",
           params = list(block = "metabolomica", from = "de", contrast = "c1",
                         collections = list("Classroom-Metabolomics"),
                         databases = list("Classroom-MIT"), fdr = 1.0, min_size = 3L)),
      list(id = "net", module = "subnetwork", input = "im",
           params = list(block = "metabolomica", from = "de", contrast = "c1",
                         databases = list("Classroom-MIT"), fdr = 1.0, lfc = 0.0, drop_isolated = FALSE))
    )
  )
  rf <- file.path(proj, "recipe.yaml")
  yaml::write_yaml(rec, rf)
  rdir <- oa_run_recipe(proj, rf)
  expect_true(dir.exists(rdir))
  expect_true(file.exists(file.path(rdir, "results", "im__id_mapping.parquet")))
  expect_true(file.exists(file.path(rdir, "results", "ora__enrichment.parquet")))
  expect_true(file.exists(file.path(rdir, "results", "msea__enrichment.parquet")))
  expect_true(nrow(nanoparquet::read_parquet(file.path(rdir, "results", "ora__enrichment.parquet"))) > 0L)
  expect_true(nrow(nanoparquet::read_parquet(file.path(rdir, "results", "msea__enrichment.parquet"))) > 0L)
  expect_true(file.exists(file.path(rdir, "results", "topo__topology.parquet")))
  expect_true(file.exists(file.path(rdir, "results", "net__nodes.parquet")))
})
