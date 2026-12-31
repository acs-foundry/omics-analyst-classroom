# T99 (M16-1, M16-2): perfil `classroom` en el motor R.

EXPECTED_CLASSROOM_MODULES <- sort(c(
  "edit_exclude", "filter_features", "filter_missing_by_group", "missing_values", "impute_minprob",
  "normalize", "norm_median_center", "transform_log2", "fold_change", "ttest", "de_limma", "anova",
  "pattern_hunter", "correlations", "pca", "plsda", "oplsda", "random_forest", "heatmap", "dendrogram",
  "kmeans", "roc_univariate", "roc_multivariate", "id_mapping", "enrich_ora", "enrich_msea",
  "pathway_topology", "subnetwork"
))

test_that("sin OA_PROFILE oa_profile_info indica inactivo y no filtra nada", {
  withr::local_envvar(OA_PROFILE = "")
  info <- oa_profile_info()
  expect_false(isTRUE(info$active))
  expect_null(info$id)
  expect_identical(info$title, "Omics Analyst")
  expect_equal(nrow(oa_modules()), 28L)
  expect_false("transcriptomica_conteos" %in% oa_recipe_templates()$id)
  expect_identical(as.integer(oa_effective_params(oa_module("plsda"), list(block = "x"))$permutations), 1000L)
})

test_that("un perfil desconocido en OA_PROFILE falla cerrado", {
  withr::local_envvar(OA_PROFILE = "perfil_inexistente")
  expect_error(oa_profile_info(), "Perfil desconocido")
  expect_error(oa_modules(), "Perfil desconocido")
  expect_error(oa_module("pca"), "Perfil desconocido")
})

test_that("con OA_PROFILE=classroom el motor filtra modulos, catalogo y plantillas", {
  withr::local_envvar(OA_PROFILE = "classroom", CRAFT_DATA_DIR = "")
  info <- oa_profile_info()
  expect_true(isTRUE(info$active))
  expect_identical(info$id, "classroom")
  expect_identical(info$title, "Omics Atelier Classroom")
  expect_identical(sort(as.character(unlist(info$modules))), EXPECTED_CLASSROOM_MODULES)
  expect_identical(as.character(unlist(info$formats)), c("table", "metaboanalyst"))
  expect_identical(as.character(unlist(info$layers)), c("proteomica", "metabolomica"))
  expect_true(isTRUE(info$kb$available))

  mods <- oa_modules(include_hidden = TRUE, include_experimental = TRUE, include_deprecated = TRUE)
  expect_identical(sort(mods$id), EXPECTED_CLASSROOM_MODULES)
  expect_identical(nrow(oa_modules(domain = "la")), 0L)
  expect_identical(nrow(oa_modules(domain = "ma")), 0L)

  cat_ids <- sort(vapply(oa_catalog(include_experimental = TRUE, include_deprecated = TRUE), `[[`, "", "id"))
  expect_identical(cat_ids, EXPECTED_CLASSROOM_MODULES)

  pls_info <- oa_module_info("plsda")
  expect_identical(as.integer(pls_info$params$properties$permutations$maximum), 200L)
  expect_identical(as.integer(pls_info$params$properties$permutations$default), 200L)
  expect_identical(as.integer(pls_info$params$properties$cv_segments$maximum), 10L)
  expect_identical(as.integer(pls_info$params$properties$n_comp$maximum), 5L)

  for (bad_id in c("de_counts", "enrich_gsea", "mb_ancombc2", "gsva", "de_design")) {
    expect_error(oa_module(bad_id), paste0("M\u00f3dulo fuera del perfil classroom: ", bad_id), fixed = TRUE)
    expect_error(oa_module_info(bad_id), paste0("M\u00f3dulo fuera del perfil classroom: ", bad_id), fixed = TRUE)
  }

  expect_identical(oa_recipe_templates()$id, "metabolomica_grupos")
  expect_error(oa_recipe_template("transcriptomica_conteos"), "No existe la receta plantilla")
  expect_error(oa_recipe_template_file("proteomica_grupos"), "Receta fuera del perfil classroom")
})

test_that("una receta con modulo fuera del perfil falla antes de ejecutar nada", {
  root <- withr::local_tempdir()
  proj <- file.path(root, "p")
  fx <- testthat::test_path("..", "..", "..", "tests", "fixtures", "synthetic", "metaboanalyst_rows.csv")
  withr::local_envvar(OA_PROFILE = "classroom")
  oa_project_init(proj, organism = "human", sensitivity = "internal")
  oa_import(proj, fx, layer = "metabolomica", format = "metaboanalyst")
  oa_confirm_roles(proj, confirm_all = TRUE)

  bad_recipe <- list(
    seed = 1L,
    steps = list(
      list(id = "n", module = "normalize", params = list(block = "metabolomica")),
      list(id = "bad", module = "ebam_sam", input = "n", params = list(block = "metabolomica"))
    )
  )
  rf <- file.path(proj, "recipe.yaml")
  yaml::write_yaml(bad_recipe, rf)
  expect_error(oa_check_recipe(rf), "M\u00f3dulo fuera del perfil classroom: ebam_sam", fixed = TRUE)
  expect_error(oa_run_recipe(proj, rf), "M\u00f3dulo fuera del perfil classroom: ebam_sam", fixed = TRUE)
  expect_length(list.files(file.path(proj, "runs")), 0L)
})

test_that("oa_import y param_limits respetan el perfil classroom", {
  root <- withr::local_tempdir()
  proj <- file.path(root, "p")
  fx_dir <- testthat::test_path("..", "..", "..", "tests", "fixtures", "synthetic")
  withr::local_envvar(OA_PROFILE = "classroom")
  oa_project_init(proj, organism = "human", sensitivity = "internal")

  expect_error(
    oa_import(proj, file.path(fx_dir, "counts_rnaseq.csv"), layer = "transcriptomica", format = "counts"),
    "fuera del perfil classroom"
  )
  expect_error(
    oa_import(proj, file.path(fx_dir, "mixed_clinical_proteomics.csv"), layer = "proteomica", format = "mixed"),
    "fuera del perfil classroom"
  )

  pls <- oa_module("plsda")
  eff <- oa_effective_params(pls, list(block = "metabolomica"))
  expect_identical(as.integer(eff$permutations), 200L)
  expect_error(oa_effective_params(pls, list(block = "metabolomica", permutations = 201L)), "perfil classroom")
  expect_error(oa_effective_params(pls, list(block = "metabolomica", cv_segments = 11L)), "perfil classroom")
  expect_error(oa_effective_params(pls, list(block = "metabolomica", n_comp = 6L)), "perfil classroom")

  mv <- oa_module("roc_multivariate")
  expect_error(
    oa_effective_params(mv, list(block = "x", group_a = "A", group_b = "B", sizes = c(2, 3, 4, 5, 6, 7, 8, 9, 10))),
    "perfil classroom"
  )
  expect_error(
    oa_effective_params(mv, list(block = "x", group_a = "A", group_b = "B", sizes = c(2, 60))),
    "perfil classroom"
  )
  expect_no_error(
    oa_effective_params(mv, list(block = "x", group_a = "A", group_b = "B", sizes = c(2, 3, 5, 10, 20, 50)))
  )
})

test_that("el perfil classroom no cambia los SHA-256 de los modulos (M16-1)", {
  root <- withr::local_tempdir()
  fx <- testthat::test_path("..", "..", "..", "tests", "fixtures", "synthetic", "metaboanalyst_rows.csv")
  run_with_profile <- function(prof, name) {
    withr::local_envvar(OA_PROFILE = prof)
    proj <- file.path(root, name)
    oa_project_init(proj, organism = "human", sensitivity = "internal")
    oa_import(proj, fx, layer = "metabolomica", format = "metaboanalyst")
    oa_confirm_roles(proj, confirm_all = TRUE)
    rec <- list(
      seed = 42L,
      steps = list(
        list(id = "missing", module = "missing_values", params = list(block = "metabolomica")),
        list(id = "norm", module = "normalize", input = "missing", params = list(block = "metabolomica")),
        list(id = "pca", module = "pca", input = "norm", params = list(block = "metabolomica", run_permanova = TRUE)),
        list(id = "plsda", module = "plsda", input = "norm",
             params = list(block = "metabolomica", permutations = 50L))
      )
    )
    rf <- file.path(proj, "recipe.yaml")
    yaml::write_yaml(rec, rf)
    man <- jsonlite::read_json(file.path(oa_run_recipe(proj, rf), "manifest.json"))
    list(
      pca = man$steps[[3]]$outputs$scores$sha256,
      plsda = man$steps[[4]]$outputs$scores$sha256,
      vip = man$steps[[4]]$outputs$vip$sha256
    )
  }
  a <- run_with_profile("", "p_full")
  b <- run_with_profile("classroom", "p_class")
  expect_identical(b, a)
})

test_that("C1: todos los param_limits del perfil se cumplen con solo parametros obligatorios", {
  withr::local_envvar(OA_PROFILE = "")
  expect_identical(
    as.integer(oa_effective_params(oa_module("roc_univariate"),
                                   list(block = "x", group_a = "A", group_b = "B"))$boot_n),
    500L
  )

  withr::local_envvar(OA_PROFILE = "classroom")
  prof <- oa_active_profile()
  expect_identical(
    as.integer(oa_effective_params(oa_module("roc_univariate"),
                                   list(block = "x", group_a = "A", group_b = "B"))$boot_n),
    200L
  )
  for (mid in names(prof$param_limits)) {
    mod <- oa_module(mid)
    req <- as.character(unlist(mod$params$required %||% character(0)))
    base_params <- list(block = "x")
    if ("group_a" %in% req) base_params$group_a <- "A"
    if ("group_b" %in% req) base_params$group_b <- "B"
    if ("contrasts" %in% req) base_params$contrasts <- list("B_vs_A = B - A")
    eff <- oa_effective_params(mod, base_params)
    info <- oa_module_info(mid)
    lims <- prof$param_limits[[mid]]
    for (p in names(lims)) {
      rule <- lims[[p]]
      val <- eff[[p]]
      prop <- info$params$properties[[p]]
      if (!is.null(rule[["max"]])) {
        expect_true(is.null(val) || val <= rule[["max"]], info = paste(mid, p, "eff=", val))
        if (!is.null(prop[["default"]]) && !is.null(prop[["maximum"]])) {
          expect_true(prop[["default"]] <= prop[["maximum"]], info = paste(mid, p, "schema default > max"))
        }
      }
      if (!is.null(rule[["max_items"]]) && !is.null(val)) {
        expect_lte(length(unlist(val, use.names = FALSE)), rule[["max_items"]], label = paste(mid, p))
        if (!is.null(prop[["default"]]) && !is.null(prop[["maxItems"]])) {
          expect_lte(length(unlist(prop[["default"]], use.names = FALSE)), prop[["maxItems"]],
                     label = paste(mid, p, "schema"))
        }
      }
      if (!is.null(rule[["max_value"]]) && !is.null(val)) {
        nums <- suppressWarnings(as.numeric(unlist(val, use.names = FALSE)))
        expect_true(all(!is.finite(nums) | nums <= rule[["max_value"]]), info = paste(mid, p))
        if (!is.null(prop[["default"]]) && !is.null(prop[["items"]][["maximum"]])) {
          dnums <- suppressWarnings(as.numeric(unlist(prop[["default"]], use.names = FALSE)))
          expect_true(all(!is.finite(dnums) | dnums <= prop[["items"]][["maximum"]]), info = paste(mid, p, "schema"))
        }
      }
    }
  }

  # Si un perfil recorta maximum/maxItems/items$maximum sin dar default, profile_patch_schema recorta el default
  fake_prof <- list(
    id = "fake",
    param_limits = list(
      m = list(
        n = list(max = 10),
        arr = list(max_items = 2, max_value = 5)
      )
    )
  )
  fake_schema <- list(
    properties = list(
      n = list(type = "integer", default = 50, maximum = 100),
      arr = list(type = "array", default = c(1, 3, 10), items = list(type = "integer", maximum = 100))
    )
  )
  patched <- profile_patch_schema("m", fake_schema, fake_prof)
  expect_identical(patched$properties$n$maximum, 10)
  expect_identical(patched$properties$n$default, 10)
  expect_identical(patched$properties$arr$maxItems, 2)
  expect_identical(patched$properties$arr$items$maximum, 5)
  expect_identical(as.numeric(patched$properties$arr$default), c(1, 3))
})

test_that("C2: con perfil activo solo se usan modulos del paquete (no OA_MODULE_PATHS)", {
  ext <- withr::local_tempdir()
  fake_dir <- file.path(ext, "pca")
  dir.create(fake_dir, recursive = TRUE)
  yaml::write_yaml(list(
    id = "pca",
    version = "9.9.9",
    title = "Fake PCA",
    layers = list("metabolomica"),
    packages = list(),
    params = list(
      type = "object",
      additionalProperties = FALSE,
      required = list("block"),
      properties = list(block = list(type = "string"))
    ),
    outputs = list()
  ), file.path(fake_dir, "module.yaml"))
  writeLines("run <- function(ds, params, ctx) list(ds = ds, results = list())", file.path(fake_dir, "run.R"))

  withr::local_envvar(OA_MODULE_PATHS = ext, OA_PROFILE = "")
  expect_identical(oa_module("pca")$source, "local")

  withr::local_envvar(OA_MODULE_PATHS = ext, OA_PROFILE = "classroom")
  expect_identical(oa_module("pca")$source, "builtin")
})

test_that("M16-11: de_limma parsea contrastes sin eval/parse/makeContrasts y rechaza inyecciones", {
  root <- withr::local_tempdir()
  proj <- file.path(root, "p")
  fx <- testthat::test_path("..", "..", "..", "tests", "fixtures", "synthetic", "metaboanalyst_rows.csv")
  oa_project_init(proj, organism = "human", sensitivity = "internal")
  oa_import(proj, fx, layer = "metabolomica", format = "metaboanalyst")
  oa_confirm_roles(proj, confirm_all = TRUE)

  # Contraste valido (incluye combinacion lineal con parentesis y escalar)
  rec_ok <- list(
    seed = 7L,
    steps = list(
      list(id = "n", module = "normalize", params = list(block = "metabolomica")),
      list(id = "d", module = "de_limma", input = "n",
           params = list(block = "metabolomica", contrasts = list("B_vs_A = B - A", "BC_vs_A = (B + C) / 2 - A")))
    )
  )
  rf <- file.path(proj, "recipe.yaml")
  yaml::write_yaml(rec_ok, rf)
  run_dir <- oa_run_recipe(proj, rf)
  de <- as.data.frame(nanoparquet::read_parquet(file.path(run_dir, "results", "d__de.parquet")))
  expect_setequal(unique(de$contrast), c("B_vs_A", "BC_vs_A"))

  # Exactitud numerica real frente a limma::makeContrasts sobre la misma matriz normalizada
  rds_all <- lapply(list.files(file.path(normalizePath(proj), ".oa_cache"), full.names = TRUE), readRDS)
  norm_ds <- rds_all[[1]]$ds
  mat_all <- norm_ds$blocks$metabolomica$assay
  grp_all <- as.character(norm_ds$design$group[match(colnames(mat_all), norm_ds$design$sample_id)])
  keep_s <- !(grp_all %in% c("QC", "BLANK"))
  mat_norm <- mat_all[, keep_s, drop = FALSE]
  grp_norm <- factor(grp_all[keep_s])
  des_ref <- stats::model.matrix(~ 0 + grp_norm)
  colnames(des_ref) <- levels(grp_norm)
  cm_ref <- limma::makeContrasts(B_vs_A = "B - A", BC_vs_A = "(B + C) / 2 - A", levels = des_ref)
  fit_ref <- limma::eBayes(limma::contrasts.fit(limma::lmFit(mat_norm, des_ref), cm_ref), trend = TRUE, robust = TRUE)
  for (co in c("B_vs_A", "BC_vs_A")) {
    tt_ref <- limma::topTable(fit_ref, coef = co, number = Inf, sort.by = "none", confint = TRUE)
    sub_de <- de[de$contrast == co, ]
    sub_de <- sub_de[match(rownames(tt_ref), sub_de$feature_id), ]
    expect_equal(sub_de$logFC, tt_ref$logFC, tolerance = 1e-12)
    expect_equal(sub_de$t, tt_ref$t, tolerance = 1e-12)
    expect_equal(sub_de$P.Value, tt_ref$P.Value, tolerance = 1e-12)
    expect_equal(sub_de$adj.P.Val, tt_ref$adj.P.Val, tolerance = 1e-12)
  }

  for (bad in c("system('id')", "eval(parse(text='1'))", "A; stop(1)", "A[1]", "A + 1", "A * B", "A / 0", "Z - A")) {
    rec_bad <- list(
      seed = 7L,
      steps = list(
        list(id = "n", module = "normalize", params = list(block = "metabolomica")),
        list(id = "d", module = "de_limma", input = "n",
             params = list(block = "metabolomica", contrasts = list(bad)))
      )
    )
    rf_bad <- file.path(proj, "recipe_bad.yaml")
    yaml::write_yaml(rec_bad, rf_bad)
    expect_error(oa_run_recipe(proj, rf_bad), "contraste", ignore.case = TRUE)
  }
})

test_that("C1 (R2b): de_limma admite grupos con tilde, enie y dieresis igual que makeContrasts con y sin perfil", {
  mod_env <- new.env(parent = baseenv())
  sys.source(system.file("modules", "de_limma", "run.R", package = "omicsanalyst"), envir = mod_env)
  lvls <- c("Ni\u00f1o", "Cr\u00f3nico", "Z\u00fcrich.2", "Adulto")
  expect_identical(make.names(lvls), lvls)

  for (expr in c("Ni\u00f1o - Adulto", "Ni\u00f1o - Cr\u00f3nico", "(Ni\u00f1o + Cr\u00f3nico)/2 - Z\u00fcrich.2")) {
    got_vec <- mod_env$parse_contrast_vec(expr, lvls)
    ref_vec <- as.numeric(limma::makeContrasts(contrasts = expr, levels = lvls))
    expect_equal(got_vec, ref_vec)
  }

  set.seed(42)
  samples <- paste0("S", sprintf("%02d", 1:20))
  groups <- rep(lvls, each = 5L)
  df <- data.frame(Sample = samples, Group = groups, check.names = FALSE, stringsAsFactors = FALSE)
  for (j in 1:12) {
    base_v <- stats::rnorm(20, mean = 10 + j * 0.2, sd = 0.4)
    if (j <= 3) base_v[groups == "Ni\u00f1o"] <- base_v[groups == "Ni\u00f1o"] + 1.5
    df[[paste0("M", j)]] <- round(2^base_v, 3)
  }
  root <- withr::local_tempdir()
  csv_path <- file.path(root, "utf8_groups.csv")
  utils::write.csv(df, csv_path, row.names = FALSE)

  run_for_profile <- function(prof_val) {
    withr::local_envvar(OA_PROFILE = prof_val)
    pdir <- file.path(root, if (nzchar(prof_val)) "p_prof" else "p_noprof")
    oa_project_init(pdir, organism = "human", sensitivity = "internal")
    oa_import(pdir, csv_path, layer = "metabolomica", format = "metaboanalyst", orientation = "samples_rows")
    oa_confirm_roles(pdir, confirm_all = TRUE)
    rec <- list(
      seed = 11L,
      steps = list(
        list(id = "t", module = "transform_log2", params = list(block = "metabolomica")),
        list(
          id = "d",
          module = "de_limma",
          input = "t",
          params = list(
            block = "metabolomica",
            contrasts = list(
              "na = Ni\u00f1o - Adulto",
              "c1 = Ni\u00f1o - Cr\u00f3nico",
              "c2 = (Ni\u00f1o + Cr\u00f3nico)/2 - Z\u00fcrich.2"
            )
          )
        )
      )
    )
    rf <- file.path(pdir, "recipe.yaml")
    yaml::write_yaml(rec, rf)
    rdir <- oa_run_recipe(pdir, rf)
    list(
      pdir = pdir,
      de = as.data.frame(nanoparquet::read_parquet(file.path(rdir, "results", "d__de.parquet")))
    )
  }

  out_no <- run_for_profile("")
  out_cl <- run_for_profile("classroom")
  expect_equal(out_no$de, out_cl$de)

  rds_files <- lapply(list.files(file.path(normalizePath(out_no$pdir), ".oa_cache"), full.names = TRUE), readRDS)
  log_ds <- rds_files[[1]]$ds
  mat <- log_ds$blocks$metabolomica$assay
  gf <- factor(log_ds$design$group[match(colnames(mat), log_ds$design$sample_id)])
  des <- stats::model.matrix(~ 0 + gf)
  colnames(des) <- levels(gf)
  cm <- limma::makeContrasts(
    na = "Ni\u00f1o - Adulto",
    c1 = "Ni\u00f1o - Cr\u00f3nico",
    c2 = "(Ni\u00f1o + Cr\u00f3nico)/2 - Z\u00fcrich.2",
    levels = des
  )
  fit <- limma::eBayes(limma::contrasts.fit(limma::lmFit(mat, des), cm), trend = TRUE, robust = TRUE)
  for (co in c("na", "c1", "c2")) {
    tt <- limma::topTable(fit, coef = co, number = Inf, sort.by = "none", confint = TRUE)
    sub_de <- out_no$de[out_no$de$contrast == co, ]
    sub_de <- sub_de[match(rownames(tt), sub_de$feature_id), ]
    expect_equal(sub_de$logFC, tt$logFC, tolerance = 1e-12)
    expect_equal(sub_de$t, tt$t, tolerance = 1e-12)
    expect_equal(sub_de$P.Value, tt$P.Value, tolerance = 1e-12)
    expect_equal(sub_de$adj.P.Val, tt$adj.P.Val, tolerance = 1e-12)
  }
})
