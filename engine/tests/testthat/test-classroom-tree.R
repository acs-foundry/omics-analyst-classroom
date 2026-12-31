test_that("exported classroom tree contains exactly the 28 profile modules", {
  prof <- yaml::read_yaml(system.file("profiles", "classroom.yaml", package = "omicsanalyst"))
  expected <- sort(unlist(prof$modules))
  mod_dir <- system.file("modules", package = "omicsanalyst")
  present <- sort(setdiff(list.dirs(mod_dir, full.names = FALSE, recursive = FALSE), "_shared"))
  expect_identical(present, expected)
  expect_length(present, 28L)
  expect_false(any(grepl("^(la|ma)_", present)))
  for (id in expected) {
    m <- oa_module(id)
    expect_true(is.function(m$run), info = id)
  }
})
