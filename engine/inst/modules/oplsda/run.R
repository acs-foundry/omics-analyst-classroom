run <- function(ds, params, ctx) {
  params$n_comp <- 1L
  oa_opls(ds, params, ctx, ortho = TRUE)
}
