plot <- function(results, params, style) {
  list(kmeans = list(plot = oa_profiles_plot(results$profiles, sprintf("K-means (k = %d)", params$k), style),
                     spec = list(type = "profiles", data = "results/profiles.parquet")))
}
