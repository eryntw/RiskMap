#' Add report labels for pilot area and development type
#'
#' @param x data frame with the columns region (e.g. "usg") and scenario (e.g. "wind")
#' @param region_names,scenario_names named vectors: code = label. Their order sets the order in tables
#' @return x with the factors Region and Development
add_labels <- function(x, region_names, scenario_names) {
  dplyr::mutate(x,
                Region      = factor(region_names[region], levels = region_names),
                Development = factor(scenario_names[scenario], levels = scenario_names))
}
