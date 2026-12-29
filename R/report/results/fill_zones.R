#' Zone areas with a row for every zone; a zone missing from a map has 0 km2
#'
#' Uses add_labels().
#'
#' @param x zone_area from 040, or the EPBC zone areas from 050
#' @param zone_names named vector: zone code = label (go, application, no_go)
#' @param region_names,scenario_names see add_labels()
#' @return x with the missing zones filled in, plus the columns Region and Development
fill_zones <- function(x, zone_names, region_names, scenario_names) {
  x |>
    dplyr::mutate(zone = as.character(zone)) |>
    tidyr::complete(tidyr::nesting(ref_set, scenario, group, region, variant), zone = names(zone_names),
                    fill = list(area_km2 = 0, pct_area = 0)) |>
    add_labels(region_names, scenario_names)
}
