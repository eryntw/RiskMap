#' Zoned and no-go area of each map, for comparing all species with EPBC-listed species only
#'
#' @param x fill_zones() output for one group, reference set and variant
#' @return one row per pilot area and development type, with zoned and no_go in km2
compare_area <- function(x) {
  dplyr::summarise(x,
                   zoned = sum(area_km2),
                   no_go = sum(area_km2[zone == "no_go"]),
                   .by = c(region, scenario, Region, Development))
}
