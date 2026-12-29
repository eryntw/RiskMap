#' Range of the share of the zoned area in one zone, across all pilot areas and development types
#'
#' Uses pct_range().
#'
#' @param areas fill_zones() output, filtered to one reference set and variant
#' @param zone  zone code: "go", "application" or "no_go"
#' @param group "merged", "animal" or "plant"
#' @return one string, e.g. "12.0% to 45.3%"
share_in <- function(areas, zone, group = "merged") {
  pct_range(areas$pct_area[areas$zone == zone & areas$group == group])
}
