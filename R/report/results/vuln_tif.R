#' Path of one 030 vulnerability map
#'
#' Fills {scenario}, {group}, {region} and {variant} in the file pattern, as locate_vuln_tif() does,
#' and stops unless exactly one file matches.
#'
#' @param scenario,group,region,variant codes of the map
#' @param map_pattern file name pattern (zoning: map_pattern: in scenarios.yaml)
#' @param map_dir folder with the maps of this variant
#' @return path of the tif
vuln_tif <- function(scenario, group, region, variant, map_pattern, map_dir) {
  codes <- c(scenario = scenario, group = group, region = region, variant = variant)
  for (k in names(codes)) map_pattern <- gsub(paste0("{", k, "}"), codes[[k]], map_pattern, fixed = TRUE)
  hits <- list.files(map_dir, pattern = map_pattern, full.names = TRUE)
  if (length(hits) != 1) {
    stop("Expected 1 vulnerability map for ", scenario, "/", group, "/", region, " in ", map_dir,
         ", found ", length(hits), call. = FALSE)
  }
  hits
}
