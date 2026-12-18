#' Path of the 030 vulnerability map for one scenario x group x region x variant
#'
#' Steps:
#'   1. fill {scenario}, {group}, {region}, {variant} in zoning$map_dir and zoning$map_pattern
#'   2. list matching files in that one folder (no subfolders, so other variants' copies
#'      of the same file name are never picked up)
#'   3. stop unless exactly one file matches
#'
#' @param zoning list with map_dir (folder, may contain {variant}) and map_pattern (regex)
#' 
locate_vuln_tif <- function(zoning, scenario, group, region, variant = "baseline") {
  
  vals <- c(scenario = scenario, group = group, region = region, variant = variant)
  
  fill <- function(x) {
    for (k in names(vals)) x <- gsub(paste0("{", k, "}"), vals[[k]], x, fixed = TRUE)
    x
  }
  
  dir <- fill(zoning$map_dir)
  pattern <- fill(zoning$map_pattern)
  hits <- list.files(dir, pattern = pattern, full.names = TRUE)
  
  if (length(hits) != 1) {
    stop("Expected 1 map for ", 
         scenario, "/", group, "/", region, "/", variant, " matching '",
         pattern, "' in ", dir, ", found ", length(hits),
         if (length(hits) > 0) paste0(": ", paste(hits, collapse = ", ")), call. = FALSE)
  }
  
  hits
}