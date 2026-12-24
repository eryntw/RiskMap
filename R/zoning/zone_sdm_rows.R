#' Species, SDM files and matrix zone codes for one zone map set
#'
#' Takes the species mapped in 030 for one scenario x region x variant and gives each its
#' final zone (risk matrix) from zone_species, as a code: 1 go, 2 application, 3 no_go.
#' Scores are left out on purpose: when scores change but no zone does, this table stays
#' the same and targets skips the maps.
#'
#' Steps:
#'   1. keep this scenario x region x variant
#'   2. stop if the Exposure or Status thresholds of any of these coins are missing or not
#'      valid. classify_species_zones() would otherwise zone species on one branch only
#'   3. join each species' zone for this reference set; stop if any species has none
#'
#' @param sdm_tbl      vuln_sdm_tbl from 030 (or its EPBC subset): one row per species x
#'                     scenario x region x variant, with the SDM `path`
#' @param zone_species classify_species_zones() output
#' @param thresholds   get_zone_thresholds() output
#' @return tibble: group, scenario, region, uCode, path, zone_code
zone_sdm_rows <- function(sdm_tbl, zone_species, thresholds,
                          scenario, region, variant, ref_set) {
  
  map_name <- paste(scenario, region, variant, ref_set, sep = "/")
  
  ## step 1: this map set's species ##
  # .env$ = the function argument, .data$ = the column of the same name
  x <- sdm_tbl |>
    dplyr::filter(.data$scenario == .env$scenario,
                  .data$region == .env$region,
                  .data$variant == .env$variant) |>
    dplyr::select("group", "scenario", "region", "uCode", "path")
  
  if (nrow(x) == 0) stop("No mapped species for ", map_name, call. = FALSE)
  
  ## step 2: both branches need valid thresholds ##
  need <- tidyr::expand_grid(group = unique(x$group), branch = c("exposure", "status"))
  ok <- thresholds |>
    dplyr::filter(.data$scenario == .env$scenario,
                  .data$variant == .env$variant,
                  .data$ref_set == .env$ref_set,
                  .data$valid)
  bad <- dplyr::anti_join(need, ok, by = c("group", "branch"))
  if (nrow(bad) > 0) {
    stop("No valid thresholds for ", map_name, ": ",
         paste(bad$group, bad$branch, collapse = ", "),
         ". See the note column of zone_thresholds.", call. = FALSE)
  }
  
  ## step 3: final zone from the risk matrix ##
  zones <- zone_species |>
    dplyr::filter(.data$scenario == .env$scenario,
                  .data$variant == .env$variant,
                  .data$ref_set == .env$ref_set) |>
    dplyr::transmute(.data$group, .data$uCode,
                     zone_code = match(as.character(.data$zone), zone_levels))
  
  out <- dplyr::left_join(x, zones, by = c("group", "uCode"), relationship = "many-to-one")
  
  no_zone <- unique(out$uCode[is.na(out$zone_code)])
  if (length(no_zone) > 0) {
    stop(length(no_zone), " mapped species without a zone for ", map_name, ", first: ",
         paste(utils::head(no_zone, 3), collapse = ", "),
         ". If 020 was rebuilt, rerun 030 before the zone scripts.", call. = FALSE)
  }
  out
}