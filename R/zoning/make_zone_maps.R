## Zone codes (species tables and rasters): 1 = go (green), 2 = application (yellow),
## 3 = no_go (red). Higher = more restrictive, so merging groups is a per-pixel maximum.
##
## Rule (species and pixels alike):
##   score >= t_red             -> no_go
##   t_yellow <= score < t_red  -> application
##   score < t_yellow           -> go   (includes 0 = no modelled species in a pixel)

zone_levels  <- c("go", "application", "no_go")
zone_colours <- c(go = "#1a9850", application = "#fee08b", no_go = "#d73027")

#' Zone maps for one scenario x region x variant x reference set: one per group, then merged
#'
#' Each species' final zone (risk matrix) is mapped onto its SDM, and each pixel takes the
#' strictest zone among the species predicted there. build_vuln_map() does the stacking, as
#' in 030, with zone codes (1-3) in place of scores, so both maps cover the same pixels.
#'
#' Steps:
#'   1. per group: map the zone codes with build_vuln_map(); NA = no modelled species
#'   2. merge: per pixel the most restrictive zone (maximum code)
#'   3. write INT1U tifs with zone labels and colours:
#'      zone_<ref_set>_<scenario>_<group>_<region>_<variant>.tif and
#'      zone_<ref_set>_<scenario>_merged_<region>_<variant>.tif
#'      (ref_set first, so summarise_zone_area() can read it back even when the variant
#'      name contains "_")
#'
#' @param zone_sdm   zone_sdm_rows() output for this scenario x region x variant x ref_set
#' @param vuln_tifs  vulnerability maps of the same species, in the order of `groups`. Not
#'                   used for the zones: the zone maps must share their grid, and listing them
#'                   here makes targets redraw the zone maps when the vulnerability maps change
#' @param ref_set    reference set the zones come from (e.g. "red50"; zoning: ref_sets:)
#' @param chunk_size,memfrac passed to build_vuln_map()
#' @return paths of the group maps and the merged map
#'
#'

make_zone_maps <- function(zone_sdm, vuln_tifs, groups,
                           scenario, region, variant, ref_set, out_dir,
                           chunk_size = 100, memfrac = 0.1) {
  
  stopifnot(length(vuln_tifs) == length(groups))
  
  fs::dir_create(file.path(out_dir, "tif"))
  
  ## helper 1: builds the output file name for a group "g"
  tif_path <- \(g) file.path(out_dir, "tif",
                             paste0("zone_", ref_set, "_", scenario, "_", g, "_",
                                    region, "_", variant, ".tif"))
  
  ## helper 2: assign text to a zone "z" raster value (cell value 1 is labelled "go", 2 "application" and 3 "no_go")
  style <- \(z) {
    levels(z) <- data.frame(value = 1:3, zone = zone_levels)
    # attaches a colour table, so 1 is green, 2 yellow and 3 red when the file is opened.
    terra::coltab(z) <- data.frame(value = 1:3, col = unname(zone_colours[zone_levels]))
    names(z) <- "zone"
    z
  }
  
  ## scratch folder for the unstyled zone code maps; one per map set, because several
  ## workers write to out_dir at the same time
  scratch <- file.path(out_dir, paste0(".codes_", ref_set, "_", scenario, "_", region, "_", variant))
  fs::dir_create(scratch)
  on.exit(fs::dir_delete(scratch), add = TRUE)
  
  ## step 1: map each group's zone codes ##
  # build_vuln_map() maps the `score` column, so the zone code takes that name here
  codes <- dplyr::rename(zone_sdm, score = "zone_code")
  zones <- purrr::map(groups, \(g) {
    z <- terra::rast(build_vuln_map(codes, scenario, g, region, out_dir = scratch,
                                    chunk_size = chunk_size, memfrac = memfrac))
    
    # build_vuln_map() multiplies by the SDM value, so an SDM that isn't 0/1 gives other values
    found <- terra::unique(z)[[1]]
    if (!all(found %in% 1:3)) {
      stop("Zone map ", g, "/", scenario, "/", region, "/", variant,
           " has values other than 1, 2, 3. Are all its SDMs binary (0/1)?", call. = FALSE)
    }
    z
  })
  
  # checks that two rasters have the same grid: extent, number of rows and columns, resolution, and coordinate system. If they differ, it stops with an error.
  purrr::walk(zones[-1], \(x) terra::compareGeom(zones[[1]], x))
  purrr::walk(vuln_tifs, \(tif) terra::compareGeom(zones[[1]], terra::rast(tif)))
  
  ## step 2: merge ##
  # takes the maximum across the layers, cell by cell
  merged <- terra::app(terra::rast(zones), max, na.rm = TRUE)
  
  ## step 3: write ##
  out <- c(purrr::map2_chr(zones, groups, \(z, g) {
    terra::writeRaster(style(z),
                       tif_path(g),
                       datatype = "INT1U", # 1-byte unsigned integers, i.e. whole numbers from 0 to 255. smallest file type.
                       overwrite = TRUE)
    tif_path(g)
  }),
  merged = tif_path("merged"))
  
  terra::writeRaster(style(merged),
                     tif_path("merged"),
                     datatype = "INT1U",
                     overwrite = TRUE)
  unname(out)
}
