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
#' Steps:
#'   1. per group: look up its valid thresholds (for this reference set) and classify its
#'      030 map, with intervals closed on the left as in zone_from_score(); NA stays NA
#'   2. merge: per pixel the most restrictive zone (maximum code)
#'   3. write INT1U tifs with zone labels and colours:
#'      zone_<ref_set>_<scenario>_<group>_<region>_<variant>.tif and
#'      zone_<ref_set>_<scenario>_merged_<region>_<variant>.tif
#'      (ref_set first, so summarise_zone_area() can read it back even when the variant
#'      name contains "_")
#'
#' @param vuln_tifs  030 map paths, in the order of `groups`
#' @param thresholds get_zone_thresholds() output
#' @param ref_set    reference set whose thresholds are used (e.g. "red50"; zoning: ref_sets:)
#' @return paths of the group maps and the merged map
#'
#'

make_zone_maps <- function(vuln_tifs, groups, thresholds,
                           scenario, region, variant, ref_set, out_dir) {  # ref_set
  
  stopifnot(length(vuln_tifs) == length(groups))
  
  fs::dir_create(file.path(out_dir, "tif"))
  
  ## helper 1: builds the output file name for a group "g"
  tif_path <- \(g) file.path(out_dir, "tif",
                             paste0("zone_", ref_set, "_", scenario, "_", g, "_",   # ref_set
                                    region, "_", variant, ".tif"))
  
  ## helper 2: assign text to a zone "z" raster value (cell value 1 is labelled "go", 2 "application" and 3 "no_go")
  style <- \(z) {
    levels(z) <- data.frame(value = 1:3, zone = zone_levels)
    # attaches a colour table, so 1 is green, 2 yellow and 3 red when the file is opened.
    terra::coltab(z) <- data.frame(value = 1:3, col = unname(zone_colours[zone_levels]))
    names(z) <- "zone"
    z
  }
  
  ## step 1: classify each group ##
  zones <- purrr::map2(vuln_tifs, groups, \(tif, g) {
    thr <- thresholds[thresholds$group == g &
                        thresholds$scenario == scenario &
                        thresholds$variant == variant &
                        thresholds$ref_set == ref_set &                 # ref_set
                        thresholds$branch == "vuln", ]
    
    if (nrow(thr) != 1 || !thr$valid) {
      stop("No valid thresholds for ",
           g, "/", scenario, "/", variant, "/", ref_set, ": ",          # ref_set
           paste(thr$note, collapse = "; "),
           call. = FALSE)
    }
    
    # reclassification table
    rcl <- matrix(c(-Inf, thr$t_yellow, 1,
                    thr$t_yellow, thr$t_red, 2,
                    thr$t_red, Inf, 3), ncol = 3, byrow = TRUE)
    
    terra::classify(terra::rast(tif), rcl, right = FALSE)
  })
  
  # checks that two rasters have the same grid: extent, number of rows and columns, resolution, and coordinate system. If they differ, it stops with an error.
  purrr::walk(zones[-1], \(x) terra::compareGeom(zones[[1]], x))
  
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

