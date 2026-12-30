#' Map of the number of no-go species, for one scenario x region x variant x reference set
#'
#' On the zoning map one no-go species is enough to make a location no-go. This map shows
#' how many there are, so it still separates locations where nearly everything is no-go.
#'
#' Steps:
#'   1. per chunk of species: add up the SDMs (0/1) of the no-go species
#'   2. add up the chunks
#'   3. keep only pixels on the merged zoning map; 0 = species predicted, but none is no-go
#'   4. stop if the count and the zoning map disagree on where no-go is
#'
#' @param zone_sdm  zone_sdm_rows() output: one row per species, with path and zone_code
#' @param zone_tifs make_zone_maps() output; the last file is the merged zoning map
#' @param scenario,region,variant,ref_set used in the file name
#' @param out_dir   output folder of 040; the map goes in its tif/ subfolder
#' @param chunk_size,memfrac species per chunk, and share of memory for terra
#' @return path of the tif (format = "file")
count_no_go_species <- function(zone_sdm, zone_tifs, scenario, region, variant, ref_set, out_dir,
                                chunk_size = 100, memfrac = 0.1) {
  
  name    <- paste(ref_set, scenario, region, variant, sep = "_")
  out     <- file.path(out_dir, "tif", paste0("no_go_count_", name, ".tif"))
  scratch <- file.path(out_dir, paste0(".count_", name))
  fs::dir_create(scratch)
  on.exit(fs::dir_delete(scratch), add = TRUE)
  terra::terraOptions(memfrac = memfrac)
  
  merged <- terra::rast(utils::tail(zone_tifs, 1))
  stopifnot("the last file of zone_tifs is not the merged map" = grepl("_merged_", utils::tail(zone_tifs, 1)))
  levels(merged) <- NULL  # codes 1 to 3 instead of labels
  paths <- zone_sdm$path[zone_sdm$zone_code == 3]
  
  if (length(paths) == 0) {
    count <- terra::ifel(is.na(merged), NA, 0)
  } else {
    ## step 1 ##
    chunks <- split(paths, ceiling(seq_along(paths) / chunk_size))
    files  <- purrr::imap_chr(chunks, \(p, k) {
      f <- file.path(scratch, paste0("chunk_", k, ".tif"))
      terra::app(terra::rast(p), "sum", na.rm = TRUE, filename = f, overwrite = TRUE, wopt = list(datatype = "INT2U"))
      f
    })
    ## step 2 ##
    count <- terra::app(terra::rast(files), "sum", na.rm = TRUE)
    terra::compareGeom(count, merged)
    ## step 3 ##
    count <- terra::mask(terra::ifel(is.na(count), 0, count), merged)
  }
  names(count) <- "no_go_species"
  terra::writeRaster(count, out, overwrite = TRUE, datatype = "INT2U", gdal = c("COMPRESS=DEFLATE", "TILED=YES"))
  
  ## step 4 ##
  n_differ <- terra::global((terra::rast(out) > 0) != (merged == 3), "sum", na.rm = TRUE)[[1]]
  if (!is.na(n_differ) && n_differ > 0) {
    stop("The count of no-go species and the zoning map disagree in ", n_differ, " pixels for ", name, call. = FALSE)
  }
  out
}
