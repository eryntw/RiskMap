#' Satellite image under the zoning maps, downloaded once and kept as a file
#'
#' To download it again (another zoom level or provider), delete <dir>/basemap_<region>.tif.
#'
#' @param region region code, used in the file name
#' @param area sf polygon of the pilot area
#' @param crs coordinate system of the maps drawn on top
#' @param dir folder of the saved image
#' @param provider,zoom passed to maptiles::get_tiles()
#' @return SpatRaster with the red, green and blue bands
get_basemap <- function(region, area, crs, dir, provider, zoom = 9) {
  tif <- file.path(dir, paste0("basemap_", region, ".tif"))
  if (!file.exists(tif)) {
    # a margin of 3% around the pilot area
    box   <- sf::st_bbox(sf::st_transform(area, crs))
    side  <- max(box[["xmax"]] - box[["xmin"]], box[["ymax"]] - box[["ymin"]])
    frame <- sf::st_as_sf(sf::st_as_sfc(box + 0.03 * side * c(-1, -1, 1, 1)))
    image <- tryCatch(maptiles::get_tiles(frame, provider = provider, zoom = zoom, crop = TRUE),
                      error = \(e) stop("Could not download the satellite image for ", region, ": ", conditionMessage(e),
                                        "\nRender once on a computer with internet access, then copy ", tif, call. = FALSE))
    terra::writeRaster(image[[1:3]], tif, datatype = "INT1U")
  }
  terra::rast(tif)
}
