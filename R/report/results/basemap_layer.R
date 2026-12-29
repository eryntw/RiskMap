#' Satellite image as a ggplot layer
#'
#' Red soil looks like the no-go colour, so the image is partly greyed.
#'
#' @param image get_basemap() output
#' @param muted 0 keeps the full colours, 1 is greyscale
#' @return ggplot2 layer
basemap_layer <- function(image, muted = 0.6) {
  px <- terra::as.array(image)
  px[is.na(px)] <- 255
  grey <- (px[, , 1] + px[, , 2] + px[, , 3]) / 3
  for (band in 1:3) px[, , band] <- (1 - muted) * px[, , band] + muted * grey
  box <- as.vector(terra::ext(image))
  ggplot2::annotation_raster(grDevices::as.raster(px / 255), box[["xmin"]], box[["xmax"]], box[["ymin"]], box[["ymax"]])
}
