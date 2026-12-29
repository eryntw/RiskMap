#' Read a raster map as a data frame of cells, thinned to a size that prints well
#'
#' @param tif path of a single-layer raster
#' @param n_cells largest number of cells to keep
#' @return data frame with x, y and value; cells without data are left out
read_cells <- function(tif, n_cells = 2e5) {
  if (!file.exists(tif)) stop("Map not found: ", tif, call. = FALSE)
  r <- terra::rast(tif)
  if (terra::ncell(r) > n_cells) r <- terra::spatSample(r, n_cells, method = "regular", as.raster = TRUE)
  terra::as.data.frame(r, xy = TRUE, na.rm = TRUE) |>
    rlang::set_names(c("x", "y", "value"))
}
