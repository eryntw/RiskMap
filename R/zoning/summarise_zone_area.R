#'summarise_zone_area() measures how much land each zone covers in one zone map, in km² and as a percentage, and labels the result with the map's scenario, group, region and variant.
#'
summarise_zone_area <- function(zone_tif) {
  
  # read the map details from the file name
  parts <- strsplit(gsub("^zone_|\\.tif$", "", basename(zone_tif)), "_")[[1]]
  
  # calculate area per zone
  z <- terra::rast(zone_tif)
  zz <- terra::zonal(terra::cellSize(z, unit = "km", mask = TRUE), z, 
                     fun = "sum", na.rm = TRUE)
  
  # build the output table
  zone_levels  <- c("go", "application", "no_go")
  
  tibble::tibble(
    scenario = parts[1], group = parts[2], region = parts[3],
    variant = paste(parts[-(1:3)], collapse = "_"), # join the name back
    zone = factor(if (is.numeric(zz[[1]])) zone_levels[zz[[1]]] else as.character(zz[[1]]),
                  levels = zone_levels),
    area_km2 = zz[[2]],
  ) |>
    dplyr::mutate(pct_area = 100 * .data$area_km2 / sum(.data$area_km2))
}