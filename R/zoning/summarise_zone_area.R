#' Area (km2) and share of each zone in one zone map; map details come from its file name
summarise_zone_area <- function(zone_tif) {
  ## file name: zone_<ref_set>_<scenario>_<group>_<region>_<variant>.tif (variant may contain "_")
  
  ## Sum the zoning area
  parts <- strsplit(gsub("^zone_|\\.tif$", "", basename(zone_tif)), "_")[[1]]
  z <- terra::rast(zone_tif)
  zz <- terra::zonal(terra::cellSize(z, unit = "km", mask = TRUE), z, 
                     fun = "sum", na.rm = TRUE)
  
  ## Build the table
  tibble::tibble(
    ref_set = parts[1], scenario = parts[2], group = parts[3], region = parts[4],
    variant = paste(parts[-(1:4)], collapse = "_"),
    zone = factor(if (is.numeric(zz[[1]])) 
      zone_levels[zz[[1]]] else as.character(zz[[1]]), levels = zone_levels),
    area_km2 = zz[[2]],
  ) |>
    dplyr::mutate(pct_area = 100 * .data$area_km2 / sum(.data$area_km2))
}