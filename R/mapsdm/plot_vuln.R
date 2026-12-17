# Fixed limits: a given colour is the same score on every map.
# Values outside the limits (e.g. 0 background) are drawn transparent.
plot_vuln <- function(x, title, png_file = NULL, limits = c(1, 100),
                      max_cells = 5e5) {
  r <- if (inherits(x, "SpatRaster")) x else terra::rast(x)
  names(r) <- "vulnerability"
  
  # downsample to roughly max_cells (your rasters are ~42M cells)
  fact <- ceiling(sqrt(terra::ncell(r) / max_cells))
  if (fact > 1) r <- terra::aggregate(r, fact = fact, fun = "max", na.rm = TRUE)
  
  p <- ggplot2::ggplot() +
    tidyterra::geom_spatraster(data = r, maxcell = Inf) +
    ggplot2::scale_fill_viridis_c(
      option = "inferno",
      direction = -1,
      limits = limits,
      breaks = c(1, 25, 50, 75, 100),
      na.value = "transparent",
      name = "Vulnerability"
    ) +
    ggplot2::labs(title = title) +
    ggplot2::theme_minimal()
  
  if (!is.null(png_file)) {
    ggplot2::ggsave(png_file, p, width = 9, height = 8, dpi = 300, bg = "white")
  }
  
  p
}