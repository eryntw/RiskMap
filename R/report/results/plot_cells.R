#' Shared look of the maps of one pilot area
#'
#' Uses basemap_layer() if there is a base map.
#'
#' @param cells data frame with x, y and value, plus any columns used for the panels
#' @param area sf polygon of the pilot area, drawn as an outline
#' @param crs coordinate system of the cells
#' @param basemap get_basemap() output, or NULL for a blank background
#' @param alpha opacity of the cells
#' @return ggplot; the caller adds the panels and the fill scale
plot_cells <- function(cells, area, crs, basemap = NULL, alpha = 1) {
  area <- sf::st_transform(area, crs)
  box  <- if (is.null(basemap)) sf::st_bbox(area)[c("xmin", "xmax", "ymin", "ymax")] else as.vector(terra::ext(basemap))
  ggplot2::ggplot() +
    (if (!is.null(basemap)) basemap_layer(basemap)) +
    ggplot2::geom_raster(data = cells, ggplot2::aes(x, y, fill = value), alpha = alpha, show.legend = TRUE) +
    ggplot2::geom_sf(data = area, fill = NA, colour = if (is.null(basemap)) "grey20" else "white", linewidth = 0.4) +
    ggplot2::coord_sf(crs = crs, expand = FALSE, xlim = box[1:2], ylim = box[3:4]) +
    ggplot2::labs(x = NULL, y = NULL) +
    ggplot2::theme_void(base_size = 9) +
    ggplot2::theme(legend.position = "bottom",
                   panel.spacing = ggplot2::unit(4, "pt"),
                   strip.text = ggplot2::element_text(margin = ggplot2::margin(2, 2, 4, 2)),
                   strip.text.y.left = ggplot2::element_text(angle = 90, margin = ggplot2::margin(2, 4, 2, 2)))
}
