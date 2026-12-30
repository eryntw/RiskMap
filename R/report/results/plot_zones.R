#' Zoning maps of one pilot area: all species, EPBC-listed species only, and number of no-go species
#'
#' One row per development type, animals and plants merged, on a satellite image.
#' Uses read_cells(), get_basemap(), plot_cells() and the package ggnewscale (a second colour scale).
#'
#' @param region region code, e.g. "usg"
#' @param area sf polygon of the pilot area
#' @param scenarios named vector: scenario code = label, in the order of the rows
#' @param zone_names named vector: zone code = label (go, application, no_go)
#' @param zone_dir,epbc_dir output folders of 040 (zones and no-go counts) and 050
#' @param ref_set,variant reference set and variant to show
#' @param basemap_dir,provider passed to get_basemap()
#' @return ggplot
plot_zones <- function(region, area, scenarios, zone_names, zone_dir, epbc_dir, ref_set, variant, basemap_dir, provider) {
  columns <- c("All species of concern", "EPBC-listed species only", "Number of no-go species")
  maps <- tidyr::expand_grid(scenario = names(scenarios),
                             tibble::tibble(species = factor(columns, levels = columns),
                                            dir     = c(zone_dir, epbc_dir, zone_dir),
                                            prefix  = c("zone", "zone", "no_go_count"),
                                            middle  = c("_merged_", "_merged_", "_"))) |>
    dplyr::mutate(tif = file.path(dir, "tif", paste0(prefix, "_", ref_set, "_", scenario, middle, region, "_", variant, ".tif")),
                  Development = factor(scenarios[scenario], levels = scenarios))
  missing <- maps$tif[!file.exists(maps$tif)]
  if (length(missing) > 0) stop("Maps not found, rerun 040 and 050: ", paste(basename(missing), collapse = ", "), call. = FALSE)
  crs   <- terra::crs(terra::rast(maps$tif[1]))
  read_maps <- \(x) {
    dplyr::mutate(x, cells = purrr::map(tif, read_cells)) |>
      dplyr::select(Development, species, cells) |>
      tidyr::unnest(cells)
  }
  counts <- read_maps(dplyr::filter(maps, prefix == "no_go_count"))
  cells  <- read_maps(dplyr::filter(maps, prefix == "zone")) |>
    dplyr::mutate(value = factor(zone_names[as.character(value)], levels = zone_names))
  # same colours as zone_colours in R/zone_functions.R
  colours <- c(go = "#1a9850", application = "#fee08b", no_go = "#d73027")

  plot_cells(cells, area, crs, basemap = get_basemap(region, area, crs, basemap_dir, provider), alpha = 0.7) +
    ggplot2::facet_grid(ggplot2::vars(Development), ggplot2::vars(species), switch = "y") +
    ggplot2::scale_fill_manual(values = rlang::set_names(colours, zone_names[names(colours)]), drop = FALSE, name = NULL,
                               guide = ggplot2::guide_legend(order = 1)) +
    ggnewscale::new_scale_fill() +
    ggplot2::geom_raster(data = counts, ggplot2::aes(x, y, fill = value), alpha = 0.85) +
    # the counts cover the outline, so draw it again on top
    ggplot2::geom_sf(data = sf::st_transform(area, crs), fill = NA, colour = "white", linewidth = 0.4) +
    ggplot2::scale_fill_gradient(low = "#f3ecfa", high = "#3f007d", name = "No-go species",
                                 limits = c(0, max(counts$value, 1)),
                                 breaks = \(x) unique(round(pretty(x, 4))),
                                 guide  = ggplot2::guide_colourbar(order = 2)) +
    ggplot2::theme(legend.title  = ggplot2::element_text(size = 7),
                   legend.text   = ggplot2::element_text(size = 7),
                   legend.margin = ggplot2::margin(0, 12, 0, 12))
}
