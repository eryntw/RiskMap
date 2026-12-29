#' Zoning maps of one pilot area: all species (left) and EPBC-listed species only (right)
#'
#' One row per development type, animals and plants merged, on a satellite image.
#' Uses read_cells(), get_basemap() and plot_cells().
#'
#' @param region region code, e.g. "usg"
#' @param area sf polygon of the pilot area
#' @param scenarios named vector: scenario code = label, in the order of the rows
#' @param zone_names named vector: zone code = label (go, application, no_go)
#' @param zone_dir,epbc_dir output folders of 040 and 050
#' @param ref_set,variant reference set and variant to show
#' @param basemap_dir,provider passed to get_basemap()
#' @return ggplot
plot_zones <- function(region, area, scenarios, zone_names, zone_dir, epbc_dir, ref_set, variant, basemap_dir, provider) {
  columns <- c("All species of concern", "EPBC-listed species only")
  maps <- tidyr::expand_grid(scenario = names(scenarios),
                             tibble::tibble(species = factor(columns, levels = columns),
                                            dir     = c(zone_dir, epbc_dir))) |>
    dplyr::mutate(tif = file.path(dir, "tif", paste0("zone_", ref_set, "_", scenario, "_merged_", region, "_", variant, ".tif")),
                  Development = factor(scenarios[scenario], levels = scenarios))
  crs   <- terra::crs(terra::rast(maps$tif[1]))
  cells <- maps |>
    dplyr::mutate(cells = purrr::map(tif, read_cells)) |>
    dplyr::select(Development, species, cells) |>
    tidyr::unnest(cells) |>
    dplyr::mutate(value = factor(zone_names[as.character(value)], levels = zone_names))
  # same colours as zone_colours in R/zone_functions.R
  colours <- c(go = "#1a9850", application = "#fee08b", no_go = "#d73027")

  plot_cells(cells, area, crs, basemap = get_basemap(region, area, crs, basemap_dir, provider), alpha = 0.7) +
    ggplot2::facet_grid(ggplot2::vars(Development), ggplot2::vars(species), switch = "y") +
    ggplot2::scale_fill_manual(values = rlang::set_names(colours, zone_names[names(colours)]), drop = FALSE, name = NULL)
}
