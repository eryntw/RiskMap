#' Table of the scores and zone ratings of every mapped species, shaded by what drives the zone
#'
#' @param x one row per species x development type: Group, Species, `Common name`, Area, EPBC, Vuln., Pressure,
#'   Development (factor), result (exposure score and zone letter) and
#'   lead ("exposure", "pressure" or "both": the stricter component)
#' @param colours named vector: cell colour when "exposure" or "pressure" leads; "both" is not shaded
#' @param caption table caption
#' @return gt table, grouped by species group
species_table <- function(x, colours, caption) {
  developments <- levels(x$Development)
  wide <- x |>
    tidyr::pivot_wider(names_from = Development, values_from = c(result, lead), names_sort = TRUE) |>
    dplyr::arrange(Group, Species)
  
  tbl <- wide |>
    dplyr::select(-dplyr::starts_with("lead_")) |>
    dplyr::rename_with(\(n) stringr::str_remove(n, "^result_")) |>
    gt::gt(groupname_col = "Group", caption = caption) |>
    gt::sub_missing(missing_text = "\u2013") |>
    gt::tab_style(gt::cell_text(weight = "bold"), gt::cells_row_groups()) |>
    gt::tab_style(gt::cell_text(style = "italic"), gt::cells_body(columns = Species)) |>
    gt::cols_align("right", columns = c(Vuln., Pressure, dplyr::all_of(developments)))
  
  ## shade each development cell by the component that leads ##
  shading <- tidyr::expand_grid(development = developments, component = names(colours))
  purrr::reduce2(shading$development, shading$component, \(tbl, dev, comp) {
    rows <- which(wide[[paste0("lead_", dev)]] == comp)
    if (length(rows) == 0) return(tbl)
    gt::tab_style(tbl, gt::cell_fill(color = colours[[comp]]), gt::cells_body(columns = dplyr::all_of(dev), rows = rows))
  }, .init = tbl)
}
