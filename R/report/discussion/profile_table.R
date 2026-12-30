#' Table of the traits behind the exposure scores of the profiled species
#'
#' Uses trait_label().
#'
#' @param profiles profile_species() output of all species, row-bound, with Species (factor, common
#'   name) and uCode
#' @param coin coin of the group from 010; iData holds the trait values before normalisation
#' @param trait_values data/report_trait_values.csv for this group (iCode, values)
#' @param caption table caption
#' @return gt table, grouped by stressor
profile_table <- function(profiles, coin, trait_values, caption) {
  profiles |>
    dplyr::filter(component == "exposure") |>
    dplyr::mutate(
      Value  = purrr::map2_chr(uCode, iCode, \(u, i) trait_label(u, i, coin, trait_values)),
      cell   = paste0(Value, " (", sprintf("%.1f", points), ")"),
      # stressors in the order of the figure
      order  = -ave(branch_points, branch, FUN = mean)
    ) |>
    dplyr::arrange(order) |>
    tidyr::pivot_wider(id_cols = c(Branch, Trait), names_from = Species, values_from = cell, values_fill = "\u2013") |>
    gt::gt(groupname_col = "Branch", caption = caption) |>
    gt::tab_style(gt::cell_text(weight = "bold"), gt::cells_row_groups())
}
