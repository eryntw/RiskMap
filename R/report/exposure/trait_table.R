#' Table of the stressor-trait matrix of one species group
#'
#' @param x one element of `trait_rows` in 0021: Branch, Trait, Function, values, first_use, is_repeat
#' @param caption table caption
#' @return gt table, grouped by stressor
trait_table <- function(x, caption) {
  x |>
    dplyr::transmute(
      Branch,
      Trait,
      `What it measures` = dplyr::if_else(is_repeat, paste("As under", tolower(first_use)), Function),
      Values             = dplyr::if_else(is_repeat, paste("As under", tolower(first_use)), values)
    ) |>
    gt::gt(groupname_col = "Branch", caption = caption) |>
    gt::tab_style(gt::cell_text(weight = "bold"), gt::cells_row_groups())
}
