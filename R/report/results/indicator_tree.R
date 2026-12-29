#' Hierarchy of a set of indicators, in the form that COINr can draw
#'
#' COINr needs every indicator at the lowest level, so shorter paths are extended with extra
#' boxes (real = FALSE), which plot_hierarchy() makes invisible. Uses indicator_path().
#'
#' @param codes iCodes of the indicators to show
#' @param meta iMeta table of the coin, with iCode, iName and Parent
#' @return tibble with one row per box: the iMeta columns that COINr needs, and real. Weight is
#'   the number of indicators in the box, so that every name fits when the chart is drawn
indicator_tree <- function(codes, meta) {
  paths <- purrr::map(rlang::set_names(codes), \(x) indicator_path(x, meta))
  depth <- max(lengths(paths))

  purrr::imap(paths, \(x, leaf) {
    n_extra <- depth - length(x)
    if (n_extra > 0) {
      x <- c(x[-length(x)], paste0("box_", leaf), if (n_extra > 1) paste0("pad", seq_len(n_extra - 1), "_", leaf), leaf)
    }
    tibble::tibble(iCode = x, Parent = c(NA, x[-depth]), Level = depth:1,
                   real  = c(rep(TRUE, depth - n_extra), rep(FALSE, n_extra)))
  }) |>
    dplyr::bind_rows() |>
    dplyr::summarise(Weight = dplyr::n(), .by = c(iCode, Parent, Level, real)) |>
    dplyr::mutate(
      iName     = meta$iName[match(stringr::str_remove(iCode, "^box_"), meta$iCode)],
      iName     = dplyr::if_else(real, iName, ""),
      Direction = 1,  # not shown in the chart
      Type      = dplyr::if_else(Level == 1, "Indicator", "Aggregate")
    )
}
