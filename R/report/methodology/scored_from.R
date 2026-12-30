#' What a component is scored from, e.g. "Conservation status; range size"
#'
#' Lists only the branches with at least one indicator that is in the coins.
#'
#' @param parent iCode of the component, e.g. "status" (pressure)
#' @param imetas list of iMeta tables (animal, plant)
#' @param coins list of coins from 010_coin_prep.R, in the same order
#' @return one string
scored_from <- function(parent, imetas, coins) {
  purrr::map2(imetas, coins, \(imeta, coin) {
    branches <- dplyr::filter(imeta, Parent == parent)
    in_coin  <- purrr::map_lgl(branches$iCode, \(b) {
      # a branch is either an indicator itself or a group of children
      any(c(b, imeta$iCode[imeta$Parent %in% b]) %in% names(coin$iData))
    })
    branches$iName[in_coin]
  }) |>
    unlist() |>
    unique() |>
    tolower() |>
    paste(collapse = "; ") |>
    stringr::str_to_sentence() |>
    # names that keep their capitals
    stringr::str_replace_all(c("\\bsa\\b" = "SA", "\\bSa\\b" = "SA"))
}
