#' Indicators under one component, labelled with the branch they belong to
#'
#' Used in 0021_exposure_indicator.Rmd and 0022_pressure_indicator.Rmd.
#'
#' @param coin coin from 010_coin_prep.R (iData = species x indicators, iMeta = structure of the indicator)
#' @param component iCode of the component: "exposure" or "status" (pressure)
#' @return iMeta rows of the scored indicators, plus branch (iCode), Branch (name) and
#'   with_data (share of taxa with a value, %)
list_indicators <- function(coin, component) {
  meta <- coin$iMeta
  taxa <- dplyr::filter(coin$iData, !startsWith(uCode, "REF_"))  # reference species are not real taxa

  # climb from an indicator to the branch directly under the component
  find_branch <- function(code) {
    parent <- meta$Parent[match(code, meta$iCode)]
    if (is.na(parent)) return(NA_character_)
    if (parent == component) return(code)
    find_branch(parent)
  }

  meta |>
    dplyr::filter(iCode %in% names(coin$iData)) |>  # only what is scored
    dplyr::mutate(
      branch    = purrr::map_chr(iCode, find_branch),
      Branch    = meta$iName[match(branch, meta$iCode)],
      with_data = purrr::map_dbl(iCode, \(x) 100 * mean(!is.na(taxa[[x]])))
    ) |>
    dplyr::filter(!is.na(branch)) |>
    dplyr::arrange(match(branch, meta$iCode))
}
