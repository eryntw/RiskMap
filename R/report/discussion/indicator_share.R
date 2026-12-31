#' Share of the exposure and pressure scores that each indicator holds by design
#'
#' Every parent splits its share over its children: by the weights in scenarios.yaml for stressors,
#' equally below that. An indicator used under several stressors gets the sum of its shares.
#' The shares are for a species with complete data; where a value is missing, the other indicators
#' in the same group take over its share. They do not show how much an indicator varies among species.
#'
#' @param coin coin from 010 (iData = species x indicators, iMeta = structure of the indicator)
#' @param scenario settings of one scenario and species group, from scenarios.yaml (drop, weights)
#' @return tibble with one row per indicator: component, iCode (without the suffix for a second use),
#'   Indicator, branches (stressors or pressure groups it is used under, as a list), n_uses, share (%)
indicator_share <- function(coin, scenario) {
  meta <- coin$iMeta
  drop <- as.character(unlist(scenario$drop))
  
  # children that are scored: indicators with data, or groups that contain one
  is_scored <- function(code) {
    if (code %in% drop) return(FALSE)
    kids <- meta$iCode[meta$Parent %in% code]
    if (length(kids) == 0) code %in% names(coin$iData) else any(purrr::map_lgl(kids, is_scored))
  }
  children <- function(code) purrr::keep(meta$iCode[meta$Parent %in% code], is_scored)
  
  # walk down from a group, handing its share to its children
  split_share <- function(code, share, weights = list()) {
    kids <- children(code)
    if (length(kids) == 0) return(tibble::tibble(iCode = code, share = share))
    w <- purrr::map_dbl(kids, \(x) as.numeric(purrr::pluck(weights, x, .default = 1)))
    purrr::map2(kids, share * w / sum(w), split_share) |> dplyr::bind_rows()
  }
  
  one_component <- function(component) {
    branches <- children(component)
    w <- purrr::map_dbl(branches, \(x) as.numeric(purrr::pluck(scenario$weights, x, .default = 1)))
    purrr::map2(branches, 100 * w / sum(w), \(b, s) {
      dplyr::mutate(split_share(b, s), branch = meta$iName[match(b, meta$iCode)])
    }) |>
      dplyr::bind_rows() |>
      dplyr::mutate(component = component)
  }
  
  out <- purrr::map(c("exposure", "status"), one_component) |>
    dplyr::bind_rows() |>
    # an indicator used under a second stressor has a suffix in the coins, as in 0021
    dplyr::mutate(iCode = stringr::str_remove(iCode, "_(ias|frag|po)$")) |>
    dplyr::summarise(branches = list(unique(branch)), n_uses = dplyr::n(), share = sum(share),
                     .by = c(component, iCode)) |>
    dplyr::mutate(Indicator = meta$iName[match(iCode, meta$iCode)], .after = iCode)
  totals <- tapply(out$share, out$component, sum)
  stopifnot("the shares of the indicators do not add up to 100%" = all(abs(totals - 100) < 1e-6))
  out
}
