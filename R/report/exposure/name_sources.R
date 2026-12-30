#' Name the data source of each rule: one row per rule x source variable
#'
#' @param rules Rule_animal or Rule_plant sheet of ExposureTraits.xlsx
#' @param sources named vector: text at the start of a source variable = name of the source
#' @param other name given to variables that match none of `sources`
#' @param not_scored stressors to leave out
#' @return `rules` in long format, plus Source
name_sources <- function(rules, sources, other, not_scored) {
  rules |>
    dplyr::filter(!coding_type %in% "cross_reference", !Stressor %in% not_scored) |>
    dplyr::mutate(source_var = dplyr::coalesce(dplyr::na_if(source_var, "NA"), "by hand")) |>
    tidyr::separate_longer_delim(source_var, stringr::regex("[;+]")) |>
    dplyr::mutate(source_var = stringr::str_squish(source_var)) |>
    dplyr::filter(source_var != "", !stringr::str_ends(source_var, "_resolved")) |>  # derived from another trait
    dplyr::mutate(Source = purrr::map_chr(source_var, \(x) {
      if (x %in% c("by hand", "defence")) return("Literature, coded by hand")
      hit <- sources[stringr::str_starts(x, stringr::fixed(names(sources)))]
      if (length(hit) > 0) unname(hit[1]) else other
    }))
}
