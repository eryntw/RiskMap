#' Reasons for linking each trait to its stressor, one row per stressor x trait
#'
#' @param sheet sheet of ExposureTraits.xlsx with a Justification column: "Exposure_animal" or "Exposure_plant"
#' @param traits_xlsx path of ExposureTraits.xlsx
#' @param not_scored stressors to leave out
#' @return tibble with Stressor, Trait and Justification
read_justifications <- function(sheet, traits_xlsx, not_scored) {
  readxl::read_excel(traits_xlsx, sheet = sheet) |>
    # merged cells: only the first row of a trait has its name
    tidyr::fill(Stressor) |>
    dplyr::filter(!is.na(Trait), !Stressor %in% not_scored, Trait != "Aspect ratio") |>  # not scored
    dplyr::mutate(
      # two traits can share one merged justification
      Justification = dplyr::coalesce(Justification, paste("As for", tolower(dplyr::lag(Trait)))),
      # drop notes on the calculation, which start with "*"
      Justification = stringr::str_squish(stringr::str_remove(Justification, "(?s)\\n\\*.*$"))
    ) |>
    dplyr::select(Stressor, Trait, Justification)
}
