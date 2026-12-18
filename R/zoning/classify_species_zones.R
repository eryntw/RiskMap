#' Apply thresholds to scores
zone_from_score <- function(score, t_yellow, t_red) {
  z <- dplyr::case_when(
    is.na(score) | is.na(t_yellow) | is.na(t_red) ~ NA_character_,
    score >= t_red ~ "no_go",
    score >= t_yellow ~ "application",
    .default = "go"
  )
  factor(z, levels = zone_levels)
}

#' Zone of every real species
#'
#' Steps:
#'   1. drop REF_ rows
#'   2. join the thresholds of the same group x scenario x variant
#'   3. classify; NA score or invalid thresholds -> NA zone
#'   4. re-rank real species (020 ranks also counted the REF_ rows)
#'
#' @param results    results_all_animal and results_all_plant bound together
#' @param thresholds get_zone_thresholds() output
#' 
classify_species_zones <- function(results, thresholds, score_col = "score_vuln") {
  
  species <- split_reference_results(results, score_col)$species
  keys <- c("group", "scenario", "variant")
  
  out <- species |>
    dplyr::select(dplyr::all_of(keys), 
                  dplyr::any_of(c("uCode", "uName")), 
                  score = dplyr::all_of(score_col)) |>
    dplyr::left_join(
      dplyr::select(thresholds,
                    dplyr::all_of(keys), 
                    "t_yellow", "t_red", "valid"),
      by = keys, relationship = "many-to-one") |>
    dplyr::mutate(
      zone = zone_from_score(.data$score, 
                             dplyr::if_else(.data$valid, .data$t_yellow, NA_real_),
                             .data$t_red),
    ) |>
    dplyr::group_by(dplyr::across(dplyr::all_of(keys))) |>
    dplyr::mutate(rank = dplyr::min_rank(dplyr::desc(.data$score))) |>
    dplyr::ungroup()
  
  stopifnot(nrow(out) == nrow(species))   # the join must not add rows
  out
}