#' Thresholds per group x scenario x variant from the reference species. It turns the reference species' scores in the 020 results into one row of thresholds per species group × scenario × variant, and marks any row that can't be used.
#'
#' Steps:
#'   1. split_reference_results(): REF_ rows -> t_yellow, t_red
#'   2. flag pairs that are missing or not in order (note + valid), instead of stopping,
#'      so one bad variant doesn't block the others
#'
#' @param results results_all_animal and results_all_plant bound together
#' 
get_zone_thresholds <- function(results, score_col = "score_vuln") {
  
  # From ref_species_functions.R
  thr <- split_reference_results(results, score_col)$thresholds
  
  # make sure both cols exist
  for (col in c("t_yellow", "t_red")) 
    if (!col %in% names(thr)) thr[[col]] <- NA_real_
  
  # Flag missing threshold, thresholds in wrong order, or safe (NA)
  thr |>
    dplyr::mutate(
      note = dplyr::case_when(
        is.na(.data$t_yellow) | is.na(.data$t_red) ~ "missing reference score (check REF_ rows in 010 and dat_thresh)",
        .data$t_yellow >= .data$t_red ~ "t_yellow is not below t_red",
        .default = NA_character_
      ),
      valid = is.na(.data$note),
    )
}