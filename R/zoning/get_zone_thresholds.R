#' Thresholds per group x scenario x variant x reference set x branch from the reference species.
#' It turns the reference species' scores in the 020 results into one row of thresholds
#' per species group x scenario x variant x ref_set x branch, and marks any row that can't be used.
#'
#' Branches: the final vulnerability score (vuln) and its two parts (exposure, status).
#' The zoning rule (classify_species_zones()) judges Exposure and Status separately, each
#' against its own reference scores, so each needs its own thresholds.
#'
#' Steps:
#'   1. split_reference_results() per score column: REF_ rows -> t_yellow, t_red
#'   2. stack the branches with a `branch` column
#'   3. flag pairs that are missing or not in order (note + valid), instead of stopping,
#'      so one bad variant doesn't block the others
#'
#' @param results    results_all_animal and results_all_plant bound together
#' @param score_cols named vector: branch name = score column in results
#'
get_zone_thresholds <- function(results,
                                score_cols = c(vuln     = "score_vuln",
                                               exposure = "score_exposure",
                                               status   = "score_status")) {
  
  # From ref_species_functions.R: one threshold table per branch, stacked
  thr <- purrr::imap(score_cols, \(col, branch) {
    t <- split_reference_results(results, col)$thresholds
    
    # make sure both cols exist
    for (z in c("t_yellow", "t_red"))
      if (!z %in% names(t)) t[[z]] <- NA_real_
    
    dplyr::mutate(t, branch = branch, .after = "variant")
  }) |>
    purrr::list_rbind()
  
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
