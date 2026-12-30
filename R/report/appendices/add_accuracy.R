#' Accuracy of the chosen imputation method of each plant trait
#'
#' Uses the test runs of the chosen method at the missing rate closest to the trait's own, averaged over replicates.
#'
#' @param picks `pick_method_exp` of Trait_impute: trait, method, phylo_model, miss_rate, expand
#' @param runs_cat,runs_num `impute_combined_cat_exp` (kappa) and `impute_combined_num_exp` (nrmse): test runs of
#'   the categorical and numeric traits, for all methods and several missing rates
#' Rating of kappa: Landis and Koch (1977). Rating of NRMSE: rule of thumb used in this
#' report, not from a paper; the ends of the scale (0 = good, around 1 = bad) follow missForest.
#' Kappa near 0 is no better than chance; NRMSE above 1 is worse than using the trait mean.
#'
#' @return `picks` plus measure ("kappa" or "NRMSE"), accuracy and rating
add_accuracy <- function(picks, runs_cat, runs_num) {
  runs <- dplyr::bind_rows(
    dplyr::mutate(runs_cat, measure = "kappa", score = kappa),
    dplyr::mutate(runs_num, measure = "NRMSE", score = nrmse)
  ) |>
    dplyr::select(trait, method, phylo_model, run_rate = miss_rate, measure, score)
  
  accuracy <- picks |>
    # phylo_model is NA except for two_step; a join matches NA with NA
    dplyr::inner_join(runs, by = c("trait", "method", "phylo_model"), relationship = "one-to-many") |>
    dplyr::filter(dplyr::near(abs(run_rate - miss_rate), min(abs(run_rate - miss_rate))), .by = trait) |>
    # two rates can be equally close: keep the higher one, which is the harder test
    dplyr::filter(run_rate == max(run_rate), .by = trait) |>
    dplyr::summarise(accuracy = mean(score, na.rm = TRUE), .by = c(trait, measure))
  
  out <- dplyr::left_join(picks, accuracy, by = "trait")
  no_runs <- out$trait[is.na(out$accuracy)]
  if (length(no_runs) > 0) stop("No test runs for the chosen method of: ", paste(no_runs, collapse = ", "), call. = FALSE)
  
  dplyr::mutate(out, rating = dplyr::case_when(
    measure == "NRMSE" & accuracy <= 0.3 ~ "strong",
    measure == "NRMSE" & accuracy <= 0.6 ~ "moderate",
    measure == "NRMSE" ~ "weak",
    accuracy < 0.2     ~ "slight",
    accuracy < 0.4     ~ "fair",
    accuracy < 0.6     ~ "moderate",
    accuracy <= 0.8    ~ "substantial",
    .default           = "almost perfect"
  ))
}
