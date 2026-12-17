## apply_scenario ##
# Reads one scenario/group block from settings and builds its inputs
# (drops branches, sets weights) via scenario_inputs().
apply_scenario <- function(inputs, settings, scenario, group,
                           extra_drop = NA_character_) {
  s <- settings$scenarios[[scenario]][[group]]
  if (is.null(s)) {
    stop("No settings for scenario '", scenario, "' and group '", group,
         "' in scenarios.yaml")
  }
  drop    <- unique(c(unlist(s$drop), stats::na.omit(extra_drop)))
  weights <- if (isTRUE(settings$equal_weights)) NULL else unlist(s$weights)
  weights <- weights[!names(weights) %in% drop]   # no weights for dropped branches
  if (!length(weights)) weights <- NULL
  scenario_inputs(inputs, drop = drop, weights = weights)
}

## build_treated_coin ##
# inputs:      list($iMeta, $iData), e.g. coin_p or coin_a
# flags_res:   output of flag_log_transform() on inputs$iData
# level_names: one name per level, indicators first; auto-generated if NULL
build_treated_coin <- function(inputs, flags_res, level_names = NULL) {
  
  iMeta <- prepare_coinr_meta(inputs$iMeta)
  n_lvl <- max(iMeta$Level)
  
  if (is.null(level_names)) {
    level_names <- c("Indicator",
                     if (n_lvl > 2) paste0("Agg_L", 2:(n_lvl - 1)),
                     "Index")
  }
  stopifnot(length(level_names) == n_lvl)
  
  coin <- COINr::new_coin(
    iData       = inputs$iData,
    iMeta       = iMeta,
    level_names = level_names,
    quietly     = TRUE
  )
  
  # only specs for indicators that are in the coin
  ind_codes <- iMeta$iCode[iMeta$Type == "Indicator"]
  specs     <- flags_res$indiv_specs[names(flags_res$indiv_specs) %in% ind_codes]
  
  COINr::Treat(coin, dset = "Raw", indiv_specs = specs)
}

## normalise_scenario ##
normalise_scenario <- function(coin, settings) {
  nm <- settings$normalisation
  COINr::Normalise(
    coin,
    dset         = "Treated",
    global_specs = list(f_n = nm$f_n, f_n_para = list(l_u = unlist(nm$range)))
  )
}

## summarise_na ##
# Proportion of NAs per normalised indicator, highest first.
summarise_na <- function(coin_norm) {
  COINr::get_dset(coin_norm, "Normalised") |>
    dplyr::select(-dplyr::any_of(c("uCode", "uName", "Time"))) |>
    dplyr::summarise(dplyr::across(dplyr::everything(), \(x) mean(is.na(x)))) |>
    tidyr::pivot_longer(dplyr::everything(),
                        names_to = "iCode", values_to = "prop_na") |>
    dplyr::arrange(dplyr::desc(prop_na))
}

## aggregate_scenario ##
aggregate_scenario <- function(coin_norm, settings, group) {
  ag <- settings$aggregation[[group]]
  COINr::Aggregate(coin_norm, dset = "Normalised",
                   f_ag = unlist(ag$f_ag), dat_thresh = ag$dat_thresh)
}

## effective_settings ##
# Baseline settings with one variant's overrides applied. The wrappers below
# read these instead of the raw YAML. Variants not in the YAML (the generated
# leave-one-out ones) have no overrides.
effective_settings <- function(settings, group, variant) {
  v <- settings$variants[[variant]]
  
  # keep only what apply_scenario(), normalise_scenario() and
  # aggregate_scenario() use, so editing the variants block does not
  # change this object (and so does not rebuild the baseline)
  s <- settings[c("scenarios", "normalisation", "aggregation")]
  
  if (!is.null(v$normalisation)) {
    s$normalisation <- utils::modifyList(s$normalisation, v$normalisation)
  }
  if (!is.null(v$aggregation)) {
    s$aggregation[[group]] <- utils::modifyList(s$aggregation[[group]], v$aggregation)
  }
  s$equal_weights <- identical(v$weights, "equal")
  s
}

## run_variant ##
# The whole pipeline for one variant in a single target: only the results
# table is stored, not the intermediate coins.
run_variant <- function(base, settings, scenario, group, variant, extra_drop) {
  eff     <- effective_settings(settings, group, variant)
  inputs  <- apply_scenario(base, eff, scenario, group, extra_drop)
  trans   <- flag_log_transform(inputs$iData)
  treated <- build_treated_coin(inputs, trans)
  norm    <- normalise_scenario(treated, eff)
  agg     <- aggregate_scenario(norm, eff, group)
  scenario_results(agg, inputs, scenario, group, variant = variant)
}