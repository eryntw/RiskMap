library(targets)
library(tarchetypes)
library(crew)

tar_option_set(packages = yaml::read_yaml("settings/packages.yaml")$packages,
               controller = crew::crew_controller_local(workers = 50))


# tars -------
tars <- yaml::read_yaml("_targets.yaml")

# tar source -------
tar_source()

# scenario settings ------
settings <- yaml::read_yaml("settings/scenarios.yaml")

# base inputs -------
coin_p <- tar_read(coin_p, store = tars$coin_prep$store)
coin_a <- tar_read(coin_a, store = tars$coin_prep$store)

# alternative inputs for the `impute` variant (built in 010_coin_prep.R) -------
coin_p_imp <- tar_read(coin_p_imp, store = tars$coin_prep$store)
coin_a_imp <- tar_read(coin_a_imp, store = tars$coin_prep$store)

# cheap parity check: same indicator columns and tree in both versions
stopifnot(
  identical(names(coin_p$iData), names(coin_p_imp$iData)),
  identical(names(coin_a$iData), names(coin_a_imp$iData)),
  identical(coin_p$iMeta$iCode,  coin_p_imp$iMeta$iCode),
  identical(coin_a$iMeta$iCode,  coin_a_imp$iMeta$iCode)
)

# grid: scenario x group x variant -------
# build_sensitivity_grid() also adds the `base` column (symbol of coin_a / coin_p)
grid <- build_sensitivity_grid(settings, list(animal = coin_a, plant = coin_p))

# which variants to run now -------
# Stage the sensitivity runs: add names from `variants:` in scenarios.yaml a few
# at a time, to keep the number of new targets (and storage) manageable.
variants_now <- c("baseline", "impute", "agg_arithmetic") # e.g. add "agg_arithmetic", "dat_thresh_067" etc
run_loo <- TRUE # TRUE adds the leave-one-stressor-out variants

grid <- grid |>
  dplyr::filter(variant %in% variants_now |
                  (run_loo & startsWith(variant, "no_")))

stopifnot("baseline must be in the grid" = "baseline" %in% grid$variant)

grid_base <- dplyr::filter(grid, variant == "baseline")
grid_var  <- dplyr::filter(grid, variant != "baseline")

# targets -------

## baseline: full chain, intermediate coins kept ----
mapped_base <- tar_map(
  values = grid_base,
  names  = c(scenario, group, variant),
  
  tar_target(eff,        effective_settings(settings, group, variant)),
  tar_target(inputs,     apply_scenario(base, eff, scenario, group, extra_drop)),
  tar_target(trans,      flag_log_transform(inputs$iData)),
  tar_target(treated,    build_treated_coin(inputs, trans)),
  tar_target(norm,       normalise_scenario(treated, eff)),
  tar_target(na_summary, summarise_na(norm)),
  tar_target(agg,        aggregate_scenario(norm, eff, group)),
  tar_target(results,    scenario_results(agg, inputs, scenario, group,
                                          variant = variant))
)

## variants: whole pipeline in one target, only the results table is stored ----
mapped_var <- if (nrow(grid_var) > 0) {
  tar_map(
    values = grid_var,
    names  = c(scenario, group, variant),
    
    tar_target(results, run_variant(base, settings, scenario, group,
                                    variant, extra_drop))
  )
} else {
  list()
}

# the `results` targets of both sets, in the same order as their grid rows
all_results   <- c(mapped_base[["results"]], mapped_var[["results"]])
results_group <- c(grid_base$group, grid_var$group)

# sensitivity summaries only exist once there are variants to summarise
sens_targets <- if (nrow(grid_var) > 0) {
  list(
    tar_target(sens_animal,
               summarise_variants(results_all_animal,
                                  top_n = settings$sensitivity$top_n)),
    tar_target(sens_plant,
               summarise_variants(results_all_plant,
                                  top_n = settings$sensitivity$top_n))
  )
} else {
  list()
}

tar_plan(
  mapped_base,
  mapped_var,
  
  # all scenarios and variants for each species group
  tar_combine(results_all_animal, all_results[results_group == "animal"],
              command = dplyr::bind_rows(!!!.x)),
  tar_combine(results_all_plant,  all_results[results_group == "plant"],
              command = dplyr::bind_rows(!!!.x)),
  
  # scenario comparison uses the baseline rows only
  tar_target(compare_animal,
             compare_scenarios(dplyr::filter(results_all_animal,
                                             variant == "baseline"))),
  tar_target(compare_plant,
             compare_scenarios(dplyr::filter(results_all_plant,
                                             variant == "baseline"))),
  
  sens_targets
)