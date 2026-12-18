## Monte Carlo uncertainty analysis of the scenario coins.
## Reuses the 020 pipeline functions unchanged (via mc_eff_settings() + run_mc_batch()),
## with its own store so 020 and its variants are not touched.
##
## Targets:
##   mc_draws                         - one row per run: options drawn + weight factors (fixed seed)
##   mc_run_<scenario>_<group>_<batch> - batch of runs; stores only uCode + keep_cols per run
##   mc_scores_animal / _plant        - all runs, long table (species x run)
##   mc_failures                      - runs that errored (should be empty)
##   mc_summary_animal / _plant       - per species: runs scored, median and 5-95% of each score and rank
##   mc_convergence                   - odd vs even runs; small differences = enough runs
##
## Zone probabilities are added in 050_zone.R once the threshold rule is settled
## (P(no-go) = share of a species' runs in which it is red).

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
mc_cfg <- check_mc_settings(settings)

# inputs (same objects as 020) -------
coin_p     <- tar_read(coin_p,     store = tars$coin_prep$store)
coin_a     <- tar_read(coin_a,     store = tars$coin_prep$store)
coin_p_imp <- tar_read(coin_p_imp, store = tars$coin_prep$store)
coin_a_imp <- tar_read(coin_a_imp, store = tars$coin_prep$store)

# stressors whose weights are perturbed: children of weight_parent in either group -------
mc_stressors <- union(get_child_codes(coin_a$iMeta, mc_cfg$weight_parent),
                      get_child_codes(coin_p$iMeta, mc_cfg$weight_parent))

# grid: scenario x group x batch -------
mc_grid <- tidyr::expand_grid(
  scenario = names(settings$scenarios),
  group = c("animal", "plant"),
  batch = seq_len(mc_cfg$n_runs / mc_cfg$batch_size),
) |>
  dplyr::mutate(
    base     = rlang::syms(dplyr::if_else(group == "animal", "coin_a", "coin_p")),
    base_imp = rlang::syms(dplyr::if_else(group == "animal", "coin_a_imp", "coin_p_imp")),
  )

# targets -------
mc_batches <- tar_map(
  values = mc_grid,
  names  = c(scenario, group, batch),
  tar_target(mc_run, run_mc_batch(base, base_imp, settings, mc_draws, scenario, group, batch))
)

mc_group <- mc_grid$group

tar_plan(
  tar_target(mc_draws, draw_mc_settings(mc_cfg, mc_stressors)),
  
  mc_batches,
  
  tar_combine(mc_scores_animal, mc_batches[["mc_run"]][mc_group == "animal"],
              command = dplyr::bind_rows(purrr::map(list(!!!.x), "data"))),
  tar_combine(mc_scores_plant, mc_batches[["mc_run"]][mc_group == "plant"],
              command = dplyr::bind_rows(purrr::map(list(!!!.x), "data"))),
  tar_combine(mc_failures, mc_batches[["mc_run"]],
              command = dplyr::bind_rows(purrr::map(list(!!!.x), "diagnostics"))),
  
  tar_target(mc_summary_animal, summarise_mc_scores(mc_scores_animal)),
  tar_target(mc_summary_plant,  summarise_mc_scores(mc_scores_plant)),
  tar_target(mc_convergence,
             dplyr::bind_rows(check_mc_convergence(mc_scores_animal),
                              check_mc_convergence(mc_scores_plant)))
)