library(targets)
library(tarchetypes)
library(geotargets)
library(crew)

## terra is memory and IO heavy: keep workers low (one per map is plenty) ##
n_workers <- 6

tar_option_set(
  packages = yaml::read_yaml("settings/packages.yaml")$packages,
  controller = crew::crew_controller_local(workers = n_workers),
  garbage_collection = TRUE
)

tars <- yaml::read_yaml("_targets.yaml")
settings <- yaml::read_yaml("settings/scenarios.yaml")

tar_source()

## SDM stores ----
store_sdm  <- tars$envPIA$summarise$store # boundary 1
sdm_stores <- c(
  usg = as.character(store_sdm),
  bp  = as.character(fs::path(store_sdm, "..", "..",
                              "pia__boundary__2__0__50000", "summarise")) # boundary 2
)

keep_use <- NULL # NULL keeps every `use` (assoc, epbc, sdm)

## Coin results ----
results_names <- c(animal = "results_all_animal", plant = "results_all_plant")

# keep only the variants listed under maps: variants in scenarios.yaml
map_variants <- unlist(settings$maps$variants)
stopifnot("maps: variants must include 'baseline' (the coverage report uses it)" =
            "baseline" %in% map_variants)

vuln_results <- read_map_results(results_names, 
                                 tars$coin_build$store, 
                                 map_variants)

# the coverage report is about which tables a species appears in, which does
# not depend on the variant, so it uses the baseline rows only
vuln_results_base <- dplyr::filter(vuln_results, variant == "baseline")

## Pressure table (all species; used by the coverage report) ----
pressure <- tar_read(pressure, store = tars$coin_prep$store)

## Output directory ----
out_dir  <- fs::path(tars$mapsdm$store, "../riskmap_tiff")

## one row per scenario x group x region x map_variant ##
# Named map_variant
# regions come from sdm_stores, because the grid is built before any target runs
grid <- purrr::imap(settings$scenarios, \(by_group, scn) {
  tibble::tibble(scenario = scn, group = names(by_group))
}) |>
  dplyr::bind_rows() |>
  tidyr::crossing(region = names(sdm_stores), map_variant = map_variants)

# test run: test on one coin and a handful of species
# grid <- dplyr::filter(grid, scenario == "wind", group == "animal")

tar_plan(
  
  #### SDM species tables ----
  # tracks the stored summary_table of each region, so a rebuild in either envPIA store makes sdm_tables outdated here
  tar_target(sdm_table_files,
             as.character(fs::path(sdm_stores, "objects", "summary_table")),
             format = "file"),

  tar_target(sdm_tables, {
    sdm_table_files # rerun when either stored table changes
    purrr::map(sdm_stores,
               \(store) targets::tar_read_raw("summary_table", store = store))
  }), # the tibbles are tracked, but the SDM tiffs are not
  
  # check with: dplyr::count(tar_read(sdm_meta), region, use)
  tar_target(sdm_meta, prep_sdm_meta(sdm_tables)),
  
  #### Match scores to SDMs ----
  # one match per variant; adds the `variant` column the maps filter on
  tar_target(vuln_sdm,
             match_by_variant(vuln_results, sdm_meta, map_variants,
                              keep_use = keep_use)),
  tar_target(vuln_sdm_tbl,  vuln_sdm$data),
  tar_target(vuln_sdm_diag, vuln_sdm$diagnostics),   # list named by variant
  
  #### Readiness check ----
  # fails with a readable summary if a grid map has no species or the table lists
  tar_target(vuln_sdm_ok, check_vuln_sdm(vuln_sdm, grid)),
  
  #### Coverage report: where does each scored species drop out? ----
  # check with: dplyr::count(tar_read(coverage_scored), reason)
  # species = scored species only; drop that argument to report on all of pressure
  # matched = baseline rows only, so species are not listed once per variant
  tar_target(coverage_scored,
             report_coverage(pressure,
                             coins = vuln_results_base,
                             final = sdm_tables,
                             sdm_meta = sdm_meta,
                             matched = dplyr::filter(vuln_sdm_tbl, variant == "baseline"),
                             species = vuln_results_base$uCode)),
  tar_target(coverage_scored_csv,
             write_report_csv(coverage_scored,
                              fs::path(out_dir, "coverage_scored.csv")),
             format = "file"),
  
  #### One map per scenario x group x region x map_variant ----
  # each map gets one variant's rows and writes to its own subfolder
  # (riskmap_tiff/baseline, riskmap_tiff/impute), so same-named tiffs from
  # different variants cannot overwrite each other
  tar_map(
    values = grid,
    names  = c(scenario, group, region, map_variant),
    tar_target(
      vuln_map,
      build_vuln_map(dplyr::filter(vuln_sdm_tbl, variant == map_variant),
                     scenario, group, region,
                     out_dir = fs::dir_create(fs::path(out_dir, map_variant)),
                     chunk_size = 100, memfrac = 0.5 / n_workers),
      format = "file"
    )
  )
)
