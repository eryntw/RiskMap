## Vulnerability maps for EPBC-listed species only.
## Reuses the matched score/SDM table from 030, so species scores are identical
## to the all-species maps (per variant).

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

## Inputs ----
# vuln_sdm_tbl from 030 now holds one set of rows per map variant
# (column `variant`); same variant list as 030
map_variants <- unlist(settings$maps$variants)
vuln_sdm_all <- tar_read(vuln_sdm_tbl, store = tars$mapsdm$store)
stopifnot("re-run 030 first: vuln_sdm_tbl has no variant column" =
            "variant" %in% names(vuln_sdm_all))

# epbc_status: 0 = not listed, non-zero = EPBC listed
pressure <- tar_read(pressure, store = tars$coin_prep$store)

## Inputs for the coverage report ----
store_sdm <- tars$envPIA$summarise$store # boundary 1
sdm_tables <- list(
  usg = tar_read(summary_table, store = store_sdm),
  bp  = tar_read(summary_table, store = fs::path(store_sdm, "..", "..",
                                                 "pia__boundary__2__0__50000/summarise"))
)
sdm_meta <- prep_sdm_meta(sdm_tables)

# coverage report: baseline only (species presence does not depend on variant)
results_names <- c(animal = "results_all_animal", plant = "results_all_plant")

vuln_results_base <- read_map_results(results_names, tars$coin_build$store, "baseline")
vuln_sdm_base     <- dplyr::filter(vuln_sdm_all, variant == "baseline")

## Output directory ----
# separate folder so the all-species tiffs from 030 are not overwritten
out_dir <- fs::path(tars$mapsdm$store, "../riskmap_tiff_epbc")

## one row per scenario x group x region x map_variant ##
grid <- purrr::imap(settings$scenarios, \(by_group, scn) {
  tibble::tibble(scenario = scn, group = names(by_group))
}) |>
  dplyr::bind_rows() |>
  tidyr::crossing(region = c("usg", "bp"), # same names as sdm_tables in 030
                  map_variant = map_variants)

# test run
# grid <- dplyr::filter(grid, scenario == "wind", group == "animal")

# ---------------------------------------------

tar_plan(
  
  #### EPBC subset ----
  # all variants filtered together: the EPBC rule is the same for every variant
  tar_target(epbc_sdm, filter_epbc_sdm(vuln_sdm_all, pressure)),
  tar_target(epbc_sdm_tbl, {
    # guard in case filter_epbc_sdm() drops or merges variant rows
    stopifnot("filter_epbc_sdm() dropped the variant column" =
                "variant" %in% names(epbc_sdm$data))
    epbc_sdm$data
  }),
  tar_target(epbc_sdm_diag, epbc_sdm$diagnostics),
  
  #### Coverage report: where does each EPBC species drop out? ----
  # check with: dplyr::count(tar_read(epbc_coverage), reason)
  # baseline rows only, so species are not listed once per variant
  tar_target(epbc_coverage,
             report_coverage(pressure,
                             coins = vuln_results_base,
                             final = sdm_tables,
                             sdm_meta = sdm_meta,
                             matched = vuln_sdm_base,
                             mapped = dplyr::filter(epbc_sdm_tbl, variant == "baseline"),
                             species = list_epbc_taxa(pressure))),
  tar_target(epbc_coverage_csv,
             write_report_csv(epbc_coverage,
                              fs::path(out_dir, "epbc_coverage.csv")),
             format = "file"),
  
  #### One map per scenario x group x region x map_variant ----
  # one variant's rows per map, own subfolder per variant
  tar_map(
    values = grid,
    names  = c(scenario, group, region, map_variant),
    tar_target(
      epbc_map,
      build_vuln_map(dplyr::filter(epbc_sdm_tbl, variant == map_variant),
                     scenario, group, region,
                     out_dir = fs::dir_create(fs::path(out_dir, map_variant)),
                     chunk_size = 100, memfrac = 0.5 / n_workers),
      format = "file"
    )
  )
)