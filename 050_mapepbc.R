## Vulnerability and zone maps for EPBC-listed (threatened) species only. Runs after 040.
## Reuses the matched score/SDM table from 030, so species scores are identical to the all-species maps (per variant), and the species zones from 040, so EPBC zones are judged by exactly the same reference species and risk matrix as the all-species zones. The maps show the zoning that EPBC species alone would trigger.
##
##   epbc_sdm / epbc_sdm_tbl   030's score/SDM table filtered to EPBC-listed species
##   epbc_coverage(_csv)       where each EPBC species drops out (baseline only)
##   epbc_map_*                vulnerability map per scenario x group x region x variant
##                             (riskmap_tiff_epbc/<variant>/)
##   epbc_zone_sdm_*           the EPBC species on one zone map set: SDM path and final zone code (1-3)
##   epbc_zone_tifs_*          zone map per group + merged map, per scenario x region x variant x ref_set (<zoning out_folder>_epbc/tif/); like 040's maps, each pixel takes the most restrictive final zone (risk matrix) among the EPBC species predicted there
##   epbc_zone_species         040's species zones for EPBC-listed species
##   epbc_zone_area            area and share of each zone in every EPBC zone map
##   epbc_zone_csv             EPBC species zones and zone areas as csv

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

## Settings shared with 030 and 040 ----
map_variants <- unlist(settings$maps$variants)
zoning <- settings$zoning
groups <- unlist(zoning$groups)
regions <- unlist(zoning$regions)
ref_sets <- unlist(zoning$ref_sets)

## Inputs ----
# vuln_sdm_tbl from 030: one set of rows per map variant (column `variant`)
vuln_sdm_all <- tar_read(vuln_sdm_tbl, store = tars$mapsdm$store)
stopifnot("re-run 030 first: vuln_sdm_tbl has no variant column" =
            "variant" %in% names(vuln_sdm_all))

# epbc_status: 0 = not listed, non-zero = EPBC listed
pressure <- tar_read(pressure, store = tars$coin_prep$store)

# zone thresholds and species zones from 040 (same reference species as the all-species zones)
zone_thresholds <- tar_read(zone_thresholds, store = tars$zone$store)
zone_species    <- tar_read(zone_species,    store = tars$zone$store)
stopifnot("re-run 040 first: zone_thresholds has no ref_set column" =
            "ref_set" %in% names(zone_thresholds))

## Inputs for the coverage report ----
# both are targets in 030, so the SDM stores are only named there
sdm_tables <- tar_read(sdm_tables, store = tars$mapsdm$store)   # list named by region (usg, bp)
sdm_meta   <- tar_read(sdm_meta,   store = tars$mapsdm$store)
stopifnot("zoning$regions must match the names of sdm_tables" = all(regions %in% names(sdm_tables)))

# coverage report: baseline only (species presence does not depend on variant)
results_names <- c(animal = "results_all_animal", plant = "results_all_plant")

vuln_results_base <- read_map_results(results_names, tars$coin_build$store, "baseline")
vuln_sdm_base     <- dplyr::filter(vuln_sdm_all, variant == "baseline")

## Output directories ----
# vulnerability maps: separate folder so the all-species tiffs from 030 are not overwritten
out_dir <- fs::path_norm(fs::path(tars$mapsdm$store, "..", "riskmap_tiff_epbc"))
# zone maps: next to 040's zone folder, with an _epbc suffix (e.g. riskmap_tiff_zone_epbc)
zone_out_dir <- fs::path_norm(fs::path(tars$mapsdm$store, "..", paste0(zoning$out_folder, "_epbc")))

## Grids ----
## vulnerability maps: one per scenario x group x region x map_variant
grid <- purrr::imap(settings$scenarios, \(by_group, scn) {
  tibble::tibble(scenario = scn, group = names(by_group))
}) |>
  dplyr::bind_rows() |>
  dplyr::filter(group %in% groups) |>
  tidyr::crossing(region = regions, map_variant = map_variants)

## zone maps: one set per scenario x region x variant x ref_set; `epbc_tifs` holds the
## names of that set's epbc_map_* targets (one per group, in the order of `groups`), so targets tracks them as dependencies
zone_grid <- tidyr::expand_grid(
  scenario = unique(grid$scenario),
  region   = regions,
  variant  = map_variants,
  ref_set  = ref_sets,
) |>
  dplyr::mutate(epbc_tifs = purrr::pmap(list(scenario, region, variant), \(s, r, v) {
    as.call(c(quote(c), rlang::syms(paste("epbc_map", s, groups, r, v, sep = "_"))))
  }))

# test run
# grid <- dplyr::filter(grid, scenario == "wind")
# zone_grid <- dplyr::filter(zone_grid, scenario == "wind")

## EPBC-listed species codes (pressure: sa_taxa with spaces; zone_species: uCode with "_") ##
epbc_ucodes <- pressure |>
  dplyr::filter(!is.na(epbc_status), epbc_status != 0) |>
  dplyr::pull(sa_taxa) |>
  stringr::str_squish() |>
  stringr::str_replace_all(" ", "_") |>
  unique()

## EPBC zone maps (defined outside tar_plan so epbc_zone_area can combine them) ----
epbc_zone_maps <- tar_map(
  values = zone_grid,
  names  = c(scenario, region, variant, ref_set),
  
  # EPBC species on this map set, with SDM path and final zone (risk matrix) as a code
  tar_target(
    epbc_zone_sdm,
    zone_sdm_rows(epbc_sdm_tbl, zone_species, zone_thresholds,
                  scenario, region, variant, ref_set)
  ),
  
  # epbc_tifs only checks the grid and triggers a redraw when the EPBC maps change
  tar_target(
    epbc_zone_tifs,
    make_zone_maps(epbc_zone_sdm, epbc_tifs, groups,
                   scenario, region, variant, ref_set, zone_out_dir,
                   chunk_size = 100, memfrac = 0.5 / n_workers),
    format = "file"
  )
)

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
  
  #### Vulnerability maps: one per scenario x group x region x map_variant ----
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
  ),
  
  #### Zone maps from 040's species zones (risk matrix) ----
  epbc_zone_maps,
  
  # zone areas for every EPBC zone map
  tar_combine(epbc_zone_area, epbc_zone_maps[["epbc_zone_tifs"]],
              command =
                purrr::map(c(!!!.x), summarise_zone_area) |>
                purrr::list_rbind()),
  
  #### EPBC species zones (from 040, every ref_set) ----
  tar_target(epbc_zone_species,
             dplyr::filter(zone_species, uCode %in% epbc_ucodes)),
  
  tar_target(
    epbc_zone_csv,
    write_zone_tables(list(epbc_zone_species = epbc_zone_species,
                           epbc_zone_area = epbc_zone_area),
                      zone_out_dir),
    format = "file"
  )
)
