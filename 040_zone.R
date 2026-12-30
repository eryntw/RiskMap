## Zoning: go (green) / application (yellow) / no-go (red), per species group, then merged.
## Separate project from 020: reads results_all_animal / results_all_plant from tars$coin_build$store,
## and the matched score/SDM table (vuln_sdm_tbl) from 030's store.
## results_020 and vuln_sdm_all are global objects, so targets re-checks them on every run and
## reruns the zone targets when 020's or 030's results change.
##
##   zone_thresholds  t_yellow / t_red per group x scenario x variant x ref_set x branch
##                    (branch = vuln, exposure, status; reference species scores; every
##                    reference set in data/reference_profiles.csv)
##   zone_species     every real species x ref_set (zoning: ref_sets:): zone per branch,
##                    final zone read from the risk
##                    matrix (Exposure zone x Status zone, settings zoning: risk_matrix:),
##                    and the driver (exposure / status / both); the averaged zone_vuln is
##                    kept for comparison
##   vuln_tifs_*      030 maps for one scenario x region x variant (file targets)
##   zone_sdm_*       the species on one zone map set: SDM path and final zone code (1-3)
##   zone_tifs_*      zone map per group + merged map, per ref_set: each pixel takes the most
##                    restrictive final zone (risk matrix) among the species predicted there
##   no_go_count_*    number of no-go species per pixel, for the final maps only (impute, first
##                    ref_set); shown next to the zoning maps in the report
##   zone_area        area and share of each zone in every map
##   zone_csv         thresholds, species zones, areas and the risk matrix used, as csv

library(targets)
library(tarchetypes)
library(crew)

## terra is memory and IO heavy: keep workers low (one per map is plenty) ##
n_workers <- 6

tar_option_set(
  packages = yaml::read_yaml("settings/packages.yaml")$packages,
  controller = crew::crew_controller_local(workers = n_workers),
  garbage_collection = TRUE
)

settings <- yaml::read_yaml("settings/scenarios.yaml")
tars     <- yaml::read_yaml("_targets.yaml")

tar_source()

## 020 store ##
store_020 <- tars$coin_build$store

## zoning settings; 030 maps live in riskmap_tiff/<variant>/ next to the mapsdm store ##
zoning <- settings$zoning
zoning$map_dir <- fs::path(tars$mapsdm$store, "..", "riskmap_tiff", "{variant}")
## outputs go next to riskmap_tiff and riskmap_tiff_epbc ##
zoning$out_dir <- fs::path_norm(fs::path(tars$mapsdm$store, "..", zoning$out_folder))

## one map set per scenario x region x variant mapped in 030 (settings$maps$variants)
## x reference set (zoning$ref_sets; the first is the main one) ##
zone_values <- tidyr::expand_grid(
  scenario = names(settings$scenarios),
  region   = unlist(zoning$regions),
  variant  = unlist(settings$maps$variants),
  ref_set  = unlist(zoning$ref_sets),
)

## zone maps (defined outside tar_plan so zone_area can combine them) ------
zone_maps <- tar_map(
  values = zone_values,
  
  # 030 maps for one scenario x region x variant (file targets; the same files for every ref_set)
  tar_target(
    vuln_tifs,
    purrr::map_chr(unlist(zoning$groups),
                   \(g) locate_vuln_tif(zoning, scenario,
                                        g, region, variant)),
    format = "file"
  ),
  
  # species on this map set, with SDM path and final zone (risk matrix) as a code
  tar_target(
    zone_sdm,
    zone_sdm_rows(vuln_sdm_all, zone_species, zone_thresholds,
                  scenario, region, variant, ref_set)
  ),
  
  # zone map per group + merged map (most restrictive zone per pixel);
  # vuln_tifs only checks the grid and triggers a redraw when 030's maps change
  tar_target(
    zone_tifs,
    make_zone_maps(zone_sdm, vuln_tifs, unlist(zoning$groups),
                   scenario, region, variant, ref_set, zoning$out_dir,
                   chunk_size = 100, memfrac = 0.5 / n_workers),
    format = "file"
  )
)

## number of no-go species per pixel, only for the maps shown in the report ------
# zone_sdm and zone_tifs hold the names of the matching targets of zone_maps, so targets
# tracks them as dependencies
count_values <- zone_values |>
  dplyr::filter(variant == "impute", ref_set == unlist(zoning$ref_sets)[1]) |>
  dplyr::mutate(
    set       = paste(scenario, region, variant, ref_set, sep = "_"),
    zone_sdm  = rlang::syms(paste0("zone_sdm_", set)),
    zone_tifs = rlang::syms(paste0("zone_tifs_", set))
  )
stopifnot("maps: variants has no impute variant" = nrow(count_values) > 0)

count_maps <- tar_map(
  values = count_values,
  names  = set,
  tar_target(
    no_go_count,
    count_no_go_species(zone_sdm, zone_tifs, scenario, region, variant, ref_set, zoning$out_dir,
                        chunk_size = 100, memfrac = 0.5 / n_workers),
    format = "file"
  )
)

## 020 results (REF_ rows included; they become the thresholds) ------
results_020 <-
  dplyr::bind_rows(tar_read(results_all_animal, store = store_020),
                   tar_read(results_all_plant,  store = store_020))

## 030 species x SDM table: one set of rows per map variant (column `variant`) ------
vuln_sdm_all <- tar_read(vuln_sdm_tbl, store = tars$mapsdm$store)
stopifnot("re-run 030 first: vuln_sdm_tbl has no variant column" =
            "variant" %in% names(vuln_sdm_all))

tar_plan(
  
  ## zone targets ------
  # t_yellow / t_red per group, scenario, variant, ref_set and branch (vuln, exposure, status)
  tar_target(zone_thresholds, get_zone_thresholds(results_020)),
  
  # every real species: zone per branch, final zone from the risk matrix, and driver
  tar_target(zone_species,
             classify_species_zones(results_020, zone_thresholds, zoning$risk_matrix,
                                    ref_sets = unlist(zoning$ref_sets))),
  
  ## zone maps ------
  zone_maps,
  
  # number of no-go species per pixel
  count_maps,
  
  # zone areas for every map
  tar_combine(zone_area, zone_maps[["zone_tifs"]],
              command =
                purrr::map(c(!!!.x), summarise_zone_area) |>
                purrr::list_rbind()),
  
  tar_target(
    zone_csv,
    write_zone_tables(list(zone_thresholds = zone_thresholds,
                           zone_species = zone_species,
                           zone_area = zone_area,
                           zone_risk_matrix = risk_matrix_long(zoning$risk_matrix)),
                      zoning$out_dir),
    format = "file"
  )
)
