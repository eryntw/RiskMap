## Zoning: go (green) / application (yellow) / no-go (red), per species group, then merged.
## Separate project from 020: reads results_all_animal / results_all_plant from tars$coin_build$store.
## results_020 is a global object, so targets re-checks it on every run and reruns the zone
## targets when 020's results change.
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
##   zone_tifs_*      zone map per group + merged map (most restrictive zone per pixel), per ref_set. *NOTE: these classify the 030 vulnerability maps, so they show zone_vuln, not yet the risk matrix (see zone_species for that)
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
  
  # zone map per group + merged map (most restrictive zone per pixel);
  # uses the vulnerability thresholds (branch == "vuln")
  tar_target(
    zone_tifs,
    make_zone_maps(vuln_tifs, unlist(zoning$groups), zone_thresholds,
                   scenario, region, variant, ref_set, zoning$out_dir),
    format = "file"
  )
)

## 020 results (REF_ rows included; they become the thresholds) ------
results_020 <-
  dplyr::bind_rows(tar_read(results_all_animal, store = store_020),
                   tar_read(results_all_plant,  store = store_020))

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