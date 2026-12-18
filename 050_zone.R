## Zoning: go (green) / application (yellow) / no-go (red), per species group, then merged.
## Separate project from 020: reads results_all_animal / results_all_plant from tars$coin_build$store
## (tracked through their stored files, so a 020 rebuild reruns 050).
##
##   zone_thresholds  t_yellow / t_red per group x scenario x variant (reference species scores)
##   zone_species     every real species classified against its own coin's thresholds
##   vuln_tifs_*      030 maps for one scenario x region x variant (file targets)
##   zone_tifs_*      zone map per group + merged map (most restrictive zone per pixel)
##   zone_area        area and share of each zone in every map
##   zone_csv         thresholds, species zones and areas as csv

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

## one map set per scenario x region x variant mapped in 030 (settings$maps$variants) ##
zone_values <- tidyr::expand_grid(
  scenario = names(settings$scenarios),
  region   = unlist(zoning$regions),
  variant  = unlist(settings$maps$variants),
)

## zone maps (defined outside tar_plan so zone_area can combine them) ------
zone_maps <- tar_map(
  values = zone_values,
  
  # 030 maps for one scenario x region x variant (file targets)
  tar_target(
    vuln_tifs,
    purrr::map_chr(unlist(zoning$groups),
                   \(g) locate_vuln_tif(zoning, scenario,
                                        g, region, variant)),
    format = "file"
  ),
  
  # zone map per group + merged map (most restrictive zone per pixel)
  tar_target(
    zone_tifs,
    make_zone_maps(vuln_tifs, unlist(zoning$groups), zone_thresholds,
                   scenario, region, variant, zoning$out_dir),
    format = "file"
  )
)

## 020 results ------
results_020 <- 
  dplyr::bind_rows(tar_read(results_all_animal, store = store_020),
                   tar_read(results_all_plant,  store = store_020))

tar_plan(
  
  ## zone targets ------
  # t_yellow / t_red per group, scenario and variant
  tar_target(zone_thresholds, get_zone_thresholds(results_020)),
  
  # every real species classified
  tar_target(zone_species, classify_species_zones(results_020, zone_thresholds)),
  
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
                           zone_area = zone_area),
                      zoning$out_dir),
    format = "file"
  )
)