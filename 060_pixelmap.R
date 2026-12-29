## Which species is behind each pixel? Runs after 030 and 040; changes none of their outputs.
##
##   species_id        one number per species, the same on every map
##   top_species_*     raster of the species that sets each pixel of a vulnerability map, and a
##                     lookup csv (species, score, area where it has the highest score), per
##                     scenario x group x region (riskmap_tiff_species/)
##   web_presence_*    coarser presence layers for the clickable map, per region
##   pixel_map_*       clickable map, per region: read it in the HTML report
##   pixel_map_html_*  the same map as a single html file, to open or send on its own
##
## List every species at a point (at the console, full 30 m resolution):
##   tbl <- tar_read(vuln_sdm_tbl, store = tars$mapsdm$store)
##   species_at_point(137.5, -32.4, tbl, scenario = "wind")

library(targets)
library(tarchetypes)
library(crew)

## terra is memory and IO heavy: keep workers low ##
n_workers <- 6

tar_option_set(
  packages = yaml::read_yaml("settings/packages.yaml")$packages,
  controller = crew::crew_controller_local(workers = n_workers),
  garbage_collection = TRUE
)

settings <- yaml::read_yaml("settings/scenarios.yaml")
tars     <- yaml::read_yaml("_targets.yaml")

tar_source()

## Settings ----
map_variant <- "impute"   # the variant used for the final maps
web_fact    <- 10         # clickable map: 30 m pixels per side of one cell (10 = 300 m)
# names shown in the clickable map
scenario_labels <- c(wind = "Wind farm", 
                     solar = "Solar farm", 
                     mine = "Critical mineral mine")

zoning <- settings$zoning
zoning$map_dir <- fs::path(tars$mapsdm$store, "..", "riskmap_tiff", "{variant}")
main_ref_set <- unlist(zoning$ref_sets)[1]   # the first reference set is the main one
out_dir <- fs::path_norm(fs::path(tars$mapsdm$store, "..", "riskmap_tiff_species"))

stopifnot("map_variant is not one of maps: variants" =
            map_variant %in% unlist(settings$maps$variants))

## Inputs from 030 and 040 (global objects, so targets notices when they change) ----
vuln_sdm_all <- tar_read(vuln_sdm_tbl, store = tars$mapsdm$store) |>
  dplyr::filter(variant == map_variant)
zones_main <- tar_read(zone_species, store = tars$zone$store) |>
  dplyr::filter(ref_set == main_ref_set, variant == map_variant)

## Grids ----
region_grid <- tibble::tibble(region = unlist(zoning$regions))
species_grid <- tidyr::expand_grid(
  scenario = names(settings$scenarios),
  group    = unlist(zoning$groups),
  region   = region_grid$region,
)

tar_plan(
  
  tar_target(species_id, species_ids(vuln_sdm_all)),
  
  #### Species raster and lookup table: one per scenario x group x region ----
  tar_map(
    values = species_grid,
    
    # 030's map; tracked, so the species raster is redrawn when the map changes
    tar_target(vuln_tif, locate_vuln_tif(zoning, scenario, group, region, map_variant),
               format = "file"),
    
    tar_target(
      top_species,
      build_top_species(vuln_sdm_all, scenario, group, region, map_variant,
                        ids = species_id, vuln_tif = vuln_tif, out_dir = out_dir,
                        chunk_size = 100, memfrac = 0.5 / n_workers),
      format = "file"
    )
  ),
  
  #### Clickable map: one per region ----
  tar_map(
    values = region_grid,
    
    # slowest step: reads every SDM of the region once
    tar_target(
      web_presence,
      build_web_presence(vuln_sdm_all, region, map_variant, out_dir,
                         fact = web_fact, memfrac = 0.5 / n_workers),
      format = "file"
    ),
    
    tar_target(
      pixel_map,
      make_pixel_map(web_presence, vuln_sdm_all, zones_main, region, map_variant,
                     scenario_labels = scenario_labels)
    ),
    
    tar_target(
      pixel_map_html,
      save_pixel_map(pixel_map, fs::path(out_dir, paste0("species_map_", region, ".html")),
                     title = paste("Species behind each pixel:", region)),
      format = "file"
    )
  )
)
