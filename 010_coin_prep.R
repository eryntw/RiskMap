library(targets)
library(tarchetypes)
library(crew)

tar_option_set(packages = yaml::read_yaml("settings/packages.yaml")$packages, 
               controller = crew::crew_controller_local(workers = 50))


# tars -------
tars <- yaml::read_yaml("_targets.yaml")

# tar source -------
tar_source()

# targets -------

datadir <- "/mnt/envshare/data"

tar_plan(
  
  #### Exposure ----
  
  tarchetypes::tar_file_read(
    plant_exp,
    fs::path(tars$Exposure$plants$store, "objects", "plant_trait_scored"),
    readRDS(!!.x) |> 
      rename(uCode = taxa, uName = common)
  ),
  
  tarchetypes::tar_file_read(
    animal_exp,
    fs::path(tars$Exposure$animals$store, "objects", "animal_trait_scored"),
    readRDS(!!.x) |> 
      rename(uCode = taxa, uName = common)
  ),
  
  #### Pressure ----
  tarchetypes::tar_file_read(
    pressure,
    fs::path(tars$Pressure$regcont$store, "objects", "pressure"),
    readRDS(!!.x) |> rename_pressure()
  ),
  tarchetypes::tar_file_read(
    pressure_imp,
    fs::path(tars$Pressure$regcont$store, "objects", "pressure_imp"),
    readRDS(!!.x) |> rename_pressure()
  ),
  
  #### iMeta ----
  tar_target(imeta_path,
             "/mnt/envshare/data/traits/meta/ExposureTraits.xlsx",
             format = "file"
  ),
  
  tar_target(
    imeta_p,
    readxl::read_excel(imeta_path, sheet = "iMeta_plant")
  ),

  tar_target(
    imeta_a,
    readxl::read_excel(imeta_path, sheet = "iMeta_animal")
  ),
  
  #### iData ----
  tar_target(idata_a,     make_idata(animal_exp, pressure)),
  tar_target(idata_p,     make_idata(plant_exp,  pressure)),
  tar_target(idata_a_imp, make_idata(animal_exp, pressure_imp)),
  tar_target(idata_p_imp, make_idata(plant_exp,  pressure_imp)),
  
  #### Sync ----
  tar_target(sync_animal,     sync_coinr_inputs(idata_a,     imeta_a)),
  tar_target(sync_plant,      sync_coinr_inputs(idata_p,     imeta_p)),
  tar_target(sync_animal_imp, sync_coinr_inputs(idata_a_imp, imeta_a)),
  tar_target(sync_plant_imp,  sync_coinr_inputs(idata_p_imp, imeta_p)),
  
  #### Record deficient species ----
  # species that had less than 10 records in the past 50 years
  tar_target(
    rd_plant, 
    sync_plant$iData |>
      dplyr::filter(is.na(climate)) |>
      dplyr::distinct(uCode) |>
      dplyr::pull(uCode)
  ),
  
  tar_target(
    rd_animal, 
    sync_animal$iData |>
      dplyr::filter(is.na(iucn_status) & is.na(sdm_area)) |>
      dplyr::distinct(uCode) |>
      dplyr::pull(uCode)
  ),
  
  #### Base coins ----
  tar_target(coin_p,     make_coin_p(sync_plant,     rd_plant)),
  tar_target(coin_a,     make_coin_a(sync_animal,    rd_animal)),
  tar_target(coin_p_imp, make_coin_p(sync_plant_imp, rd_plant)),
  tar_target(coin_a_imp, make_coin_a(sync_animal_imp, rd_animal)),
  
  # imputation must change values only, never the species set
  tar_target(check_imp_units, {
    stopifnot(
      setequal(coin_p$iData$uCode, coin_p_imp$iData$uCode),
      setequal(coin_a$iData$uCode, coin_a_imp$iData$uCode)
    )
    TRUE
  })
)
