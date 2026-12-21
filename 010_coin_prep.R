library(targets)
library(tarchetypes)
library(crew)

tar_option_set(packages = yaml::read_yaml("settings/packages.yaml")$packages,
               controller = crew::crew_controller_local(workers = 50))


# tars -------
tars <- yaml::read_yaml("_targets.yaml")

# tar source -------
tar_source()

# reference species: status codes used by Pressure -------
# labels in data/reference_profiles.csv (VU, EN) are converted with these
status_codes <- list(
  epbc_status = c(CD = 1L, VU = 2L, EN = 3L, CR = 4L),
  iucn_status = c(LC = 0L, NT = 1L, VU = 2L, EN = 3L, CR = 4L)
)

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
    readRDS(!!.x)$data |>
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
  tar_target(idata_a, make_idata(animal_exp, pressure)),
  tar_target(idata_p, make_idata(plant_exp, pressure)),
  tar_target(idata_a_imp, make_idata(animal_exp, pressure_imp)),
  tar_target(idata_p_imp, make_idata(plant_exp, pressure_imp)),
  
  #### Sync ----
  tar_target(sync_animal, sync_coinr_inputs(idata_a, imeta_a)),
  tar_target(sync_plant, sync_coinr_inputs(idata_p, imeta_p)),
  tar_target(sync_animal_imp, sync_coinr_inputs(idata_a_imp, imeta_a)),
  tar_target(sync_plant_imp, sync_coinr_inputs(idata_p_imp, imeta_p)),
  
  #### Record deficient species ----
  # species that had less than 10 records in the past 50 years
  # (computed before the reference rows are added, so they never include REF_ rows)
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
  
  #### Reference species ----
  # two per group (REF_<group>_yellow, REF_<group>_red); their vulnerability scores become the zone thresholds
  tarchetypes::tar_file_read(
    ref_profiles,
    "data/reference_profiles.csv",
    read_reference_profiles(!!.x)
  ),

  # quantile rows (vq...) use the full Pressure population, not the imputed one,
  # so the reference species are identical in the base and impute coins
  tar_target(ref_values_a, 
             resolve_reference_values(ref_profiles, 
                                      "animal", pressure, status_codes)),
  tar_target(ref_values_p, 
             resolve_reference_values(ref_profiles, 
                                      "plant",  pressure, status_codes)),
  
  # list($data, $diagnostics); check ref_rows_*$diagnostics$outside_range after tar_make():
  # values outside the real species' range change their min-max scaling
  tar_target(
    ref_rows_a, 
    build_reference_rows(ref_values_a, 
                         sync_animal$iData, "animal",
                         ind_cols = indicator_codes(sync_animal$iMeta))
  ),
  tar_target(ref_rows_p, 
             build_reference_rows(ref_values_p, 
                                  sync_plant$iData, "plant",
                                  ind_cols = indicator_codes(sync_plant$iMeta))
  ),
  
  # added before make_coin_*(), so they go through collapse_to_any() and
  # duplicate_branch() like every real species
  tar_target(sync_animal_ref, add_reference_rows(sync_animal, ref_rows_a$data)),
  tar_target(sync_plant_ref, add_reference_rows(sync_plant, ref_rows_p$data)),
  tar_target(sync_animal_imp_ref, add_reference_rows(sync_animal_imp, ref_rows_a$data)),
  tar_target(sync_plant_imp_ref, add_reference_rows(sync_plant_imp,  ref_rows_p$data)),
  
  #### Base coins ----
  tar_target(coin_p, make_coin_p(sync_plant_ref, rd_plant)),
  tar_target(coin_a, make_coin_a(sync_animal_ref, rd_animal)),
  tar_target(coin_p_imp, make_coin_p(sync_plant_imp_ref, rd_plant)),
  tar_target(coin_a_imp, make_coin_a(sync_animal_imp_ref, rd_animal)),
  
  # imputation must change values only, never the species set
  tar_target(check_imp_units, {
    stopifnot(
      setequal(coin_p$iData$uCode, coin_p_imp$iData$uCode),
      setequal(coin_a$iData$uCode, coin_a_imp$iData$uCode)
    )
    TRUE
  }),
  
  # the reference species must survive make_coin_*() in every coin
  tar_target(check_ref_units, {
    ref_a <- paste0("REF_animal_", c("yellow", "red"))
    ref_p <- paste0("REF_plant_", c("yellow", "red"))
    stopifnot(
      "REF_ rows missing from coin_a" = all(ref_a %in% coin_a$iData$uCode),
      "REF_ rows missing from coin_a_imp" = all(ref_a %in% coin_a_imp$iData$uCode),
      "REF_ rows missing from coin_p" = all(ref_p %in% coin_p$iData$uCode),
      "REF_ rows missing from coin_p_imp" = all(ref_p %in% coin_p_imp$iData$uCode)
    )
    TRUE
  })
)