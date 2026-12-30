## rename_pressure ##
# Shared by pressure and pressure_imp so both get identical column names.
rename_pressure <- function(x) {
  dplyr::rename(x,
                iucn_status    = status_score,
                iucn_threat    = score_sum_sp,
                epbc_status    = epbc_score,
                aoo            = sa_aoo_km_2,
                eoo            = sa_eoo_km_2,
                legalprotected = pct_in_protected,
                capadprotected = pct_in_capad,
                sdm_area       = suitable_area_km2,
                eooSA          = sa_eoo_region_contrib_percent,
                aooSA          = sa_aoo_region_contrib_percent
  )
}
