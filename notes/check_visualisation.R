## Missing species/scores/sdm ----

# 1. How many species are in the coins vs pressure?
dplyr::n_distinct(vuln_results$uCode)
dplyr::count(vuln_results, group)            # adjust if the column differs
nrow(pressure)

# 2. What do the 178 look like? Group, status, and name pattern
cov <- targets::tar_read(epbc_coverage, store = tars$mapepbc$store)
nos <- dplyr::filter(cov, reason == "no_score_no_sdm")
dplyr::count(nos, epbc_status)
head(nos$taxon, 20)
sum(stringr::str_count(nos$taxon, "\\S+") > 2)   # subspecies/varieties (more than 2 words)

# 3. Near-misses: is the genus + epithet in the coins under another spelling?
sc <- unique(clean_taxon(vuln_results$uCode))
purrr::map_lgl(nos$taxon, \(s) any(startsWith(sc, s) | startsWith(s, sc))) |> table()

names(pressure) # is there a concern / scored flag column?
sum(clean_taxon(pressure$sa_taxa) %in% sc) # how many pressure rows match the coins?
dplyr::count(cov, reason)

no_sdm <- cov |> dplyr::filter(reason == "scored_no_sdm")
pressure |>
  dplyr::filter(clean_taxon(sa_taxa) %in% no_sdm$taxon) |>
  dplyr::count(has_path = !is.na(path), has_sdm_area = !is.na(sdm_area))

# Examine the vuln maps ----

tif_files <- list.files(
  path = fs::path(tars$mapsdm$store, "../riskmap_tiff_epbc"),
  pattern = "\\.tif$",
  full.names = TRUE
)

r_list <- lapply(tif_files, terra::rast)
names(r_list) <- tools::file_path_sans_ext(basename(tif_files))

plots <- purrr::imap(r_list, ~ plot_vuln(.x, title = paste("Vulnerability:", .y)))

patchwork::wrap_plots(plots[1:4], ncol = 2, guides = "collect") &
  ggplot2::theme(legend.position = "bottom")

# Debug and trace problematic units ----

source("R/debug/debug_unit_trace.R")
uc <- "Brachyscome_muelleri"

coin <- targets::tar_read(agg_wind_plant_baseline, store = tars$coin_build$store)

## step 2/3: is it in the coin at all? errors with near matches if not ##
find_unit(coin, uc)

## step 4: value of every indicator/aggregate across Raw -> ... -> Aggregated ##
tr <- trace_unit(coin, uc)
print(tr, n = Inf) |> View()

## why each aggregate is NA ##
explain_aggregates(tr, dat_thresh = 0.5) |> View()

## step 1: how widespread is it? ##
scope_missing_status(coin$Data$Aggregated, exposure, status, listing_cols = c("epbc_status", "iucn_status")) |> View()

## Check zoning and REF thresholds ----

zs <- tar_read(zone_species, store = tars$zone$store)

## zone shares: baseline (geometric) vs agg_arithmetic
zs |> dplyr::count(group, scenario, variant, zone) |>
  dplyr::group_by(group, scenario, variant) |>
  dplyr::mutate(pct = round(100 * n / sum(n), 1)) |>
  dplyr::filter(variant %in% c("baseline", "agg_geometric")) |> print(n = Inf)

## the black-eared miner under both
zs |> dplyr::filter(grepl("Manorina", uCode)) |>
  dplyr::select(uCode, scenario, variant, score, t_yellow, t_red, zone)

agg <- tar_read(agg_wind_animal_baseline, store = tars$coin_build$store)
ids <- c(grep("Manorina_melanotis", agg$Data$Normalised$uCode, value = TRUE),
         "REF_animal_yellow", "REF_animal_red")
agg$Data$Normalised |>
  dplyr::filter(uCode %in% ids) |>
  tidyr::pivot_longer(-c(uCode, dplyr::any_of("uName")), names_to = "iCode") |>
  dplyr::select(-dplyr::any_of("uName")) |>
  tidyr::pivot_wider(names_from = uCode, values_from = value) |>
  print(n = Inf)

## Check if any thresholds are not reasonable ----
coin_a <- tar_read(coin_a, store = tars$coin_prep$store)
real <- dplyr::filter(coin_a$iData, !startsWith(uCode, "REF_"))

## 1. the reference areas vs the real species' spread (km2)
tar_read(ref_values_a, store = tars$coin_prep$store) |> dplyr::filter(iCode == "sdm_area")
quantile(real$sdm_area, c(0, 0.25, 0.5, 0.75, 0.9, 1), na.rm = TRUE)

## 2. was sdm_area log-transformed before scaling?
agg <- tar_read(agg_wind_animal_baseline, store = tars$coin_build$store)
agg$Data$Raw |> dplyr::filter(startsWith(uCode, "REF_")) |> dplyr::select(uCode, sdm_area)
agg$Data$Treated |> dplyr::filter(startsWith(uCode, "REF_")) |> dplyr::select(uCode, sdm_area)
tar_read(trans_wind_animal_baseline, store = tars$coin_build$store)   # flag_log_transform() output

## Check if NA from iucn_threat stays NA through COINr steps ----
library(dplyr)
tars <- yaml::read_yaml("_targets.yaml")
s010 <- tars$coin_prep$store
s020 <- tars$coin_build$store

## NA and zero counts for one column in one table (REF_ rows left out)
na_count <- function(d, col, stage) {
  if ("uCode" %in% names(d)) d <- dplyr::filter(d, !startsWith(as.character(uCode), "REF_"))
  x <- d[[col]]
  tibble::tibble(stage = stage, n = length(x), n_na = sum(is.na(x)), n_zero = sum(x == 0, na.rm = TRUE))
}

agg <- tar_read(agg_wind_animal_baseline, store = s020)
res <- tar_read(results_all_animal, store = s020) |> dplyr::filter(scenario == "wind", variant == "baseline")

bind_rows(
  na_count(tar_read(pressure,    store = s010), "iucn_threat", "1 pressure (010 input)"),
  na_count(tar_read(idata_a,     store = s010), "iucn_threat", "2 idata_a (after make_idata join)"),
  na_count(tar_read(sync_animal, store = s010)$iData, "iucn_threat", "3 sync_animal"),
  na_count(tar_read(coin_a,      store = s010)$iData, "iucn_threat", "4 coin_a (after make_coin_a)"),
  na_count(agg$Data$Raw,         "iucn_threat", "5 020 Raw"),
  na_count(agg$Data$Treated,     "iucn_threat", "6 020 Treated (log)"),
  na_count(agg$Data$Normalised,  "iucn_threat", "7 020 Normalised"),
  na_count(res,                  "score_iucn_threat_grp1", "8 results score_iucn_threat"),
  na_count(res,                  "score_status",      "9 results score_status")
)
