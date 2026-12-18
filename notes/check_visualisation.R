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

# ----
pres <- tar_read(pressure, store = tars$coin_prep$store) |>
  dplyr::mutate(uCode = stringr::str_replace_all(sa_taxa, " ", "_"))
inp  <- tar_read(inputs_wind_plant_baseline, store = tars$coin_build$store)
scol <- get_branch_icodes(prepare_coinr_meta(inp$iMeta), "status")
cols <- intersect(scol, names(pres))   # Status iCodes that exist under the same name in pressure

inp$iData |>
  dplyr::select(uCode, dplyr::all_of(cols)) |>
  tidyr::pivot_longer(-uCode, names_to = "iCode", values_to = "idata_value") |>
  dplyr::filter(is.na(idata_value)) |>
  dplyr::left_join(
    pres |>
      dplyr::select(uCode, dplyr::all_of(cols)) |>
      tidyr::pivot_longer(-uCode, names_to = "iCode", values_to = "pressure_value"),
    by = c("uCode", "iCode"),
  ) |>
  dplyr::filter(!is.na(pressure_value))   # any rows here = values lost in prep
