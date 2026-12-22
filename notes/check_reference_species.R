## check_reference_species.R ##
## Interactive checks that the reference species (REF_<group>_yellow / _red) were made
## and carried through the pipeline correctly. Run section by section after 010, 020 and 050.
##
##   1. 010 profile values      every indicator resolved; only the not-ready ones NA
##   2. 010 rows                values inside the real species' range
##   3. 010 coins               REF rows present; collapse_to_any and duplicate_branch applied
##   4. 020 treatment           outlier treatment did not change the REF values
##   5. 020 normalised + aggregated
##                              red above yellow on every indicator and aggregate
##                              (after normalisation every column runs "higher = more vulnerable")
##   6. 050 thresholds          valid per branch, where they sit among real species,
##                              final vs averaged zone shares, and the driver of each zone
##   7. plot                    Exposure and Status scores with each branch's thresholds

library(dplyr)
library(ggplot2)
source("R/prepare_inputs/ref_species.functions.R")

tars <- yaml::read_yaml("_targets.yaml")
store_010 <- tars$coin_prep$store
store_020 <- tars$coin_build$store
store_050 <- tars$zone$store          # change `zone` to the name of the 050 project in _targets.yaml

## helpers ##

#' REF yellow / red of one reference set next to the real species' range, one row per column
#' of a coin data set. Higher-is-more-vulnerable holds only after normalisation, so
#' `red_above_yellow` is meaningful for "Normalised" and "Aggregated", not "Raw" / "Treated".
ref_vs_real <- function(d, ref_set) {
  is_ref <- startsWith(as.character(d$uCode), "REF_")
  y_id <- grep(paste0("_", ref_set, "_yellow$"), d$uCode, value = TRUE)
  r_id <- grep(paste0("_", ref_set, "_red$"), d$uCode, value = TRUE)
  if (length(y_id) != 1 || length(r_id) != 1) stop("No REF rows for ref_set '", ref_set, "'.", call. = FALSE)
  cols <- names(d)[purrr::map_lgl(d, is.numeric)]
  purrr::map(cols, \(col) {
    real <- d[[col]][!is_ref]
    tibble::tibble(
      ref_set   = ref_set,
      column    = col,
      yellow    = d[[col]][d$uCode == y_id],
      red       = d[[col]][d$uCode == r_id],
      real_min  = suppressWarnings(min(real, na.rm = TRUE)),
      real_med  = stats::median(real, na.rm = TRUE),
      real_max  = suppressWarnings(max(real, na.rm = TRUE)),
    )
  }) |>
    purrr::list_rbind() |>
    dplyr::mutate(red_above_yellow = .data$red > .data$yellow)
}

#' Reference sets present in a coin data set
ref_sets_in <- function(d) unique(sub("^REF_[^_]+_(.*)_(yellow|red)$", "\\1",
                                      grep("^REF_", d$uCode, value = TRUE)))

#' REF values that differ between two coin data sets (e.g. Raw vs Treated)
#' skip: columns to leave out, e.g. the log-transformed ones (their change is expected)
ref_changed <- function(coin, from = "Raw", to = "Treated", skip = character()) {
  a <- dplyr::filter(coin$Data[[from]], startsWith(as.character(.data$uCode), "REF_"))
  b <- dplyr::filter(coin$Data[[to]],   startsWith(as.character(.data$uCode), "REF_"))
  cols <- setdiff(intersect(names(a)[purrr::map_lgl(a, is.numeric)], names(b)), skip)
  purrr::map(cols, \(col) {
    tibble::tibble(column = col, uCode = a$uCode,
                   before = a[[col]], after = b[[col]][match(a$uCode, b$uCode)])
  }) |>
    purrr::list_rbind() |>
    dplyr::filter(!(is.na(.data$before) & is.na(.data$after)),
                  is.na(.data$before) != is.na(.data$after) | abs(.data$before - .data$after) > 1e-9)
}

#' Columns flag_log_transform() sent to a log transform, from a 020 trans_* target
log_columns <- function(trans) {
  dplyr::filter(trans$flags, .data$log_transform)$indicator
}

## 1. 010 profile values ------------------------------------------------------
## Expect numbers everywhere except the indicators left out (eooDEV, aooDEV).
ref_values_a <- tar_read(ref_values_a, store = store_010)
ref_values_p <- tar_read(ref_values_p, store = store_010)
ref_values_a |> print(n = Inf)
ref_values_p |> print(n = Inf)
dplyr::bind_rows(ref_values_a, ref_values_p) |> dplyr::filter(is.na(yellow) | is.na(red))

## 2. 010 rows ---------------------------------------------------------------
## Expect 0 rows. Any value outside the real range changes the min-max scaling of real species.
tar_read(ref_rows_a, store = store_010)$diagnostics$outside_range
tar_read(ref_rows_p, store = store_010)$diagnostics$outside_range

## 3. 010 coins --------------------------------------------------------------
## Expect TRUE, then the REF rows with irreplace_feature = 0.25 / 0.75 (animals) and
## every duplicate_branch copy (e.g. dispersal_grp1) equal to its base column.
tar_read(check_ref_units, store = store_010)
coin_a <- tar_read(coin_a, store = store_010)
coin_p <- tar_read(coin_p, store = store_010)
coin_a$iData |> dplyr::filter(startsWith(uCode, "REF_")) |> tidyr::pivot_longer(-c(uCode, uName), values_transform = as.character) |> print(n = Inf)
coin_p$iData |> dplyr::filter(startsWith(uCode, "REF_")) |> tidyr::pivot_longer(-c(uCode, uName), values_transform = as.character) |> print(n = Inf)

## 4. 020 treatment ----------------------------------------------------------
## Pick one scenario coin per group (baseline keeps its intermediate coins).
agg_a <- tar_read(agg_wind_animal_baseline, store = store_020)
agg_p <- tar_read(agg_wind_plant_baseline,  store = store_020)
## Log-transformed columns change on purpose (log_CT can give negative values; min-max
## scaling afterwards puts every column back on 0.1-100), so they are skipped here.
## Expect 0 rows: any other change means outlier treatment (winsorising) clipped a REF value.
log_a <- log_columns(tar_read(trans_wind_animal_baseline, store = store_020))
log_p <- log_columns(tar_read(trans_wind_plant_baseline,  store = store_020))
ref_changed(agg_a, "Raw", "Treated", skip = log_a)
ref_changed(agg_p, "Raw", "Treated", skip = log_p)
## Also check that yellow and red still differ after the log, per reference set
## (expect TRUE everywhere except columns where their raw values are equal)
ref_changed(agg_a, "Raw", "Treated") |>
  dplyr::mutate(ref_set = sub("^REF_[^_]+_(.*)_(yellow|red)$", "\\1", uCode),
                zone = sub(".*_", "", uCode)) |>
  tidyr::pivot_wider(id_cols = c(ref_set, column), names_from = zone, values_from = after) |>
  dplyr::mutate(apart_after_log = red != yellow)

## 5. 020 normalised + aggregated --------------------------------------------
## Expect red_above_yellow TRUE on every row, for every reference set (ties only where both
## are 100 or both NA). A FALSE row points to a wrong profile value or direction.
norm_a <- purrr::map(ref_sets_in(agg_a$Data$Normalised), \(st) ref_vs_real(agg_a$Data$Normalised, st)) |> purrr::list_rbind()
aggd_a <- purrr::map(ref_sets_in(agg_a$Data$Aggregated), \(st) ref_vs_real(agg_a$Data$Aggregated, st)) |> purrr::list_rbind()
norm_p <- purrr::map(ref_sets_in(agg_p$Data$Normalised), \(st) ref_vs_real(agg_p$Data$Normalised, st)) |> purrr::list_rbind()
aggd_p <- purrr::map(ref_sets_in(agg_p$Data$Aggregated), \(st) ref_vs_real(agg_p$Data$Aggregated, st)) |> purrr::list_rbind()
dplyr::filter(norm_a, !red_above_yellow | is.na(red_above_yellow))
dplyr::filter(norm_p, !red_above_yellow | is.na(red_above_yellow))
## the aggregates up the tree (stressors, Exposure, Status, vulnerability), per reference set
aggd_a |> dplyr::filter(!column %in% norm_a$column) |> print(n = Inf)
aggd_p |> dplyr::filter(!column %in% norm_p$column) |> print(n = Inf)

## 6. 050 thresholds ---------------------------------------------------------
## Expect every row valid (one row per group x scenario x variant x ref_set x branch).
## pct_below_* = share of real species scoring below each threshold, per branch, i.e. where
## the thresholds sit in the species distribution.
zone_thresholds <- tar_read(zone_thresholds, store = store_050)
zone_species    <- tar_read(zone_species,    store = store_050)
dplyr::filter(zone_thresholds, !valid)

branch_scores <- zone_species |>
  dplyr::select(group, scenario, variant, ref_set, uCode, dplyr::starts_with("score_")) |>
  tidyr::pivot_longer(dplyr::starts_with("score_"), names_to = "branch", values_to = "score",
                      names_prefix = "score_") |>
  dplyr::left_join(dplyr::select(zone_thresholds, group, scenario, variant, ref_set, branch, t_yellow, t_red),
                   by = c("group", "scenario", "variant", "ref_set", "branch"))

branch_scores |>
  dplyr::filter(!is.na(score)) |>
  dplyr::group_by(group, scenario, variant, ref_set, branch) |>
  dplyr::summarise(
    t_yellow = dplyr::first(t_yellow),
    t_red = dplyr::first(t_red),
    pct_below_yellow = round(100 * mean(score < t_yellow), 1),
    pct_below_red = round(100 * mean(score < t_red), 1),
    .groups = "drop"
  ) |>
  print(n = Inf)

## zone shares: final zone (risk matrix) vs the averaged vulnerability zone,
## and which branch drives the final zone
zone_species |>
  tidyr::pivot_longer(c(zone, zone_vuln), names_to = "rule", values_to = "z") |>
  dplyr::count(group, scenario, variant, ref_set, rule, z) |>
  dplyr::group_by(group, scenario, variant, ref_set, rule) |>
  dplyr::mutate(pct = round(100 * n / sum(n), 1)) |>
  dplyr::ungroup() |>
  print(n = Inf)
dplyr::count(zone_species, group, scenario, variant, ref_set, zone, driver) |> print(n = Inf)

## how species fall across the risk matrix (rows = Exposure zone, columns = Status zone)
zone_species |>
  dplyr::filter(variant == "baseline") |>
  dplyr::count(group, scenario, ref_set, zone_exposure, zone_status) |>
  tidyr::pivot_wider(names_from = zone_status, values_from = n, values_fill = 0,
                     names_prefix = "status_") |>
  print(n = Inf)

## reference sets compared: zone shares per set, and species whose zone differs between sets
zone_species |>
  dplyr::count(group, scenario, variant, ref_set, zone) |>
  dplyr::group_by(group, scenario, variant, ref_set) |>
  dplyr::mutate(pct = round(100 * n / sum(n), 1)) |>
  dplyr::ungroup() |>
  tidyr::pivot_wider(id_cols = c(group, scenario, variant, zone), names_from = ref_set, values_from = pct) |>
  print(n = Inf)
zone_species |>
  dplyr::select(group, scenario, variant, uCode, ref_set, zone) |>
  tidyr::pivot_wider(names_from = ref_set, values_from = zone) |>
  dplyr::count(group, scenario, variant, dplyr::across(dplyr::any_of(unique(zone_species$ref_set)))) |>
  print(n = Inf)

## one species, e.g. the black-eared miner
zone_species |>
  dplyr::filter(grepl("Manorina_melanotis", uCode)) |>
  dplyr::select(scenario, variant, ref_set, score_exposure, zone_exposure, score_status, zone_status,
                zone, driver, zone_vuln)

## 7. plot -------------------------------------------------------------------
## Real species' Exposure and Status scores with each branch's thresholds, for one
## group and variant (rows = branch, columns = scenario).
plot_thresholds <- function(branch_scores, group, variant = "baseline", ref_set = "red50") {
  gp <- group; vr <- variant; st <- ref_set
  d <- dplyr::filter(branch_scores, .data$group == gp, .data$variant == vr, .data$ref_set == st,
                     .data$branch %in% c("exposure", "status"), !is.na(.data$score))
  thr <- dplyr::distinct(d, branch, scenario, t_yellow, t_red)
  ggplot(d, aes(score)) +
    geom_histogram(binwidth = 2.5, boundary = 0, fill = "#bdbdbd", colour = "white") +
    geom_vline(data = thr, aes(xintercept = t_yellow), colour = "#d4a000", linewidth = 0.8) +
    geom_vline(data = thr, aes(xintercept = t_red), colour = "#d73027", linewidth = 0.8) +
    facet_grid(branch ~ scenario, scales = "free_y") +
    coord_cartesian(xlim = c(0, 100)) +
    labs(title = paste0(gp, ": branch scores and zone thresholds (", vr, ", ", st, ")"),
         subtitle = "Yellow line = REF yellow score; red line = REF red score",
         x = "Score", y = "Number of species") +
    theme_minimal(base_size = 10)
}
plot_thresholds(branch_scores, "animal", "baseline", "red50")
plot_thresholds(branch_scores, "animal", "baseline", "red75")
plot_thresholds(branch_scores, "plant",  "baseline", "red50")
plot_thresholds(branch_scores, "plant",  "baseline", "red75")