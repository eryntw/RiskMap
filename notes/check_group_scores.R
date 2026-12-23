## check_group_scores.R ##
## Where do plant and animal scores come from, and is anything unusual on either side?
## Run section by section after 020. Compares one scenario coin per group (baseline).
##
##   1. overall      vulnerability, Exposure and Status scores per group
##   2. contributions how much each child adds to its parent, down the whole tree
##                   (exact for arithmetic means; NA children are left out of the average,
##                   as COINr does)
##   3. indicators   distribution of every normalised indicator, with flags for the usual
##                   min-max artefacts (most species pushed to the vulnerable end by one
##                   extreme value, piles at the floor or ceiling, many NAs)
##   4. raw values   for flagged indicators: the extreme raw values that set the scale
##
## Note: both groups are scaled 0.1-100 within their own species, on different indicators.
## A higher plant score means "higher relative to other plants on the plant indicators",
## not "more vulnerable than animals". The zones are comparable because each group is judged
## against its own reference species.

library(dplyr)
library(ggplot2)

tars <- yaml::read_yaml("_targets.yaml")
store_020 <- tars$coin_build$store
scn <- "mine"  # scenario to inspect; try mine too (plants keep pollution there)

agg_a <- tar_read_raw(paste0("agg_", scn, "_animal_baseline"), store = store_020)
agg_p <- tar_read_raw(paste0("agg_", scn, "_plant_baseline"),  store = store_020)

## helpers ##

#' Real species only (REF_ rows dropped)
real_rows <- function(d) dplyr::filter(d, !startsWith(as.character(.data$uCode), "REF_"))

#' Mean contribution of each child to its parent, for every aggregate in a coin
#' contribution = weight x child value / sum of weights of the children that are known,
#' averaged over species. Children's contributions add up to the parent's mean (arithmetic).
coin_contributions <- function(coin, group) {
  meta <- coin$Meta$Ind
  d <- real_rows(coin$Data$Aggregated)
  parents <- unique(stats::na.omit(meta$Parent))
  purrr::map(parents, \(pa) {
    kids <- meta$iCode[meta$Parent %in% pa]
    kids <- intersect(kids, names(d))
    if (length(kids) == 0) return(NULL)
    w <- meta$Weight[match(kids, meta$iCode)]
    w[is.na(w)] <- 1
    X <- as.matrix(d[kids])
    W <- matrix(w, nrow(X), length(w), byrow = TRUE)
    W[is.na(X)] <- 0
    share <- W / rowSums(W) # each child's share of its parent, per species
    contrib <- share * X
    tibble::tibble(
      group = group, parent = pa, child = kids,
      weight = w,
      mean_share = colMeans(share, na.rm = TRUE), # average weight share (after dropping NAs)
      mean_child = colMeans(X, na.rm = TRUE), # average normalised / aggregated child value
      mean_contribution = colMeans(contrib, na.rm = TRUE),
      pct_na = round(100 * colMeans(is.na(X)), 1),
      parent_mean = if (pa %in% names(d)) mean(d[[pa]], na.rm = TRUE) else NA_real_,
    )
  }) |>
    purrr::list_rbind()
}

#' Distribution of each normalised indicator, with artefact flags
indicator_profile <- function(coin, group) {
  d <- real_rows(coin$Data$Normalised)
  cols <- setdiff(names(d)[purrr::map_lgl(d, is.numeric)], c("uCode", "uName"))
  purrr::map(cols, \(col) {
    x <- d[[col]]
    k <- x[!is.na(x)]
    tibble::tibble(
      group = group, indicator = col,
      n = length(k), pct_na = round(100 * mean(is.na(x)), 1),
      median = stats::median(k), mean = mean(k),
      pct_ge75 = round(100 * mean(k >= 75), 1),        # share near the vulnerable end
      pct_floor = round(100 * mean(k <= 0.1 + 1e-9), 1),
      pct_ceiling = round(100 * mean(k >= 100 - 1e-9), 1),
      n_distinct = dplyr::n_distinct(k),
    )
  }) |>
    purrr::list_rbind() |>
    dplyr::mutate(
      kind = dplyr::if_else(n_distinct <= 2, "yes/no", "graded"),
      flag = dplyr::case_when(
        n == 0 ~ "all NA",
        n_distinct <= 1 ~ "constant: adds nothing",
        ## yes/no flags sit at 0.1 or 100 by design; report how common the trait is instead
        kind == "yes/no" & pct_ceiling >= 80 ~ "yes/no: trait in >= 80% of species (pushes most species up)",
        kind == "graded" & median >= 75 ~ "most species near vulnerable end (one extreme value may set the safe end)",
        kind == "graded" & median <= 10 ~ "most species near safe end (one extreme value may set the vulnerable end)",
        pct_na >= 30 ~ "many NAs",
        .default = NA_character_
      )
    )
}

## 1. overall ----------------------------------------------------------------
## Score distributions per group (baseline, chosen scenario).
res <- dplyr::bind_rows(tar_read(results_all_animal, store = store_020),
                        tar_read(results_all_plant,  store = store_020)) |>
  dplyr::filter(scenario == scn, variant == "baseline") |>
  real_rows()

res |>
  tidyr::pivot_longer(c(score_vuln, score_exposure, score_status), names_to = "score") |>
  dplyr::group_by(group, score) |>
  dplyr::summarise(n = sum(!is.na(value)), q10 = quantile(value, .1, na.rm = TRUE),
                   median = median(value, na.rm = TRUE), q90 = quantile(value, .9, na.rm = TRUE),
                   .groups = "drop") |>
  print(n = Inf)

## 2. contributions down the tree --------------------------------------------
## Read from the top: which branch (Exposure / Status) carries the plant score, then which
## stressors, then which indicators. Compare mean_contribution between groups.
contrib <- dplyr::bind_rows(coin_contributions(agg_a, "animal"),
                            coin_contributions(agg_p, "plant"))

## top level and stressors (parents that are aggregates of aggregates)
contrib |>
  dplyr::filter(child %in% c(parent, unique(contrib$parent))) |>
  dplyr::arrange(group, parent, dplyr::desc(mean_contribution)) |>
  dplyr::mutate(dplyr::across(c(mean_share, mean_child, mean_contribution, parent_mean), \(x) round(x, 2))) |>
  print(n = Inf)

## indicator level: the biggest contributors per group
contrib |>
  dplyr::filter(!child %in% unique(contrib$parent)) |>
  dplyr::group_by(group) |>
  dplyr::slice_max(mean_contribution, n = 15) |>
  dplyr::ungroup() |>
  dplyr::mutate(dplyr::across(c(mean_share, mean_child, mean_contribution), \(x) round(x, 2))) |>
  print(n = Inf)

## 3. indicator distributions and flags --------------------------------------
prof <- dplyr::bind_rows(indicator_profile(agg_a, "animal"),
                         indicator_profile(agg_p, "plant"))
prof |> dplyr::filter(!is.na(flag)) |> dplyr::arrange(group, flag) |> print(n = Inf, width = Inf)
prof |> dplyr::arrange(group, dplyr::desc(median)) |> print(n = Inf)

## picture: normalised value distribution of every indicator, per group
ggplot(dplyr::bind_rows(
  real_rows(agg_a$Data$Normalised) |> tidyr::pivot_longer(-dplyr::any_of(c("uCode", "uName"))) |> dplyr::mutate(group = "animal"),
  real_rows(agg_p$Data$Normalised) |> tidyr::pivot_longer(-dplyr::any_of(c("uCode", "uName"))) |> dplyr::mutate(group = "plant")
), aes(value, reorder(name, value, median, na.rm = TRUE))) +
  geom_boxplot(outlier.size = 0.5, fill = "#d9d9d9") +
  facet_wrap(~ group, scales = "free_y") +
  labs(x = "Normalised value (0.1-100, higher = more vulnerable)", y = NULL,
       title = paste0("Normalised indicators, ", scn, " baseline")) +
  theme_minimal(base_size = 9)

## 4. raw values behind flagged indicators -----------------------------------
## For an indicator flagged "most species near vulnerable end": the safe end of the scale is set by a few extreme values. Look at the raw (Treated = after any log) values at both ends.
raw_ends <- function(coin, indicator, n = 5) {
  d <- real_rows(coin$Data$Treated) |> dplyr::select(dplyr::any_of(c("uCode", "uName")), value = dplyr::all_of(indicator))
  dir <- coin$Meta$Ind$Direction[coin$Meta$Ind$iCode == indicator]
  list(direction = dir,
       quantiles = stats::quantile(d$value, c(0, .05, .25, .5, .75, .95, 1), na.rm = TRUE),
       lowest = dplyr::slice_min(d, value, n = n, with_ties = FALSE),
       highest = dplyr::slice_max(d, value, n = n, with_ties = FALSE))
}
flagged_p <- prof |> dplyr::filter(group == "plant", kind == "graded", grepl("vulnerable end|safe end", flag)) |> dplyr::pull(indicator)
purrr::set_names(flagged_p) |> purrr::map(\(ic) raw_ends(agg_p, ic))
