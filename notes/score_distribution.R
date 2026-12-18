## Exploration: distributions of the final Vulnerability score and of the Exposure and
## Status composites, per group x scenario x region x variant, from the 020_coin_build.R store.
## Plain script (not a targets pipeline); run it interactively section by section.
##
## Where the scores come from (020 target names):
##   results_all_animal / results_all_plant - every scenario x variant (baseline, impute, ...)
##   agg_<scenario>_<group>_baseline - baseline coins; used only for levels that the
##                                              results tables don't carry
##
## Outputs (in output/score_distribution/):
##   score_summary.csv        - one row per group x scenario x region x variant x level
##   density_by_region.pdf    - one page per group x variant
##   boxplots.pdf             - one page per variant
##   variant_ecdf.pdf         - one page per group x region (only if >1 variant)
##   exposure_vs_status.pdf   - one page per group x variant

library(dplyr)
library(ggplot2)
source("R/score_distribution/score_distribution_functions.R")

## settings ##
store_020   <- tars$coin_build$store
groups      <- c("animal", "plant")
level_codes <- c(
  Vulnerability = "score_vuln",
  Exposure      = "score_exposure",
  Status        = "score_status"
)
out_dir <- "output/score_distribution"
fs::dir_create(out_dir)

## 1. scores from 020 ##
scores <- collect_020_scores(store_020, level_codes, groups, key = "uCode")
count(scores, group, variant, level)   # check every variant has all three levels

## 2. region membership ##
region_species <- dplyr::bind_rows(
  tibble::tibble(region = "usg", uCode = sdm_tables$usg$taxa),
  tibble::tibble(region = "bp",  uCode = sdm_tables$bp$taxa)
)
scores <- add_regions(scores, region_species, by = "uCode")

## 3. summary table ##
score_summary <- summarise_score_distribution(scores)
readr::write_csv(score_summary, file.path(out_dir, "score_summary.csv"))

## quick look: where scores pile up at one end, or have few distinct values ##
score_summary |>
  filter(region == "all") |>
  select(group, scenario, variant, level, n, n_na, n_distinct, median, q05, q95, skewness,
         prop_at_min, prop_at_max) |>
  print(n = Inf)

## 4. plots ##
gv <- distinct(scores, group, variant)

pdf(file.path(out_dir, "density_by_region.pdf"), width = 10, height = 7)
purrr::pwalk(gv, \(group, variant) print(plot_score_density(scores, group, variant)))
dev.off()

pdf(file.path(out_dir, "boxplots.pdf"), width = 10, height = 8)
purrr::walk(unique(scores$variant), \(v) print(plot_score_box(scores, v)))
dev.off()

if (n_distinct(scores$variant) > 1) {
  gr <- distinct(scores, group, region)
  pdf(file.path(out_dir, "variant_ecdf.pdf"), width = 10, height = 7)
  purrr::pwalk(gr, \(group, region) print(plot_variant_ecdf(scores, group, region)))
  dev.off()
}

pdf(file.path(out_dir, "exposure_vs_status.pdf"), width = 11, height = 4.5)
purrr::pwalk(gv, \(group, variant) print(plot_exposure_status(scores, group, variant)))
dev.off()

## single plots on screen, e.g. ##
## plot_score_density(scores, "animal", "impute")
## plot_exposure_status(scores, "plant", "baseline", region = "usg")