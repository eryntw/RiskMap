## Pull Vulnerability, Exposure and Status scores out of the scenario coins and look at
## their distributions per group x scenario x region x variant.
## Used by 025_score_distribution.R (exploration only, nothing is written back to the coins).

## colours: fixed order, never cycled (region slots 1-2; variants take slots in order) ##
dist_palette <- c("#257de0", "#f47230", "#00b894", "#f2a600",
                  "#ee7fac", "#008a17", "#6a4ce2", "#ec4647")

## extracting scores ##
## Matches 020_coin_build.R:
##   - results_all_animal / results_all_plant: every scenario x variant, one table per group
##   - agg_<scenario>_<group>_baseline: aggregated coin, kept for the baseline only
##     (variants run in one target via run_variant() and store only `results_*`)

#' Scores for the chosen levels from one coin, long format.
#' level_codes: named vector, names = label used in plots, values = iCode in the coin,
#'   e.g. c(Vulnerability = "Vulnerability", Exposure = "Exposure", Status = "Status").
extract_coin_scores <- function(coin, level_codes, dset = "Aggregated") {
  d <- coin$Data[[dset]]
  if (is.null(d)) {
    stop("coin has no '", dset, "' data set. Available: ",
         paste(names(coin$Data), collapse = ", "), call. = FALSE)
  }
  miss <- setdiff(unname(level_codes), names(d))
  if (length(miss) > 0) {
    ## show the aggregate iCodes so the right names are easy to pick ##
    agg <- coin$Meta$Ind$iCode[coin$Meta$Ind$Type == "Aggregate"]
    stop("iCode(s) not in coin: ", paste(miss, collapse = ", "),
         ". Aggregate iCodes available: ", paste(agg, collapse = ", "), call. = FALSE)
  }
  d |>
    dplyr::select("uCode", dplyr::all_of(level_codes)) |>
    tidyr::pivot_longer(-"uCode", names_to = "level", values_to = "score") |>
    dplyr::mutate(level = factor(.data$level, levels = names(level_codes)))
}

#' Long scores from results_all_<group>, for the levels that the results table holds.
#' Returns list($scores, $missing_levels).
read_results_scores <- function(store, level_codes, groups = c("animal", "plant"), key = "uCode") {
  res <- purrr::map(groups, \(g) targets::tar_read_raw(paste0("results_all_", g), store = store)) |>
    purrr::list_rbind()
  need <- c(key, "scenario", "group", "variant")
  miss_id <- setdiff(need, names(res))
  if (length(miss_id) > 0) {
    stop("results_all_* is missing column(s): ", paste(miss_id, collapse = ", "), call. = FALSE)
  }
  have <- level_codes[level_codes %in% names(res)]
  missing_levels <- level_codes[!level_codes %in% names(res)]
  if (length(have) == 0) {
    stop("None of ", paste(level_codes, collapse = ", "), " are columns of results_all_*. ",
         "Columns: ", paste(names(res), collapse = ", "), call. = FALSE)
  }
  scores <- res |>
    dplyr::select(dplyr::all_of(need), dplyr::all_of(have)) |>
    dplyr::rename(uCode = dplyr::all_of(key)) |>
    tidyr::pivot_longer(dplyr::all_of(names(have)), names_to = "level", values_to = "score")
  list(scores = scores, missing_levels = missing_levels)
}

#' Long scores from the baseline aggregated coins (agg_<scenario>_<group>_baseline).
#' Read one coin at a time so they are never all in memory together.
read_baseline_agg_scores <- function(store, level_codes, groups = c("animal", "plant")) {
  nm <- targets::tar_meta(store = store, fields = "name")$name
  rx <- paste0("^agg_(.+)_(", paste(groups, collapse = "|"), ")_baseline$")
  nm <- nm[grepl(rx, nm)]
  if (length(nm) == 0) stop("No agg_*_baseline targets in ", store, call. = FALSE)
  purrr::map(nm, \(t) {
    coin <- targets::tar_read_raw(t, store = store)
    out <- extract_coin_scores(coin, level_codes) |>
      dplyr::mutate(scenario = sub(rx, "\\1", t), group = sub(rx, "\\2", t),
                    variant = "baseline", .before = 1)
    rm(coin)
    gc(verbose = FALSE)
    out
  }) |>
    purrr::list_rbind()
}

#' All scores for 025: levels in results_all_* for every variant; any level that
#' results_all_* lacks is filled from the baseline coins (baseline only) with a message.
collect_020_scores <- function(store, level_codes, groups = c("animal", "plant"), key = "uCode") {
  rr <- read_results_scores(store, level_codes, groups, key)
  out <- rr$scores
  if (length(rr$missing_levels) > 0) {
    message("Not in results_all_*: ", paste(rr$missing_levels, collapse = ", "),
            ". Taking them from agg_*_baseline coins, so variants other than baseline won't have them. ",
            "Add these columns to scenario_results() to get them for every variant.")
    base <- read_baseline_agg_scores(store, rr$missing_levels, groups)
    out <- dplyr::bind_rows(out, dplyr::mutate(base, level = as.character(.data$level)))
  }
  dplyr::mutate(out, level = factor(.data$level, levels = names(level_codes)))
}

#' Add region membership. A species in both regions appears in both, plus every
#' species appears once under region "all".
#' region_species: tibble with columns region and the key column (e.g. uCode).
add_regions <- function(scores, region_species, by = "uCode", include_all = TRUE) {
  rs <- dplyr::distinct(region_species, .data$region, .data[[by]])
  out <- dplyr::inner_join(scores, rs, by = by, relationship = "many-to-many")
  n_lost <- dplyr::n_distinct(scores[[by]]) - dplyr::n_distinct(out[[by]])
  if (n_lost > 0) {
    message(n_lost, " species are in no region table; they only appear under region 'all'.")
  }
  if (include_all) out <- dplyr::bind_rows(dplyr::mutate(scores, region = "all"), out)
  dplyr::mutate(out, region = factor(.data$region, levels = unique(c("all", sort(unique(rs$region))))))
}

## summary table ##

#' One row per group x scenario x region x variant x level.
#' prop_at_min / prop_at_max show piling up at the ends of the scale;
#' n_distinct shows how coarse (tied) the scores are.
summarise_score_distribution <- function(scores) {
  skew <- function(x) {
    x <- x[!is.na(x)]
    if (length(x) < 3 || stats::sd(x) == 0) return(NA_real_)
    mean((x - mean(x))^3) / stats::sd(x)^3
  }
  q <- function(x, p) unname(stats::quantile(x, p, na.rm = TRUE))
  scores |>
    dplyr::group_by(.data$group, .data$scenario, .data$region, .data$variant, .data$level) |>
    dplyr::summarise(
      n = sum(!is.na(.data$score)),
      n_na = sum(is.na(.data$score)),
      n_distinct = dplyr::n_distinct(.data$score, na.rm = TRUE),
      min = min(.data$score, na.rm = TRUE),
      q05 = q(.data$score, 0.05),
      q25 = q(.data$score, 0.25),
      median = q(.data$score, 0.5),
      q75 = q(.data$score, 0.75),
      q95 = q(.data$score, 0.95),
      max = max(.data$score, na.rm = TRUE),
      mean = mean(.data$score, na.rm = TRUE),
      sd = stats::sd(.data$score, na.rm = TRUE),
      skewness = skew(.data$score),
      prop_at_min = mean(.data$score == min, na.rm = TRUE),
      prop_at_max = mean(.data$score == max, na.rm = TRUE),
      .groups = "drop",
    )
}

## plots ##

dist_theme <- function() {
  ggplot2::theme_minimal(base_size = 10) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(colour = "#e6e6e6", linewidth = 0.3),
      strip.text = ggplot2::element_text(face = "bold", colour = "#191919"),
      axis.text = ggplot2::element_text(colour = "#666666"),
      legend.position = "top",
    )
}

#' Histogram-style density lines, one line per region, for one group x variant.
#' Rows = level (Vulnerability / Exposure / Status), columns = scenario.
#' Densities (not counts) so regions with different numbers of species compare fairly.
plot_score_density <- function(scores, group, variant, binwidth = 5) {
  gp <- group
  vr <- variant
  d <- dplyr::filter(scores, .data$group == gp, .data$variant == vr, !is.na(.data$score))
  n_lab <- d |>
    dplyr::filter(.data$region == "all") |>
    dplyr::count(.data$level, .data$scenario) |>
    dplyr::mutate(label = paste0("n = ", .data$n))
  ggplot2::ggplot(d, ggplot2::aes(.data$score, colour = .data$region)) +
    ggplot2::geom_freqpoly(ggplot2::aes(y = ggplot2::after_stat(density)),
                           binwidth = binwidth, boundary = 0, linewidth = 0.6) +
    ggplot2::geom_text(data = n_lab, ggplot2::aes(x = Inf, y = Inf, label = .data$label),
                       inherit.aes = FALSE, hjust = 1.1, vjust = 1.5, size = 3, colour = "#666666") +
    ggplot2::facet_grid(level ~ scenario, scales = "free_y") +
    ggplot2::scale_colour_manual(values = dist_palette) +
    ggplot2::coord_cartesian(xlim = c(0, 100)) +
    ggplot2::labs(title = paste0(gp, " | variant: ", vr),
                  x = "Score (1-100 scale)", y = "Density", colour = "Region") +
    dist_theme()
}

#' Boxplots for one variant: x = scenario, one box per region, rows = level, cols = group.
#' Points show individual species so ties and gaps are visible.
plot_score_box <- function(scores, variant) {
  vr <- variant
  d <- dplyr::filter(scores, .data$variant == vr, !is.na(.data$score))
  ggplot2::ggplot(d, ggplot2::aes(.data$scenario, .data$score, colour = .data$region)) +
    ggplot2::geom_point(position = ggplot2::position_jitterdodge(jitter.width = 0.15, dodge.width = 0.75,
                                                                 seed = 1),
                        size = 0.6, alpha = 0.35) +
    ggplot2::geom_boxplot(position = ggplot2::position_dodge(width = 0.75), width = 0.6,
                          fill = NA, outlier.shape = NA, linewidth = 0.5) +
    ggplot2::facet_grid(level ~ group) +
    ggplot2::scale_colour_manual(values = dist_palette) +
    ggplot2::coord_cartesian(ylim = c(0, 100)) +
    ggplot2::labs(title = paste0("variant: ", vr), x = NULL, y = "Score", colour = "Region") +
    dist_theme()
}

#' Variant comparison for one group x region: cumulative distributions, one line per variant.
#' Lines that overlap = the variant barely changes the distribution.
plot_variant_ecdf <- function(scores, group, region = "all") {
  gp <- group
  rg <- region
  d <- dplyr::filter(scores, .data$group == gp, .data$region == rg, !is.na(.data$score))
  n_var <- dplyr::n_distinct(d$variant)
  if (n_var > length(dist_palette)) {
    stop(n_var, " variants is more than the ", length(dist_palette),
         " colours available; filter to the variants you want to compare.", call. = FALSE)
  }
  ggplot2::ggplot(d, ggplot2::aes(.data$score, colour = .data$variant)) +
    ggplot2::stat_ecdf(linewidth = 0.6) +
    ggplot2::facet_grid(level ~ scenario) +
    ggplot2::scale_colour_manual(values = dist_palette) +
    ggplot2::coord_cartesian(xlim = c(0, 100)) +
    ggplot2::labs(title = paste0(gp, " | region: ", rg, " | variants compared"),
                  x = "Score", y = "Cumulative share of species", colour = "Variant") +
    dist_theme()
}

#' Exposure vs Status for one group x variant, coloured by Vulnerability.
#' Shows how the two branches combine: geometric mean pulls a species down if either is low.
plot_exposure_status <- function(scores, group, variant, region = "all",
                                 x_level = "Exposure", y_level = "Status", colour_level = "Vulnerability") {
  gp <- group
  vr <- variant
  rg <- region
  d <- scores |>
    dplyr::filter(.data$group == gp, .data$variant == vr, .data$region == rg) |>
    dplyr::select("uCode", "scenario", "level", "score") |>
    tidyr::pivot_wider(names_from = "level", values_from = "score")
  ggplot2::ggplot(d, ggplot2::aes(.data[[x_level]], .data[[y_level]], colour = .data[[colour_level]])) +
    ggplot2::geom_point(size = 1.6, alpha = 0.8) +
    ggplot2::facet_wrap(~ scenario, nrow = 1) +
    ## sequential: one hue, light to dark ##
    ggplot2::scale_colour_gradient(low = "#a9cdf5", high = "#0b3a75", limits = c(0, 100),
                                   na.value = "#bdbdbd") +
    ggplot2::coord_equal(xlim = c(0, 100), ylim = c(0, 100)) +
    ggplot2::labs(title = paste0(gp, " | variant: ", vr, " | region: ", rg),
                  x = paste(x_level, "score"), y = paste(y_level, "score"), colour = colour_level) +
    dist_theme() +
    ggplot2::theme(legend.position = "right")
}