## mc_functions.R ##
## Monte Carlo uncertainty analysis for the scenario coins (used by 022_mc_coin.R).
##
## Each run draws one option for every uncertain choice in `monte_carlo:` of
## settings/scenarios.yaml, turns it into the same `eff` settings object that
## effective_settings() makes, and runs the unchanged 020 pipeline
## (apply_scenario -> flag_log_transform -> build_treated_coin -> normalise_scenario
##  -> aggregate_scenario -> scenario_results). Only a few score columns are kept.
##
## The same run_id uses the same draws in every scenario and group (common random
## numbers), so differences between scenarios are not blurred by different draws.

`%||%` <- function(x, y) if (is.null(x)) y else x

## settings ##

#' Check the `monte_carlo:` block and fill defaults
check_mc_settings <- function(settings) {
  mc <- settings$monte_carlo
  if (is.null(mc)) stop("No `monte_carlo:` block in scenarios.yaml.", call. = FALSE)
  mc$n_runs <- mc$n_runs %||% 500
  mc$batch_size <- mc$batch_size %||% 50
  mc$seed <- mc$seed %||% 1
  mc$weight_parent <- mc$weight_parent %||% "exposure"
  mc$keep_cols <- unlist(mc$keep_cols %||% c("score_vuln", "score_exposure", "score_status"))
  if (mc$n_runs %% mc$batch_size != 0) {
    stop("monte_carlo: n_runs (", mc$n_runs, ") must be a multiple of batch_size (",
         mc$batch_size, ").", call. = FALSE)
  }
  
  ## categorical choices: options + probs of the same length, summing to 1 ##
  cat_choices <- intersect(names(mc$choices), c("inputs", "f_ag", "dat_thresh", "floor"))
  purrr::walk(cat_choices, \(k) {
    ch <- mc$choices[[k]]
    opts <- unlist(ch$options)
    probs <- unlist(ch$probs %||% rep(1 / length(opts), length(opts)))
    if (length(opts) != length(probs) || abs(sum(probs) - 1) > 1e-8) {
      stop("monte_carlo$choices$", k, ": options and probs must have the same length ",
           "and probs must sum to 1.", call. = FALSE)
    }
  })
  if (!is.null(mc$choices$inputs) && !all(unlist(mc$choices$inputs$options) %in% c("base", "impute"))) {
    stop("monte_carlo$choices$inputs options must be 'base' and/or 'impute'.", call. = FALSE)
  }
  unknown <- setdiff(names(mc$choices), c("inputs", "f_ag", "dat_thresh", "floor", "weights"))
  if (length(unknown) > 0) {
    stop("Unknown monte_carlo choice(s): ", paste(unknown, collapse = ", "), call. = FALSE)
  }
  mc
}

#' Children of `parent` in a coin input iMeta (the stressors whose weights are perturbed)
get_child_codes <- function(iMeta, parent) {
  if (!"Parent" %in% names(iMeta)) {
    stop("iMeta has no Parent column; can't find the children of '", parent, "'.", call. = FALSE)
  }
  kids <- unique(iMeta$iCode[!is.na(iMeta$Parent) & iMeta$Parent == parent])
  if (length(kids) == 0) stop("No children of '", parent, "' in iMeta.", call. = FALSE)
  kids
}

## draws ##

#' One row per run: the option drawn for each choice, plus one weight factor per stressor
#' (columns w_<stressor>). A choice left out of the YAML is NA = keep the baseline value.
draw_mc_settings <- function(mc, stressors) {
  set.seed(mc$seed)
  n <- mc$n_runs
  draw_cat <- function(k) {
    ch <- mc$choices[[k]]
    if (is.null(ch)) return(rep(NA, n))
    opts <- unlist(ch$options)
    probs <- unlist(ch$probs %||% rep(1 / length(opts), length(opts)))
    opts[sample.int(length(opts), n, replace = TRUE, prob = probs)]
  }
  draws <- tibble::tibble(
    run_id = seq_len(n),
    batch = (seq_len(n) - 1L) %/% mc$batch_size + 1L,
    inputs = as.character(draw_cat("inputs")),
    f_ag = as.character(draw_cat("f_ag")),
    dat_thresh = as.numeric(draw_cat("dat_thresh")),
    floor = as.numeric(draw_cat("floor")),
  )
  w <- mc$choices$weights
  if (!is.null(w)) {
    wf <- matrix(stats::runif(n * length(stressors), w$min, w$max), nrow = n,
                 dimnames = list(NULL, paste0("w_", stressors)))
    draws <- dplyr::bind_cols(draws, tibble::as_tibble(wf))
  }
  draws
}

#' The `eff` settings for one run: baseline effective settings with the draws applied.
mc_eff_settings <- function(settings, scenario, group, draw) {
  eff <- effective_settings(settings, group, "baseline")
  
  if (!is.na(draw$f_ag)) eff$aggregation[[group]]$f_ag <- draw$f_ag
  if (!is.na(draw$dat_thresh)) eff$aggregation[[group]]$dat_thresh <- draw$dat_thresh
  if (!is.na(draw$floor)) {
    eff$normalisation$range <- c(draw$floor, unlist(eff$normalisation$range)[2])
  }
  
  ## weights: scenario weight (1 if not listed) x this run's factor, for every stressor;
  ## apply_scenario() then removes the dropped ones ##
  wcols <- grep("^w_", names(draw), value = TRUE)
  if (length(wcols) > 0) {
    stressors <- sub("^w_", "", wcols)
    base_w <- unlist(eff$scenarios[[scenario]][[group]]$weights)
    w <- stats::setNames(rep(1, length(stressors)), stressors)
    w[intersect(names(base_w), stressors)] <- base_w[intersect(names(base_w), stressors)]
    w <- w * unlist(draw[wcols])
    eff$scenarios[[scenario]][[group]]$weights <- as.list(w)
  }
  eff
}

## runs ##

#' Run every draw in one batch for one scenario x group.
#' Returns list($data, $diagnostics): $data = run_id, uCode, keep_cols;
#' $diagnostics = runs that errored (they are skipped, not silently dropped).
run_mc_batch <- function(base, base_imp, settings, draws, scenario, group, batch,
                         extra_drop = NA_character_) {
  mc <- check_mc_settings(settings)
  b <- batch
  d <- dplyr::filter(draws, .data$batch == b)
  
  res <- purrr::map(seq_len(nrow(d)), \(i) {
    draw <- d[i, ]
    tryCatch({
      eff <- mc_eff_settings(settings, scenario, group, draw)
      inp_base <- if (identical(draw$inputs, "impute")) base_imp else base
      inputs <- apply_scenario(inp_base, eff, scenario, group, extra_drop)
      trans <- flag_log_transform(inputs$iData)
      treated <- build_treated_coin(inputs, trans)
      norm <- normalise_scenario(treated, eff)
      agg <- aggregate_scenario(norm, eff, group)
      scenario_results(agg, inputs, scenario, group, variant = "mc") |>
        dplyr::select("uCode", dplyr::all_of(mc$keep_cols)) |>
        dplyr::mutate(run_id = draw$run_id, .before = 1)
    }, error = \(e) {
      tibble::tibble(run_id = draw$run_id, error = conditionMessage(e))
    })
  })
  
  ok <- purrr::map_lgl(res, \(x) !"error" %in% names(x))
  list(
    data = purrr::list_rbind(res[ok]) |>
      dplyr::mutate(scenario = scenario, group = group, .before = 1),
    diagnostics = purrr::list_rbind(res[!ok]) |>
      dplyr::mutate(scenario = scenario, group = group, batch = b, .before = 1)
  )
}

## summaries ##

#' Per species x scenario: how many runs scored it, and the spread of each score
#' and of its rank (1 = most vulnerable within that run).
summarise_mc_scores <- function(mc_data, rank_col = "score_vuln") {
  score_cols <- grep("^score_", names(mc_data), value = TRUE)
  n_runs <- dplyr::n_distinct(mc_data$run_id)
  
  ranked <- mc_data |>
    dplyr::group_by(.data$scenario, .data$group, .data$run_id) |>
    dplyr::mutate(rank = dplyr::min_rank(dplyr::desc(.data[[rank_col]]))) |>
    dplyr::ungroup()
  
  q <- function(x, p) unname(stats::quantile(x, p, na.rm = TRUE))
  ranked |>
    tidyr::pivot_longer(dplyr::all_of(c(score_cols, "rank")), names_to = "measure",
                        values_to = "value") |>
    dplyr::group_by(.data$scenario, .data$group, .data$uCode, .data$measure) |>
    dplyr::summarise(
      n_runs_scored = sum(!is.na(.data$value)),
      prop_runs_scored = .data$n_runs_scored / n_runs,
      median = q(.data$value, 0.5),
      q05 = q(.data$value, 0.05),
      q95 = q(.data$value, 0.95),
      .groups = "drop",
    )
}

#' Have enough runs been done? Splits runs into odd and even halves and compares each
#' species' median and 5-95% interval between halves. Small differences = converged.
check_mc_convergence <- function(mc_data, score_col = "score_vuln") {
  q <- function(x, p) unname(stats::quantile(x, p, na.rm = TRUE))
  halves <- mc_data |>
    dplyr::mutate(half = dplyr::if_else(.data$run_id %% 2 == 1, "a", "b")) |>
    dplyr::group_by(.data$scenario, .data$group, .data$uCode, .data$half) |>
    dplyr::summarise(
      median = q(.data[[score_col]], 0.5),
      q05 = q(.data[[score_col]], 0.05),
      q95 = q(.data[[score_col]], 0.95),
      .groups = "drop",
    ) |>
    tidyr::pivot_wider(names_from = "half", values_from = c("median", "q05", "q95"))
  
  halves |>
    dplyr::group_by(.data$scenario, .data$group) |>
    dplyr::summarise(
      n_species = dplyr::n(),
      runs_per_half = floor(dplyr::n_distinct(mc_data$run_id) / 2),
      max_diff_median = max(abs(.data$median_a - .data$median_b), na.rm = TRUE),
      mean_diff_median = mean(abs(.data$median_a - .data$median_b), na.rm = TRUE),
      max_diff_q05 = max(abs(.data$q05_a - .data$q05_b), na.rm = TRUE),
      max_diff_q95 = max(abs(.data$q95_a - .data$q95_b), na.rm = TRUE),
      cor_median = stats::cor(.data$median_a, .data$median_b, method = "spearman",
                              use = "complete.obs"),
      .groups = "drop",
    )
}