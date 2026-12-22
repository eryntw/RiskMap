#' Zone of every real species, combining Exposure and Status with a risk matrix
#'
#' Rule: each branch is first zoned against its own reference scores (zone_exposure,
#' zone_status); the final zone is read from the risk matrix at that pair. With the default
#' (symmetric) matrix, a species is no-go only when one branch is red and the other at least
#' yellow; one red branch with the other go gives application. If one branch is missing,
#' the other branch's zone is used and `driver` says so. The zone from the averaged
#' vulnerability score (zone_vuln) is kept alongside for comparison.
#'
#' Steps:
#'   1. drop REF_ rows
#'   2. per branch: join that branch's thresholds of the same group x scenario x variant
#'      and classify -> score_<branch>, zone_<branch>; NA score or invalid thresholds -> NA
#'   3. zone = risk_matrix[zone_exposure, zone_status]; one branch NA -> the other's zone
#'   4. driver = the branch with the higher zone (both if equal); notes a missing branch
#'   5. re-rank real species by vulnerability score (020 ranks also counted the REF_ rows)
#' Steps 2-4 run once per reference set; the output has one row per species x ref_set.
#'
#' @param results     results_all_animal and results_all_plant bound together
#' @param thresholds  get_zone_thresholds() output
#' @param risk_matrix NULL (default matrix) or the zoning: risk_matrix: list from scenarios.yaml
#' @param ref_sets    reference sets to zone (zoning: ref_sets:); NULL = every set in thresholds
#' @param score_cols  named vector: branch name = score column (needs vuln, exposure, status)
#'
classify_species_zones <- function(results, thresholds,
                                   risk_matrix = NULL,
                                   ref_sets = NULL,
                                   score_cols = c(vuln     = "score_vuln",
                                                  exposure = "score_exposure",
                                                  status   = "score_status")) {
  
  rm <- risk_matrix_table(risk_matrix)
  species <- split_reference_results(results, score_cols[["vuln"]])$species
  keys <- c("group", "scenario", "variant")
  
  ## which reference sets to zone (default: every set in the thresholds) ##
  if (is.null(ref_sets)) ref_sets <- unique(thresholds$ref_set)
  miss <- setdiff(ref_sets, thresholds$ref_set)
  if (length(miss) > 0) {
    stop("ref_set(s) not in the thresholds: ", paste(miss, collapse = ", "),
         ". Add them to data/reference_profiles.csv and rerun 010 and 020.", call. = FALSE)
  }
  
  one_set <- function(st) {
    thr <- dplyr::filter(thresholds, .data$ref_set == st)
    out <- dplyr::select(species, dplyr::all_of(keys), dplyr::any_of(c("uCode", "uName"))) |>
      dplyr::mutate(ref_set = st, .after = "variant")
    
    ## step 2: one score and zone per branch ##
    for (b in names(score_cols)) {
      z <- species |>
        dplyr::select(dplyr::all_of(keys), score = dplyr::all_of(score_cols[[b]])) |>
        dplyr::left_join(
          thr |>
            dplyr::filter(.data$branch == b) |>
            dplyr::select(dplyr::all_of(keys), "t_yellow", "t_red", "valid"),
          by = keys, relationship = "many-to-one")
      
      stopifnot(nrow(z) == nrow(species))   # the join must not add rows
      
      out[[paste0("score_", b)]] <- z$score
      out[[paste0("zone_", b)]]  <- zone_from_score(z$score,
                                                    dplyr::if_else(z$valid, z$t_yellow, NA_real_),
                                                    z$t_red)
    }
    
    ## step 3: final zone from the risk matrix ##
    e <- as.character(out$zone_exposure)
    s_ <- as.character(out$zone_status)
    zone <- dplyr::case_when(
      !is.na(e) & !is.na(s_) ~ rm[cbind(match(e, zone_levels), match(s_, zone_levels))],
      !is.na(e) ~ e,      # Status missing: use Exposure
      !is.na(s_) ~ s_,    # Exposure missing: use Status
      .default = NA_character_
    )
    out$zone <- factor(zone, levels = zone_levels)
    
    ## step 4: which branch pushed the species up ##
    ec <- as.integer(out$zone_exposure)
    sc <- as.integer(out$zone_status)
    out$driver <- dplyr::case_when(
      is.na(ec) & is.na(sc) ~ NA_character_,
      is.na(sc) ~ "exposure (status missing)",
      is.na(ec) ~ "status (exposure missing)",
      ec > sc ~ "exposure",
      sc > ec ~ "status",
      .default = "both"
    )
    out
  }
  
  ## step 5: all sets, ranked by vulnerability score within each coin ##
  purrr::map(ref_sets, one_set) |>
    purrr::list_rbind() |>
    dplyr::group_by(dplyr::across(dplyr::all_of(c(keys, "ref_set")))) |>
    dplyr::mutate(rank = dplyr::min_rank(dplyr::desc(.data$score_vuln))) |>
    dplyr::ungroup()
}

#' The risk matrix as a long table for the csv outputs (which rule produced the zones)
risk_matrix_long <- function(risk_matrix = NULL) {
  rm <- risk_matrix_table(risk_matrix)
  tidyr::expand_grid(zone_exposure = zone_levels, zone_status = zone_levels) |>
    dplyr::mutate(zone = rm[cbind(match(.data$zone_exposure, zone_levels),
                                  match(.data$zone_status, zone_levels))])
}