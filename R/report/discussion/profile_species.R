#' Break the scores of one species down into stressors and traits, or pressure groups
#'
#' Exposure and pressure are weighted means, so each score can be split into points that add up to it:
#'   points of a stressor = its score x its share of the weights
#'   points of a trait    = points of the stressor, split by the scores of its traits
#' A missing stressor or trait is left out, as in the coins. The function stops if the points do
#' not add up to the scores from 020.
#'
#' @param species scientific name, e.g. "Leipoa ocellata"
#' @param scores  rows of results_all_animal or results_all_plant (020) for one scenario and variant
#' @param meta    iMeta table of the coin from 010 (iCode, iName, Parent)
#' @param weights named weights of the stressors in this scenario; a stressor without one counts once
#' @return tibble with one row per trait (exposure) or indicator (pressure):
#'   component, branch and Branch (stressor or pressure group), iCode, Trait, score (0 to 100),
#'   branch_score, branch_points, points
profile_species <- function(species, scores, meta, weights = list()) {
  row <- dplyr::filter(scores, uCode == gsub(" ", "_", species))
  if (nrow(row) != 1) {
    genus <- grep(paste0("^", sub(" .*", "", species)), scores$uCode, value = TRUE)
    stop(species, " has ", nrow(row), " rows in the scores (expected 1). Same genus: ",
         if (length(genus) > 0) paste(genus, collapse = ", ") else "none", call. = FALSE)
  }

  # COINr stores the score of an indicator under <iCode>_grp1 where 020 added a level above it
  get_score <- function(code) {
    found <- intersect(paste0("score_", c(paste0(code, "_grp1"), code)), names(row))
    if (length(found) == 0) NA_real_ else row[[found[1]]]
  }
  children <- function(parent) meta$iCode[meta$Parent %in% parent]
  share <- function(x, w = rep(1, length(x))) ifelse(is.na(x), 0, w * x) / sum(w[!is.na(x)])

  split_component <- function(component) {
    branches <- tibble::tibble(
      component    = component,
      branch       = children(component),
      branch_score = purrr::map_dbl(branch, get_score),
      weight       = purrr::map_dbl(branch, \(x) as.numeric(purrr::pluck(weights, x, .default = 1)))
    ) |>
      dplyr::filter(!is.na(branch_score)) |>  # not used in this scenario, or no data
      dplyr::mutate(branch_points = share(branch_score, weight))

    total <- row[[paste0("score_", component)]]
    if (abs(sum(branches$branch_points) - total) > 0.1) {
      stop(species, ": the ", component, " points add up to ", round(sum(branches$branch_points), 1),
           ", but the score is ", round(total, 1), ". Do the weights match scenarios.yaml?", call. = FALSE)
    }

    branches |>
      dplyr::mutate(traits = purrr::map2(branch, branch_points, \(b, pts) {
        # an indicator directly under the component is its own trait
        codes <- if (length(children(b)) > 0) children(b) else b
        x     <- purrr::map_dbl(codes, get_score)
        if (abs(mean(x, na.rm = TRUE) - get_score(b)) > 0.1) {
          stop(species, ": the traits of ", b, " do not average to its score", call. = FALSE)
        }
        tibble::tibble(iCode = codes, score = x, points = pts * share(x) / sum(share(x)))
      })) |>
      tidyr::unnest(traits) |>
      dplyr::filter(!is.na(score))
  }

  purrr::map(c("exposure", "status"), split_component) |>
    dplyr::bind_rows() |>
    dplyr::mutate(Branch = meta$iName[match(branch, meta$iCode)],
                  Trait  = meta$iName[match(iCode, meta$iCode)],
                  points = dplyr::coalesce(points, 0))  # a stressor that scores 0 has nothing to split
}
