## reference_species.R ##
## Reference species: made-up species whose vulnerability scores become the zone thresholds.
##
## WHAT THEY ARE
##   Two per species group and reference set:
##     REF_<group>_<set>_yellow  the least vulnerable species that still belongs in the application zone
##     REF_<group>_<set>_red     the least vulnerable species that still belongs in the no-go zone
##   A reference set (column ref_set in the profile table, e.g. red50, red75) is one complete
##   definition of yellow and red. Every set in the table is added to the coins together, so one
##   020 run gives thresholds for all of them; 050 zones the sets listed in zoning: ref_sets:.
##   To test another definition, add rows with a new ref_set name (letters and digits only).
##   Each has one value per indicator, set in data/reference_profiles.csv by what the
##   indicator means (category boundaries, IUCN criteria, documented cut-offs, Pressure
##   quantiles, or expert values). They are added to the coin inputs in 010 and go through
##   exactly the same pipeline as real species (collapse_to_any, duplicate_branch, treatment,
##   normalisation, aggregation). Their final vulnerability score in each scenario coin is
##   that scenario's threshold, so the thresholds follow each scenario's stressors and weights.
##
## WORKFLOW
##   In 010_coin_prep.R (before make_coin_*):
##     1. read_reference_profiles()   read and check the profile table
##     2. resolve_reference_values()  turn every profile entry into a number, per group
##     3. build_reference_rows()      make two rows with the same columns as iData
##     4. add_reference_rows()        append them to the sync_coinr_inputs() list
##   In 050_zone.R (after 020):
##     5. split_reference_results()   separate real species from the thresholds
##
## NOTES
##   - Profile values are in the units each indicator has in iData (after scoring), e.g.
##     1.5 on a 1-3 tier, 0.25 on a 0/1 flag, km2 for EOO. Direction is handled by the
##     values themselves: for a Direction -1 indicator the red value is the LOWER one.
##   - "vq<p>" = a quantile of the full Pressure population counted from the least
##     vulnerable end. For Direction -1, vq0.25 is the raw 75th percentile.
##     "vqnz<p>" = the same, using only non-zero values (for indicators where most
##     species are 0, such as iucn_threat).
##   - The same rows go into the base and impute coins (quantiles come from `pressure`,
##     not `pressure_imp`), so imputation never moves the thresholds' definition.
##   - Add the rows BEFORE collapse_to_any(): it passes their fractional child values
##     through as the largest child value (0.25 / 0.75).
##   - Check build_reference_rows()$diagnostics$outside_range: a reference value outside
##     the real species' range changes the min-max scaling of real species, and outlier
##     treatment could clip it.
##   - Results from 020 include the REF rows, so rank_* columns count them; re-rank real
##     species after split_reference_results().

## ============================================================================
## 1. Read the profile table
## ============================================================================

#' Read and check data/reference_profiles.csv
#'
#' Steps:
#'   1. read every column as text (values mix numbers, labels and "vq" quantiles)
#'   2. check the required columns are there
#'   3. ref_set: one set "base" if the column is missing; names letters and digits only
#'   4. check each ref_set x group x iCode appears once
#'
#' @param path path to the profile csv
#' @return tibble, one row per ref_set x group x iCode, `direction` as integer
read_reference_profiles <- function(path) {
  p <- readr::read_csv(path, col_types = readr::cols(.default = readr::col_character()))
  
  need <- c("group", "iCode", "direction", "yellow_value", "red_value", "basis")
  miss <- setdiff(need, names(p))
  if (length(miss) > 0) {
    stop("reference profiles missing column(s): ", paste(miss, collapse = ", "), call. = FALSE)
  }
  
  ## one set called "base" if the table has no ref_set column ##
  if (!"ref_set" %in% names(p)) p$ref_set <- "base"
  bad <- unique(p$ref_set[!grepl("^[A-Za-z0-9]+$", p$ref_set)])
  if (length(bad) > 0) {
    stop("ref_set names must be letters and digits only (they go into uCodes and file names): ",
         paste(bad, collapse = ", "), call. = FALSE)
  }
  
  dup <- p |> dplyr::count(.data$ref_set, .data$group, .data$iCode) |> dplyr::filter(.data$n > 1)
  if (nrow(dup) > 0) {
    stop("Duplicated ref_set x group x iCode rows: ",
         paste(dup$ref_set, dup$group, dup$iCode, sep = "/", collapse = ", "), call. = FALSE)
  }
  
  dplyr::mutate(p, direction = as.integer(.data$direction))
}

## ============================================================================
## 2. Turn profile entries into numbers
## ============================================================================

#' Numeric yellow and red values for one species group
#'
#' Steps:
#'   1. keep the group's rows
#'   2. convert each yellow / red entry with ref_resolve_one():
#'        number -> as is; NA -> NA; "vq<p>" / "vqnz<p>" -> Pressure quantile (all /
#'        non-zero values); label -> status code
#'
#' @param profiles      output of read_reference_profiles()
#' @param group         "animal" or "plant"
#' @param quantile_data Pressure table (all species, least concern included), columns
#'                      named by iCode; needed only for "vq" entries
#' @param status_codes  named list per iCode of label -> code,
#'                      e.g. list(epbc_status = c(CD = 1L, VU = 2L, EN = 3L, CR = 4L))
#' @return tibble: ref_set, group, iCode, direction, basis, yellow, red (every ref_set)
resolve_reference_values <- function(profiles, group, quantile_data = NULL, status_codes = list()) {
  gp <- group
  p <- dplyr::filter(profiles, .data$group == gp)
  if (nrow(p) == 0) stop("No reference profile rows for group '", gp, "'.", call. = FALSE)
  
  resolve_col <- function(col) {
    purrr::pmap_dbl(list(p[[col]], p$iCode, p$direction),
                    \(v, ic, d) ref_resolve_one(v, ic, d, quantile_data, status_codes))
  }
  
  p |>
    dplyr::mutate(yellow = resolve_col("yellow_value"), red = resolve_col("red_value")) |>
    dplyr::select("ref_set", "group", "iCode", "direction", "basis", "yellow", "red")
}

#' Helper for step 2: convert one profile entry to a number
#' @noRd
ref_resolve_one <- function(value, iCode, direction, quantile_data, status_codes) {
  v <- stringr::str_squish(value)
  
  ## not ready / left out ##
  if (is.na(v) || v %in% c("", "NA")) return(NA_real_)
  
  ## Pressure quantile counted toward the vulnerable end ##
  ## vq<p>: all values; vqnz<p>: non-zero values only (for indicators where most species
  ## are 0, e.g. iucn_threat, so the quantiles don't all collapse to 0)
  if (grepl("^vq(nz)?[0-9.]+$", v)) {
    nonzero <- startsWith(v, "vqnz")
    p <- as.numeric(sub("^vq(nz)?", "", v))
    if (is.null(quantile_data) || !iCode %in% names(quantile_data)) {
      stop("'", v, "' for ", iCode, " needs a column '", iCode,
           "' in quantile_data (the Pressure table).", call. = FALSE)
    }
    x <- quantile_data[[iCode]]
    if (nonzero) x <- x[!is.na(x) & x != 0]
    if (length(x) == 0) stop("No non-zero values of ", iCode, " in quantile_data.", call. = FALSE)
    raw_p <- if (direction == -1) 1 - p else p
    return(unname(stats::quantile(x, raw_p, na.rm = TRUE)))
  }
  
  ## plain number ##
  num <- suppressWarnings(as.numeric(v))
  if (!is.na(num)) return(num)
  
  ## category label (e.g. VU / EN) ##
  code <- status_codes[[iCode]][[v]]
  if (is.null(code)) {
    stop("No code for label '", v, "' of ", iCode, ". Add it to status_codes, e.g. ",
         "list(", iCode, " = c(VU = 2L, EN = 3L)).", call. = FALSE)
  }
  as.numeric(code)
}

## ============================================================================
## 3. Make the rows
## ============================================================================

#' Two reference rows with the same columns as iData
#'
#' Steps:
#'   1. pick the indicator columns to fill (from iMeta, or every numeric column)
#'   2. match each column to its profile iCode; columns copied by duplicate_branch()
#'      (e.g. dispersal_grp1) take the value of their base iCode
#'   3. stop if an indicator has no profile, or yellow / red are the wrong way round
#'      for its direction
#'   4. build REF_<group>_<set>_yellow and REF_<group>_<set>_red for every ref_set
#'   5. list values outside the real species' observed range (diagnostics)
#'
#' @param ref_values   output of resolve_reference_values() for this group
#' @param iData        the group's iData (real species only)
#' @param group        "animal" or "plant"; used in the uCode
#' @param ind_cols     indicator columns to fill, e.g. indicator_codes(iMeta); if NULL,
#'                     every numeric column except id_cols. Other columns stay NA.
#' @param id_cols      id columns, never filled from profiles
#' @param suffix_regex suffix added by duplicate_branch()
#' @return list($data = 2 rows per ref_set, $diagnostics = list(outside_range))
build_reference_rows <- function(ref_values, iData, group,
                                 ind_cols = NULL,
                                 id_cols = c("uCode", "uName"),
                                 suffix_regex = "_grp[0-9]+$") {
  
  ## step 1: which columns ##
  if (is.null(ind_cols)) {
    ind_cols <- setdiff(names(iData), id_cols)
    ind_cols <- ind_cols[purrr::map_lgl(iData[ind_cols], is.numeric)]
  } else {
    miss <- setdiff(ind_cols, names(iData))
    if (length(miss) > 0) stop("ind_cols not in iData: ", paste(miss, collapse = ", "), call. = FALSE)
  }
  
  ## step 2: column -> profile iCode ##
  base <- sub(suffix_regex, "", ind_cols)
  sets <- unique(ref_values$ref_set)
  
  ## step 3: checks (per set) ##
  for (st in sets) {
    no_profile <- ind_cols[!base %in% ref_values$iCode[ref_values$ref_set == st]]
    if (length(no_profile) > 0) {
      stop("ref_set '", st, "': iData column(s) with no reference profile: ",
           paste(no_profile, collapse = ", "), call. = FALSE)
    }
  }
  ref_check_order(ref_values)
  
  ## step 4: rows, two per set ##
  make_row <- function(st, zone) {
    rv <- ref_values[ref_values$ref_set == st, ]
    vals <- rv[[zone]][match(base, rv$iCode)]
    tibble::tibble(
      uCode = paste("REF", group, st, zone, sep = "_"),
      uName = paste0("Reference ", zone, " (", group, ", ", st, ")"),
      !!!stats::setNames(as.list(vals), ind_cols),
    )
  }
  rows <- purrr::map(sets, \(st) dplyr::bind_rows(make_row(st, "yellow"), make_row(st, "red"))) |>
    purrr::list_rbind()
  
  ## step 5: diagnostics ##
  list(data = rows, diagnostics = list(outside_range = ref_outside_range(rows, iData, ind_cols)))
}

#' Indicator iCodes from an iMeta table (Type == "Indicator")
indicator_codes <- function(iMeta) iMeta$iCode[iMeta$Type == "Indicator"]

#' Helper for step 3: yellow must be below red for Direction 1, above it for Direction -1
#' @noRd
ref_check_order <- function(ref_values) {
  wrong_way <- ref_values |>
    dplyr::filter(!is.na(.data$yellow), !is.na(.data$red),
                  (.data$direction == 1 & .data$yellow > .data$red) |
                    (.data$direction == -1 & .data$yellow < .data$red))
  if (nrow(wrong_way) > 0) {
    stop("Yellow and red are the wrong way round for the direction of: ",
         paste(wrong_way$ref_set, wrong_way$iCode, sep = "/", collapse = ", "), call. = FALSE)
  }
  invisible(TRUE)
}

#' Helper for step 3: reference values outside the real species' observed range
#' @noRd
ref_outside_range <- function(rows, iData, ind_cols) {
  purrr::map(ind_cols, \(col) {
    x <- iData[[col]]
    if (all(is.na(x))) return(NULL)
    rng <- range(x, na.rm = TRUE)
    tibble::tibble(column = col, ref_set = ref_parse(rows$uCode)$ref_set,
                   zone = ref_parse(rows$uCode)$zone,
                   value = rows[[col]], real_min = rng[1], real_max = rng[2]) |>
      dplyr::filter(!is.na(.data$value), .data$value < .data$real_min | .data$value > .data$real_max)
  }) |>
    purrr::list_rbind()
}

## ============================================================================
## 4. Add the rows to the coin inputs
## ============================================================================

#' Append reference rows to a list($iMeta, $iData), e.g. a sync_coinr_inputs() result
#'
#' Steps:
#'   1. stop if REF_ rows are already there (no double adding)
#'   2. give id-like text columns (taxon, uName) the REF_ code so joins on them work
#'   3. bind the rows to iData
#'
#' @param inputs   list with $iData (and $iMeta, untouched)
#' @param ref_rows build_reference_rows()$data
#' @return `inputs` with two more iData rows
add_reference_rows <- function(inputs, ref_rows) {
  if (any(startsWith(as.character(inputs$iData$uCode), "REF_"))) {
    stop("iData already has REF_ rows.", call. = FALSE)
  }
  for (col in intersect(c("taxon", "uName"), setdiff(names(inputs$iData), names(ref_rows)))) {
    ref_rows[[col]] <- ref_rows$uCode
  }
  inputs$iData <- dplyr::bind_rows(inputs$iData, ref_rows)
  inputs
}

## ============================================================================
## 5. After 020: separate real species from thresholds
## ============================================================================

#' Split a 020 results table into real species and thresholds
#'
#' Steps:
#'   1. mark REF_ rows and read their ref_set and zone from the uCode
#'   2. thresholds: one row per `keys` combination (group x scenario x variant) and ref_set,
#'      with t_yellow and t_red from `score_col`. Only keys + ref_set identify a row, so any
#'      other per-species column in results (counts, notes) can't split a threshold pair
#'   3. stop if a combination has more than one score for the same reference species
#'   4. species: the remaining rows
#'
#' @param results   results_all_animal / results_all_plant (or any table with uCode + score_col)
#' @param score_col score that becomes the threshold
#' @param keys      columns that identify one coin; those not in results are skipped
#' @return list($species, $thresholds)
split_reference_results <- function(results, score_col = "score_vuln",
                                    keys = c("group", "scenario", "variant")) {
  keys <- intersect(keys, names(results))
  is_ref <- startsWith(as.character(results$uCode), "REF_")
  parsed <- ref_parse(results$uCode[is_ref])
  
  refs <- results[is_ref, ] |>
    dplyr::transmute(
      dplyr::across(dplyr::all_of(keys)),
      ref_set = parsed$ref_set,
      zone = paste0("t_", parsed$zone),
      value = .data[[score_col]],
    )
  
  dup <- dplyr::count(refs, dplyr::across(dplyr::all_of(c(keys, "ref_set", "zone")))) |>
    dplyr::filter(.data$n > 1)
  if (nrow(dup) > 0) {
    stop("More than one score for the same reference species in ", nrow(dup),
         " coin(s); first: ", paste(unlist(dup[1, c(keys, "ref_set", "zone")]), collapse = " / "),
         ". Check results for duplicated REF_ rows.", call. = FALSE)
  }
  
  thresholds <- tidyr::pivot_wider(refs, names_from = "zone", values_from = "value")
  list(species = results[!is_ref, ], thresholds = thresholds)
}

#' Read group, ref_set and zone from reference-species uCodes
#' REF_<group>_<set>_<zone>; the older REF_<group>_<zone> gives ref_set "base".
ref_parse <- function(uCode) {
  parts <- strsplit(as.character(uCode), "_", fixed = TRUE)
  tibble::tibble(
    group   = purrr::map_chr(parts, \(x) x[2]),
    ref_set = purrr::map_chr(parts, \(x) if (length(x) >= 4) paste(x[3:(length(x) - 1)], collapse = "_") else "base"),
    zone    = purrr::map_chr(parts, \(x) x[length(x)]),
  )
}