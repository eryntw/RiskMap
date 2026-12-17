## Helpers to trace a single unit (species) through a COINr coin, to find the
## stage at which its values disappear (name mismatch, missing raw data,
## dat_thresh in Aggregate(), or the final Exposure + Status combination).

## 1. find the unit, with fuzzy fallback ##
# Returns the exact uCode if present; otherwise errors and lists near matches,
# so that a naming mismatch ("Brachyscome muelleri" vs "Brachyscome_muelleri",
# a synonym, or a subspecies suffix) shows up straight away.
find_unit <- function(coin, ucode, dset = "Raw") {
  ucodes <- coin$Data[[dset]]$uCode
  if (ucode %in% ucodes) {
    return(ucode)
  }
  genus <- stringr::str_extract(ucode, "^[^_ ]+")
  near <- ucodes[stringr::str_detect(ucodes, stringr::regex(genus, ignore_case = TRUE))]
  stop(
    glue::glue(
      "uCode '{ucode}' is not in dset '{dset}' of this coin.\n",
      "Units sharing the genus '{genus}': ",
      "{if (length(near) == 0) '<none>' else paste(near, collapse = ', ')}\n",
      "If <none>, the species was dropped before the coin was built ",
      "(input join or data-deficient filter)."
    ),
    call. = FALSE
  )
}

## 2. trace every indicator / aggregate across every dset ##
# One row per iCode, one column per dset the coin holds (Raw, Treated,
# Normalised, Aggregated, ...), plus Level / Parent / Weight from iMeta.
# Read it bottom-up: the first column where a value goes NA is the culprit.
trace_unit <- function(coin, ucode) {
  ucode <- find_unit(coin, ucode)
  
  imeta <- coin$Meta$Ind |>
    dplyr::filter(Type %in% c("Indicator", "Aggregate")) |>
    dplyr::select(iCode, iName, Level, Parent, Weight, Type)
  
  dsets <- names(coin$Data)
  
  purrr::map(dsets, \(d) {
    coin$Data[[d]] |>
      dplyr::filter(uCode == ucode) |>
      dplyr::select(uCode, dplyr::any_of(imeta$iCode)) |>
      tidyr::pivot_longer(-uCode, names_to = "iCode", values_to = "value") |>
      dplyr::mutate(dset = d)
  }) |>
    purrr::list_rbind() |>
    tidyr::pivot_wider(names_from = dset, values_from = value) |>
    # right_join so iCodes absent from every dset still appear (as all-NA)
    dplyr::right_join(imeta, by = "iCode") |>
    dplyr::relocate(iCode, iName, Type, Level, Parent, Weight) |>
    dplyr::arrange(dplyr::desc(Level), Parent, iCode)
}

## 3. explain each aggregate: was it NA because of dat_thresh? ##
# For every parent node, count how many children have a value in the
# aggregated dset and compare with the dat_thresh used in Aggregate().
# reason:
#   "below dat_thresh"     -> NA by design (too few children available)
#   "children ok, parent NA" -> something else (e.g. a_gmean got a value <= 0,
#                               or the parent was overwritten later)
#   "all children NA"      -> problem is further down, keep tracing
explain_aggregates <- function(trace, dat_thresh = 0.5, agg_dset = "Aggregated") {
  stopifnot(agg_dset %in% names(trace))
  
  children <- trace |>
    dplyr::filter(!is.na(Parent)) |>
    dplyr::group_by(Parent) |>
    dplyr::summarise(
      n_children = dplyr::n(),
      n_avail = sum(!is.na(.data[[agg_dset]])),
      missing_children = paste(iCode[is.na(.data[[agg_dset]])], collapse = ", "),
      .groups = "drop"
    ) |>
    dplyr::mutate(prop_avail = n_avail / n_children)
  
  parents <- trace |>
    dplyr::select(iCode, Level, parent_value = dplyr::all_of(agg_dset))
  
  children |>
    dplyr::left_join(parents, by = c("Parent" = "iCode")) |>
    dplyr::mutate(
      reason = dplyr::case_when(
        !is.na(parent_value) ~ "ok",
        n_avail == 0 ~ "all children NA",
        prop_avail < dat_thresh ~ "below dat_thresh",
        TRUE ~ "children ok, parent NA"
      ),
    ) |>
    dplyr::arrange(dplyr::desc(Level))
}

## 4. scope: how many species share the problem? ##
# final_tbl: the table where Exposure and Status are combined.
# Lists species with an Exposure score but NA Status, alongside any
# conservation-status column, so you can see whether threatened species are
# systematically affected.
scope_missing_status <- function(final_tbl,
                                 exposure_col,
                                 status_col,
                                 listing_cols = NULL) {
  final_tbl |>
    dplyr::filter(!is.na({{ exposure_col }}), is.na({{ status_col }})) |>
    dplyr::select(uCode, {{ exposure_col }}, {{ status_col }}, dplyr::any_of(listing_cols))
}