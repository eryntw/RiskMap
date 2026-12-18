#' Collapse an aggregate of 0/1 indicators into one "any" indicator
#'
#' Replaces aggregate `branch_root` and its child indicators with a single
#' indicator equal to the largest child value. For real species (children
#' coded 0/1) this is the same OR rule as before: 1 if any child is 1, 0 if all
#' children are known and 0. Reference species (uCode starting "REF_") may have
#' fractional child values between 0 and 1 (e.g. 0.25 / 0.75), which pass through
#' as their largest value instead of collapsing to 0.
#' COINr sets aggregation methods per level, not per aggregate, so this is how
#' an OR-style rule is applied to one aggregate without affecting its
#' siblings at the same level.
#'
#' The aggregate's row is kept (same iCode, parent, Direction, Weight) and its
#' Type becomes "Indicator"; the child rows and columns are removed. Run it
#' before flag_log_transform() and build_treated_coin(), and after
#' add_reference_rows() if reference species are used.
#'
#' @param x           list with $iMeta and $iData
#' @param branch_root iCode of the aggregate; all children must be indicators
#' @param na_as_zero  if FALSE (default), a species whose known children are all
#'                    below 1 but with at least one NA is NA (unknown); if TRUE,
#'                    its largest known value is used (0 for real species)
#' @param ref_prefix  uCode prefix of reference species, allowed values in [0, 1]
#' @return list with updated $iMeta and $iData
collapse_to_any <- function(x, branch_root, na_as_zero = FALSE, ref_prefix = "REF_") {
  
  kids <- x$iMeta$iCode[x$iMeta$Parent %in% branch_root]
  if (!length(kids)) stop("'", branch_root, "' has no children in iMeta")
  if (any(x$iMeta$Type[x$iMeta$iCode %in% kids] != "Indicator")) {
    stop("All children of '", branch_root, "' must be indicators")
  }
  miss <- setdiff(kids, names(x$iData))
  if (length(miss)) stop("Children missing from iData: ", paste(miss, collapse = ", "))
  
  m <- as.matrix(x$iData[kids])
  is_ref <- startsWith(as.character(x$iData$uCode), ref_prefix)
  
  ## real species must stay 0/1; reference species may be anywhere in [0, 1] ##
  m_real <- m[!is_ref, , drop = FALSE]
  if (!all(m_real %in% c(0, 1) | is.na(m_real))) {
    stop("Children of '", branch_root, "' must be coded 0/1 (or NA) for real species")
  }
  m_ref <- m[is_ref, , drop = FALSE]
  if (any(!is.na(m_ref) & (m_ref < 0 | m_ref > 1))) {
    stop("Reference species values for children of '", branch_root, "' must be between 0 and 1")
  }
  
  ## largest known child value; NA if no child is known ##
  n_known <- rowSums(!is.na(m))
  row_max <- suppressWarnings(apply(m, 1, max, na.rm = TRUE))
  row_max[n_known == 0] <- NA_real_
  any_na <- n_known < ncol(m)
  
  flag <- dplyr::case_when(
    n_known == 0              ~ NA_real_,   # nothing known
    row_max == 1              ~ 1,          # a known 1 decides it
    !any_na | na_as_zero      ~ row_max,    # all known (or NA treated as absent)
    TRUE                      ~ NA_real_    # below 1 so far, but some children unknown
  )
  
  x$iData[[branch_root]] <- flag
  x$iData <- dplyr::select(x$iData, -dplyr::all_of(kids))
  x$iMeta <- x$iMeta |>
    dplyr::filter(!iCode %in% kids) |>
    dplyr::mutate(Type = dplyr::if_else(iCode == branch_root, "Indicator", Type))
  
  message("'", branch_root, "': ", sum(flag[!is_ref] == 1, na.rm = TRUE), " = 1, ",
          sum(flag[!is_ref] == 0, na.rm = TRUE), " = 0, ", sum(is.na(flag[!is_ref])), " NA",
          if (any(is_ref)) paste0("; reference species: ",
                                  paste(x$iData$uCode[is_ref], "=", flag[is_ref], collapse = ", ")))
  x
}