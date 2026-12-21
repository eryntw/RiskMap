#' Decide which indicators get a log transform, and build COINr indiv_specs
#'
#' Rule (all must hold for a column to be flagged):
#'   1. continuous: more than `min_unique` distinct values
#'   2. non-negative (no negative values)
#'   3. right-skewed: skewness > `skew_thresh` OR spans more than
#'      `span_thresh` orders of magnitude (max / smallest positive value)
#'
#' Flags are worked out from real species only: reference species (uCode starting
#' `ref_prefix`) are left out so their in-between values can't change a column's class.
#' The transform itself is still applied to whole columns (reference rows included) by
#' COINr::Treat().
#'
#' Each flagged column gets f_pass = "always_fail", so Treat() always applies the log
#' (by default it skips columns that already pass check_SkewKurt()). f2 is set to the same
#' function because, after f1, the check still "fails" and Treat() applies f2 to the
#' original values; with f2 = f1 the result is always log_fun(x).
#'
#' @param data        wide data frame, one row per species
#' @param exclude     non-indicator columns (ids, names, grouping)
#' @param min_unique  columns with this many distinct values or fewer count as ordinal/binary
#' @param skew_thresh skewness above which a column is right-skewed
#' @param span_thresh orders of magnitude above which a column is right-skewed
#' @param log_fun     COINr treatment function name used for flagged columns
#' @param na_rm       passed to the COINr treatment function
#' @param ref_prefix  uCode prefix of reference species, left out of the flag rule
#' @return list: $flags (descriptive table) and $indiv_specs (for Treat())
flag_log_transform <- function(data,
                               exclude     = c("uCode", "uName"),
                               min_unique  = 6,
                               skew_thresh = 2,
                               span_thresh = 2,
                               log_fun     = "log_CT",
                               na_rm       = TRUE,
                               ref_prefix  = "REF_") {
  
  ## real species only for the rule ##
  if ("uCode" %in% names(data)) {
    data <- dplyr::filter(data, !startsWith(as.character(.data$uCode), ref_prefix))
  }
  
  num <- data |>
    dplyr::select(tidyselect::where(is.numeric), -dplyr::any_of(exclude))
  
  skew <- function(x) {
    if (length(x) < 3) return(NA_real_)
    m <- mean(x); s <- sqrt(mean((x - m)^2))
    if (s == 0) NA_real_ else mean((x - m)^3) / s^3
  }
  
  flags <- dplyr::bind_rows(lapply(names(num), function(nm) {
    x <- num[[nm]]
    x <- x[is.finite(x)]
    
    if (!length(x)) {
      return(tibble::tibble(indicator = nm, n_unique = 0L, min = NA_real_,
                            max = NA_real_, n_zero = 0L, skew = NA_real_,
                            span = NA_real_))
    }
    
    pos <- x[x > 0]
    tibble::tibble(
      indicator = nm,
      n_unique  = dplyr::n_distinct(x),
      min       = min(x),
      max       = max(x),
      n_zero    = sum(x == 0),
      skew      = skew(x),
      span      = if (length(pos)) log10(max(pos) / min(pos)) else NA_real_
    )
  })) |>
    dplyr::mutate(
      reason = dplyr::case_when(
        n_unique <= 1           ~ "constant or all-NA: drop or check",
        n_unique <= min_unique  ~ "ordinal/binary: no transform",
        min < 0                 ~ "negative values: no log",
        skew > skew_thresh | span > span_thresh ~ "continuous + right-skewed: log",
        TRUE                    ~ "continuous but not skewed: no transform"
      ),
      log_transform = reason == "continuous + right-skewed: log",
      note = dplyr::if_else(log_transform & n_zero > 0,
                            "zeros present: check for structural zeros (e.g. non-flyers)",
                            NA_character_)
    )
  
  make_spec <- function(flag) {
    if (!flag) return("none")
    para <- if (log_fun %in% c("log_CT", "log_CT_plus")) list(na.rm = na_rm) else list()
    list(f1 = log_fun, f1_para = para,
         f2 = log_fun, f2_para = para,      # same function, so the result is always log_fun(x)
         f_pass = "always_fail")            # never "passes", so the log is always applied
  }
  
  indiv_specs <- stats::setNames(lapply(flags$log_transform, make_spec), flags$indicator)
  
  message("Log-transform flagged: ",
          paste(flags$indicator[flags$log_transform], collapse = ", "))
  
  list(flags = flags, indiv_specs = indiv_specs)
}

## always_fail ##
# Pass/fail function for COINr::Treat() that never passes, so the treatment given in f1
# (and f2) is always applied. COINr otherwise skips treatment for any indicator that already
# passes check_SkewKurt() (|skew| < 2 or kurtosis < 3.5), even if it was flagged for a log.
always_fail <- function(x, ...) list(Pass = FALSE)