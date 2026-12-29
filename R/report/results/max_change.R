#' Largest change in no-go share between the main result and an alternative, in percentage points
#'
#' @param main,alternative numeric vectors of no-go shares (%), one value per map, in the same order
#' @return one string with one decimal, e.g. "3.2"
max_change <- function(main, alternative) {
  sprintf("%.1f", max(abs(alternative - main)))
}
