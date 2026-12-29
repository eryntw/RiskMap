#' Range of percentages as text, e.g. "12.0% to 45.3%", or one value if all are the same
#'
#' Uses pct().
#'
#' @param x numeric vector of percentages (0 to 100)
#' @return one string
pct_range <- function(x) {
  paste(unique(pct(range(x))), collapse = " to ")
}
