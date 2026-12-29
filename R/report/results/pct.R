#' Format percentages for text and tables, e.g. "12.3%"
#'
#' Values that would round to 0% or 100% are shown as "<0.1%" and ">99.9%".
#'
#' @param x numeric vector of percentages (0 to 100)
#' @return character vector
pct <- function(x) {
  dplyr::case_when(x > 0 & x < 0.1    ~ "<0.1%",
                   x < 100 & x > 99.9 ~ ">99.9%",
                   .default = sprintf("%.1f%%", x))
}
