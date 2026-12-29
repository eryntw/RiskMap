#' Format areas in km2 as whole numbers with a thousands separator, e.g. "12,345"
#'
#' @param x numeric vector of areas in km2
#' @return character vector; areas between 0 and 1 are shown as "<1"
km2 <- function(x) {
  dplyr::if_else(x > 0 & x < 1, "<1", format(round(x), big.mark = ",", trim = TRUE))
}
