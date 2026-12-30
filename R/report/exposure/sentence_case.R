#' Names in sentence case: "Habitat Conversion" becomes "Habitat conversion" ("PV" is kept)
#'
#' Used in 0021_exposure_indicator.Rmd and 0030_results.Rmd.
#'
#' @param x character vector
sentence_case <- function(x) gsub("(?<= )([A-Z])(?=[a-z])", "\\L\\1", x, perl = TRUE)
