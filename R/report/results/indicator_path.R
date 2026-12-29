#' Path of an indicator in the hierarchy, from the top composite indicator down to itself
#'
#' @param code iCode of the indicator
#' @param meta iMeta table of the coin, with iCode and Parent
#' @return character vector of iCodes, e.g. c("vuln", "status", "range", "aoo")
indicator_path <- function(code, meta) {
  parent <- meta$Parent[match(code, meta$iCode)]
  if (is.na(parent)) code else c(indicator_path(parent, meta), code)
}
