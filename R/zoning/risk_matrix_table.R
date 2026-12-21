#' Risk matrix combining the Exposure zone (rows) and Status zone (columns)
#'
#' Default: symmetric, adding the two zone codes (go 1, application 2, no_go 3):
#'   both go -> go; one red with the other go, or both yellow -> application;
#'   one red with the other at least yellow -> no_go.
#'
#' @param m  NULL for the default, or a list from scenarios.yaml (zoning: risk_matrix:)
#'           with one entry per Exposure zone (go, application, no_go), each a vector of
#'           three zones for Status = go, application, no_go
#' @return 3 x 3 character matrix, rows = Exposure zone, columns = Status zone
risk_matrix_table <- function(m = NULL) {
  if (is.null(m)) {
    m <- list(go          = c("go",          "application", "application"),
              application = c("application", "application", "no_go"),
              no_go       = c("application", "no_go",       "no_go"))
  }
  if (!setequal(names(m), zone_levels) || any(lengths(m) != 3)) {
    stop("risk_matrix needs entries go, application, no_go, each with 3 zones ",
         "(for Status = go, application, no_go).", call. = FALSE)
  }
  out <- do.call(rbind, lapply(zone_levels, \(z) unlist(m[[z]])))
  dimnames(out) <- list(exposure = zone_levels, status = zone_levels)
  bad <- setdiff(out, zone_levels)
  if (length(bad) > 0) stop("Unknown zone(s) in risk_matrix: ", paste(bad, collapse = ", "), call. = FALSE)
  out
}