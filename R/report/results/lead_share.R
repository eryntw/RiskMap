#' Share of no-go ratings where one component is the stricter one, e.g. "44%"
#'
#' @param lead character vector with the stricter component of each no-go rating
#' @param component "exposure", "pressure" or "both"
#' @return one string
lead_share <- function(lead, component) {
  share <- if (length(lead) > 0) 100 * mean(lead == component) else 0
  paste0(round(share), "%")
}
