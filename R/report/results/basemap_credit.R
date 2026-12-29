#' Credit that Esri requires on or near a static map
#'
#' @param provider provider name used in get_basemap()
#' @return one string for the figure caption
basemap_credit <- function(provider) {
  paste0("Satellite image: ", maptiles::get_credit(provider), ". Copyright \u00a9 ", format(Sys.Date(), "%Y"),
         " Esri and its licensors, used under licence")
}
