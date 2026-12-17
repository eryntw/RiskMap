## check_vuln_sdm ##
# Stops with a readable summary if the SDM matching cannot support the maps the
# grid asks for. Only the regions in `grid` are checked, so a temporary
# region filter in 030_mapsdm.R is respected.
# vuln_sdm: list($data, $diagnostics) from match_by_variant();
#           data needs scenario, group, region, variant;
#           diagnostics is a list named by variant, each with $missing_files.
# grid:     the scenario x group x region x map_variant grid.
check_vuln_sdm <- function(vuln_sdm, grid) {
  
  stopifnot("vuln_sdm$data needs a `variant` column" = "variant" %in% names(vuln_sdm$data))
  
  ## 1. every map in the grid must have at least one species ##
  need <- dplyr::distinct(grid, scenario, group, region, variant = map_variant)
  have <- dplyr::count(vuln_sdm$data, scenario, group, region, variant,
                       name = "n_species")
  empty <- need |>
    dplyr::left_join(have, by = c("scenario", "group", "region", "variant")) |>
    dplyr::filter(is.na(n_species))
  
  ## 2. no scored species may point to a file that does not exist ##
  missing <- purrr::imap(vuln_sdm$diagnostics, \(d, v) {
    if (is.null(d$missing_files) || nrow(d$missing_files) == 0) return(NULL)
    dplyr::mutate(d$missing_files, variant = v)
  }) |>
    dplyr::bind_rows() |>
    dplyr::filter(region %in% unique(grid$region))
  
  msg <- character()
  if (nrow(empty)) {
    msg <- c(msg, "Maps with no species:",
             utils::capture.output(print(empty, n = Inf)))
  }
  if (nrow(missing)) {
    msg <- c(msg,
             sprintf("%d SDM file(s) listed in the table do not exist (regions: %s). First:",
                     dplyr::n_distinct(missing$path),
                     paste(unique(missing$region), collapse = ", ")),
             utils::head(unique(missing$path), 3))
  }
  if (length(msg)) stop(paste(msg, collapse = "\n"), call. = FALSE)
  TRUE
}