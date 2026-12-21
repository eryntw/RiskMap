# Readiness check before the 030 maps are built.
#
# Problems are sorted by how serious they are:
#   ERROR   (stops the target)  a map in the grid has no species at all, so it cannot be built
#   WARNING (target still runs) maps will build, but some species may be missing or odd:
#     - scored species whose SDM file does not exist (left off the map)
#     - rows with an NA score (contribute nothing to the map)
#     - a species listed twice in the same map (counted twice in the max)
#     - REF_ reference species in the table (they have no SDM and should not be mapped)
# When nothing is wrong it prints a one-line "ready" message.
#
# Only the regions in `grid` are checked, so a temporary region filter in 030_mapsdm.R
# is respected.
#
# vuln_sdm: list($data, $diagnostics) from match_by_variant();
#           data needs scenario, group, region, variant, uCode, score (has_file optional);
#           diagnostics is a list named by variant, each with $missing_files.
# grid:     the scenario x group x region x map_variant grid.
#
# Returns (invisibly) a report list, readable later with tar_read(vuln_sdm_ok):
#   $status         "ok" or "warning"
#   $maps           one row per grid map: species counts and a status
#   $missing_files  scored species whose SDM file does not exist
#   $duplicates     species listed more than once in a map
#   $ref_rows       REF_ rows found in the table
check_vuln_sdm <- function(vuln_sdm, grid) {
  
  d <- vuln_sdm$data
  stopifnot("vuln_sdm$data needs a `variant` column" = "variant" %in% names(d))
  keys <- c("scenario", "group", "region", "variant")
  
  ## step 1: the maps the grid asks for (regions in the grid only) ##
  need <- dplyr::distinct(grid, .data$scenario, .data$group, .data$region, variant = .data$map_variant)
  d <- dplyr::filter(d, .data$region %in% unique(grid$region))
  
  ## step 2: species found for each of those maps ##
  have <- d |>
    dplyr::group_by(dplyr::across(dplyr::all_of(keys))) |>
    dplyr::summarise(
      n_species = dplyr::n_distinct(.data$uCode),
      n_na_score = sum(is.na(.data$score)),
      n_no_file = if ("has_file" %in% names(d)) sum(!.data$has_file %in% TRUE) else 0L,
      .groups = "drop"
    )
  maps <- need |>
    dplyr::left_join(have, by = keys) |>
    dplyr::mutate(
      dplyr::across(c("n_species", "n_na_score", "n_no_file"), \(x) dplyr::coalesce(x, 0L)),
      status = dplyr::case_when(
        .data$n_species == 0 ~ "ERROR: no species",
        .data$n_no_file > 0 | .data$n_na_score > 0 ~ "warning",
        .default = "ok"
      )
    )
  
  ## step 3: scored species pointing to SDM files that do not exist ##
  ## (bind_rows() of only NULLs has no columns, so filter only when there are rows)
  missing_files <- purrr::imap(vuln_sdm$diagnostics, \(x, v) {
    if (is.null(x$missing_files) || nrow(x$missing_files) == 0) return(NULL)
    dplyr::mutate(x$missing_files, variant = v)
  }) |>
    dplyr::bind_rows()
  if (nrow(missing_files) > 0 && "region" %in% names(missing_files)) {
    missing_files <- dplyr::filter(missing_files, .data$region %in% unique(grid$region))
  }
  
  ## step 4: other things that would quietly distort a map ##
  duplicates <- d |>
    dplyr::count(dplyr::across(dplyr::all_of(c(keys, "uCode"))), name = "n_rows") |>
    dplyr::filter(.data$n_rows > 1)
  ref_rows <- dplyr::filter(d, startsWith(as.character(.data$uCode), "REF_"))
  
  ## step 5: report ##
  n_maps <- nrow(maps)
  errors <- dplyr::filter(maps, .data$status == "ERROR: no species")
  
  warn_lines <- c(
    if (nrow(missing_files) > 0)
      sprintf("%d scored species have no SDM file (%d file(s); first: %s)",
              dplyr::n_distinct(missing_files[[intersect(c("uCode", "search_term", "path"), names(missing_files))[1]]]),
              if ("path" %in% names(missing_files)) dplyr::n_distinct(missing_files$path) else nrow(missing_files),
              if ("path" %in% names(missing_files)) utils::head(unique(missing_files$path), 1) else "see $missing_files"),
    if (sum(maps$n_na_score) > 0)
      sprintf("%d row(s) with an NA score across %d map(s)",
              sum(maps$n_na_score), sum(maps$n_na_score > 0)),
    if (nrow(duplicates) > 0)
      sprintf("%d species listed more than once in the same map (see $duplicates)",
              dplyr::n_distinct(duplicates$uCode)),
    if (nrow(ref_rows) > 0)
      sprintf("%d REF_ reference row(s) in the table; filter them out before mapping",
              nrow(ref_rows))
  )
  
  report <- list(
    status = if (length(warn_lines) > 0) "warning" else "ok",
    maps = maps,
    missing_files = missing_files,
    duplicates = duplicates,
    ref_rows = ref_rows
  )
  
  ## errors stop the target; the summary says which maps ##
  if (nrow(errors) > 0) {
    stop(paste(c(
      sprintf("%d of %d map(s) have no species and cannot be built:", nrow(errors), n_maps),
      utils::capture.output(print(dplyr::select(errors, dplyr::all_of(keys)), n = Inf)),
      if (length(warn_lines) > 0) c("Also:", paste("-", warn_lines))
    ), collapse = "\n"), call. = FALSE)
  }
  
  ## warnings: the target still succeeds; they show in tar_make() and tar_meta(fields = warnings) ##
  if (length(warn_lines) > 0) {
    warning(paste(c(sprintf("%d map(s) can be built, but check:", n_maps), paste("-", warn_lines),
                    "Details: tar_read(vuln_sdm_ok)"), collapse = "\n"), call. = FALSE)
  } else {
    message(sprintf("All %d map(s) ready: %d-%d species per map, every SDM file found.",
                    n_maps, min(maps$n_species), max(maps$n_species)))
  }
  
  invisible(report)
}