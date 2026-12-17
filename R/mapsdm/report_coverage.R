## Species coverage reporting (general; used by 030 and 040, picked up by tar_source()) ##

# columns that may hold the species name, in order of preference
taxon_candidates <- c("taxa", "uCode", "species", "sa_taxa", "search_term")

clean_taxon <- function(x) {
  x |>
    stringr::str_replace_all("_", " ") |>
    stringr::str_squish()
}

# first of the candidate species columns present in a table
find_taxon_col <- function(tbl, candidates = taxon_candidates) {
  found <- intersect(candidates, names(tbl))
  if (length(found) == 0) {
    stop("No species column found. Columns are: ",
         paste(names(tbl), collapse = ", "))
  }
  found[1]
}

# species names of a table, cleaned and unique. `col` is tried first.
taxa_of <- function(tbl, col = NULL) {
  unique(clean_taxon(tbl[[find_taxon_col(tbl, unique(c(col, taxon_candidates)))]]))
}

# Where does each species show up, and where does it drop out?
#
# pressure  table of all species (universe unless `species` is given)
# coins     scored species (vuln_results): one row per species x scenario/variant
# final     NAMED LIST of `final` SDM tables, one per boundary (sdm_tables in 030)
# sdm_meta  SDM metadata (prep_sdm_meta())
# matched   scores matched to SDMs (vuln_sdm_tbl)
# mapped    rows actually used for maps (defaults to `matched`; epbc_sdm_tbl in 040)
# species   optional subset to report on (e.g. EPBC species); default = all of pressure
# cols      named list overriding species column names, e.g. list(coins = "uCode")
# Any table left NULL is skipped: its in_* column is NA and its step is not tested.
#
# `reason` is the first step a species fails, in this order:
# pressure -> coins -> SDM available -> sdm_meta -> matched -> mapped
report_coverage <- function(pressure,
                            coins = NULL,
                            final = NULL,
                            sdm_meta = NULL,
                            matched = NULL,
                            mapped = matched,
                            species = NULL,
                            cols = list(),
                            path_col = "path") {
  stopifnot(
    "final must be a named list of tables" =
      is.null(final) || (is.list(final) && !is.null(names(final)))
  )
  cols <- utils::modifyList(
    list(pressure = "sa_taxa", coins = "uCode", sdm_meta = "search_term"),
    cols
  )
  
  ## universe ##
  pressure_taxa <- clean_taxon(
    pressure[[find_taxon_col(pressure, unique(c(cols$pressure, taxon_candidates)))]]
  )
  if (anyDuplicated(pressure_taxa)) {
    warning("pressure has duplicated species; using the first row of each")
  }
  universe <- if (is.null(species)) unique(pressure_taxa) else unique(clean_taxon(species))
  
  ## attributes taken from pressure ##
  p_info <- tibble::tibble(taxon = pressure_taxa)
  p_info$epbc_status <- if ("epbc_status" %in% names(pressure)) {
    pressure$epbc_status
  } else {
    NA_integer_
  }
  p_info$has_pressure_sdm_path <- if (path_col %in% names(pressure)) {
    !is.na(pressure[[path_col]])
  } else {
    NA
  }
  p_info <- dplyr::distinct(p_info, taxon, .keep_all = TRUE)
  
  presence <- function(tbl, col = NULL) {
    if (is.null(tbl)) NA else universe %in% taxa_of(tbl, col)
  }
  n_rows <- function(tbl, col = NULL) {
    if (is.null(tbl)) return(rep(NA_integer_, length(universe)))
    tab <- table(clean_taxon(tbl[[find_taxon_col(tbl, unique(c(col, taxon_candidates)))]]))
    dplyr::coalesce(as.integer(tab[universe]), 0L)
  }
  
  out <- tibble::tibble(taxon = universe) |>
    dplyr::left_join(p_info, by = "taxon")
  out$in_pressure <- universe %in% pressure_taxa
  
  ## coins ##
  out$in_coins <- presence(coins, cols$coins)
  if (!is.null(coins) && "group" %in% names(coins)) {
    coin_col <- find_taxon_col(coins, unique(c(cols$coins, taxon_candidates)))
    groups <- coins |>
      dplyr::mutate(taxon = clean_taxon(.data[[coin_col]])) |>
      dplyr::distinct(taxon, group) |>
      dplyr::group_by(taxon) |>
      dplyr::summarise(coin_group = paste(sort(group), collapse = ", "), .groups = "drop")
    out <- dplyr::left_join(out, groups, by = "taxon")
  }
  
  ## final tables: one column per boundary, plus "any" ##
  for (nm in names(final)) {
    out[[paste0("in_final_", nm)]] <- universe %in% taxa_of(final[[nm]])
  }
  out$in_final <- if (length(final)) {
    rowSums(as.matrix(dplyr::select(out, dplyr::starts_with("in_final_")))) > 0
  } else {
    NA
  }
  
  ## sdm_meta ##
  out$in_sdm_meta <- presence(sdm_meta, cols$sdm_meta)
  if (!is.null(sdm_meta)) {
    meta_col <- find_taxon_col(sdm_meta, unique(c(cols$sdm_meta, taxon_candidates)))
    extra <- sdm_meta |>
      dplyr::mutate(taxon = clean_taxon(.data[[meta_col]])) |>
      dplyr::group_by(taxon) |>
      dplyr::summarise(
        sdm_meta_regions = if ("region" %in% names(sdm_meta)) {
          paste(sort(unique(.data$region)), collapse = ", ")
        } else NA_character_,
        sdm_meta_use = if ("use" %in% names(sdm_meta)) {
          paste(sort(unique(.data$use)), collapse = ", ")
        } else NA_character_,
        .groups = "drop"
      )
    out <- dplyr::left_join(out, extra, by = "taxon")
  }
  
  ## matched and mapped ##
  out$in_matched <- presence(matched)
  out$in_mapped <- presence(mapped)
  out$n_map_rows <- n_rows(mapped) # scenario x group x region rows per species
  
  ## reason: first step that fails (x %in% FALSE is TRUE only when known to be FALSE) ##
  out |>
    dplyr::mutate(
      reason = dplyr::case_when(
        !in_pressure ~ "not_in_pressure",
        in_mapped %in% TRUE ~ "mapped",
        in_coins %in% FALSE & (in_final %in% TRUE | in_sdm_meta %in% TRUE) ~ "not_in_coins_has_sdm",
        in_coins %in% FALSE ~ "not_in_coins",
        in_sdm_meta %in% FALSE & in_final %in% TRUE ~ "in_final_not_in_sdm_meta",
        in_sdm_meta %in% FALSE & in_final %in% FALSE &
          has_pressure_sdm_path %in% TRUE ~ "not_in_final_tables",
        in_sdm_meta %in% FALSE & in_final %in% FALSE ~ "no_sdm",
        in_sdm_meta %in% FALSE ~ "not_in_sdm_meta",
        in_matched %in% FALSE ~ "in_sdm_meta_not_matched",
        in_mapped %in% FALSE ~ "matched_not_mapped",
        TRUE ~ "unresolved" # a table needed for the decision was not supplied
      ),
      .after = taxon
    ) |>
    dplyr::arrange(reason, taxon)
}

# File I/O kept separate: writes the table and returns the path (format = "file")
write_report_csv <- function(tbl, path) {
  fs::dir_create(fs::path_dir(path))
  readr::write_csv(tbl, path)
  as.character(path)
}