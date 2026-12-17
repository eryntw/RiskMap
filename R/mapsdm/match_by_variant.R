## map_variants.R ##
## Helpers shared by 030_mapsdm.R and 040_map_epbc.R for mapping more than
## one coin variant (e.g. baseline and impute).

## read_map_results ##
# All scenario x variant results for the variants listed under maps: variants
# in scenarios.yaml, both species groups bound together.
read_map_results <- function(results_names, store, map_variants) {
  out <- purrr::map(results_names, \(nm) targets::tar_read_raw(nm, store = store)) |>
    dplyr::bind_rows() |>
    dplyr::filter(variant %in% map_variants)
  
  missing <- setdiff(map_variants, unique(out$variant))
  if (length(missing)) {
    stop("Variants listed under maps: variants but not built in 020: ",
         paste(missing, collapse = ", "), call. = FALSE)
  }
  out
}

## match_by_variant ##
# Runs match_scores_to_sdms() once per variant, so species rows are never
# merged across variants, then adds a `variant` column (the function itself
# does not keep it). $diagnostics becomes a list named by variant.
match_by_variant <- function(vuln_results, sdm_meta, map_variants, ...) {
  res <- purrr::map(map_variants, \(v) {
    match_scores_to_sdms(dplyr::filter(vuln_results, variant == v), sdm_meta, ...)
  }) |>
    rlang::set_names(map_variants)
  
  data <- purrr::imap(res, \(r, v) dplyr::mutate(r$data, variant = v)) |>
    purrr::list_rbind()
  
  list(data = data, diagnostics = purrr::map(res, "diagnostics"))
}