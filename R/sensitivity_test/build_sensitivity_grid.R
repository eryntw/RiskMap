## build_sensitivity_grid ##
# One row per scenario x group x variant, with the symbol of the base input
# object in `base`. YAML variants apply to every scenario/group (or only to
# the groups listed under `groups:`); leave-one-out variants are generated
# from the base iMeta, one per stressor the scenario still has.
# settings: parsed scenarios.yaml
# inputs:   named list of base inputs per group, e.g. list(animal = coin_a, plant = coin_p)
build_sensitivity_grid <- function(settings, inputs) {
  
  ## scenario x group combinations present in the YAML ##
  combos <- purrr::imap(settings$scenarios, \(by_group, scn) {
    tibble::tibble(scenario = scn, group = names(by_group))
  }) |>
    dplyr::bind_rows()
  
  ## variants defined in the YAML ##
  yaml_rows <- purrr::imap(settings$variants, \(v, nm) {
    keep <- if (is.null(v$groups)) combos else
      dplyr::filter(combos, group %in% unlist(v$groups))
    dplyr::mutate(keep, variant = nm, extra_drop = NA_character_)
  }) |>
    dplyr::bind_rows()
  
  ## leave-one-stressor-out variants ##
  loo_rows <- NULL
  if (!is.null(settings$leave_one_out)) {
    parent <- settings$leave_one_out$parent
    loo_rows <- purrr::pmap(combos, \(scenario, group) {
      meta      <- inputs[[group]]$iMeta
      dropped   <- unlist(settings$scenarios[[scenario]][[group]]$drop)
      stressors <- setdiff(meta$iCode[meta$Parent %in% parent], dropped)
      if (!length(stressors)) return(NULL)
      tibble::tibble(scenario = scenario, group = group,
                     variant = paste0("no_", stressors), extra_drop = stressors)
    }) |>
      dplyr::bind_rows()
  }
  
  grid <- dplyr::bind_rows(yaml_rows, loo_rows)
  stopifnot("variants must include 'baseline'" = "baseline" %in% grid$variant)
  
  ## base input object for each row: the variant's override, else the default ##
  base_name <- purrr::map2_chr(grid$variant, grid$group, \(v, g) {
    ov <- settings$variants[[v]]$inputs[[g]]       # NULL for most variants
    if (is.null(ov)) settings$inputs[[g]] else ov
  })
  grid$base <- rlang::syms(base_name)
  
  grid                                              # must be the last line
}