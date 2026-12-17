## make_idata ##
make_idata <- function(exp, pressure) {
  exp |>
    dplyr::left_join(pressure, by = c("uCode" = "sa_taxa")) |>
    dplyr::mutate(uCode = gsub("\\s+", "_", uCode))
}

## make_coin_p / make_coin_a ##
# sync: output of sync_coinr_inputs(); rd: record-deficient uCodes.
# rd always comes from the NON-imputed data, so both coins keep the same species.
make_coin_p <- function(sync, rd) {
  duplicate_branch(
    iMeta = sync$iMeta, iData = sync$iData,
    branch_root = "recovery", new_parent = "iasplant", suffix = "_ias"
  ) |>
    (\(x) duplicate_branch(
      iMeta = x$iMeta, iData = x$iData,
      branch_root = "dispersal", new_parent = "fragment", suffix = "_frag"
    ))() |>
    (\(x) duplicate_branch(
      iMeta = x$iMeta, iData = x$iData,
      branch_root = "specialisation", new_parent = "pollution", suffix = "_po"
    ))() |>
    remove_branch("iucn_status") |>
    remove_units(rd)
}

make_coin_a <- function(sync, rd) {
  duplicate_branch(
    iMeta = sync$iMeta, iData = sync$iData,
    branch_root = "dispersal", new_parent = "fragment", suffix = "_ias"
  ) |>
    (\(x) duplicate_branch(
      iMeta = x$iMeta, iData = x$iData,
      branch_root = "hb", new_parent = "fragment", suffix = "_frag"
    ))() |>
    (\(x) duplicate_branch(
      iMeta = x$iMeta, iData = x$iData,
      branch_root = "ubag_tolerance", new_parent = "pollution", suffix = "_po"
    ))() |>
    remove_branch("iucn_status") |>
    collapse_to_any("irreplace_feature") |>
    remove_units(rd)
}