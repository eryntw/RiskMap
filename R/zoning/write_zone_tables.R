#' Write named tables to csv in out_dir; returns paths for a format = "file" target
write_zone_tables <- function(tables, out_dir) {
  fs::dir_create(out_dir)
  purrr::imap_chr(tables, \(tbl, nm) {
    path <- file.path(out_dir, paste0(nm, ".csv"))
    readr::write_csv(tbl, path, na = "")
    path
  }) |>
    unname()
}