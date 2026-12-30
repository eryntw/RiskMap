#' Table of the reason for linking each trait to its stressor
#'
#' Uses write_citations(), so the text can hold citations such as [@Butt2022].
#'
#' @param x read_justifications() output
#' @param caption table caption
#' @param bib_file,csl_file paths of the bib file and the citation style
#' @return gt table, grouped by stressor
justify_table <- function(x, caption, bib_file, csl_file) {
  html <- knitr::is_html_output()
  tbl  <- x |>
    dplyr::mutate(Justification = write_citations(Justification, bib_file, csl_file, html = html)) |>
    gt::gt(groupname_col = "Stressor", caption = caption) |>
    gt::tab_style(gt::cell_text(weight = "bold"), gt::cells_row_groups())
  # keep the links to the reference list; write_citations() has already escaped the rest of the text
  if (html) gt::fmt_passthrough(tbl, columns = Justification, escape = FALSE) else tbl
}
