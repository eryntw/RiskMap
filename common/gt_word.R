# gt_word.R: Word only. Lets gt tables keep their number, caption and the DEW style.
#
# gt drops the caption in Word, so bookdown cannot number the table and every
# \@ref(tab:...) to it prints "??". This file replaces how gt tables are printed:
# in Word the caption is written above the table, and the table uses the "Table"
# style in Styles.docx. HTML output is not changed.
#
# Sourced by the setup chunk in index.Rmd. In the chapters, just write
#   gt::gt(x, caption = "...")
# in a chunk with a label, and refer to it with \@ref(tab:<label>).

## column widths: the longest word of each column, plus a share of the space left ##
gt_col_share <- function(cells, line_chars = 90) { # about 90 characters fit across the page
  n_cols <- max(lengths(cells))
  # merged cells (spanners, row groups) do not line up with the columns, so skip those rows
  cells  <- purrr::keep(cells, \(x) length(x) == n_cols && !any(stringr::str_detect(x, "<w:gridSpan")))
  if (length(cells) == 0) return(rep(1 / n_cols, n_cols))
  
  text <- purrr::map(cells, \(x) {
    stringr::str_extract_all(x, "(?<=>)[^<>]+(?=</w:t>)") |> purrr::map_chr(\(s) paste(s, collapse = " "))
  })
  longest <- function(f) purrr::map(text, \(x) purrr::map_dbl(x, f)) |> purrr::reduce(pmax)
  # + 3 for the cell margins and the bold header
  word <- longest(\(s) max(nchar(stringr::str_split_1(s, "\\s+")))) * 1.15 + 3
  cell <- pmax(longest(nchar) + 3, word)
  
  spare <- max(line_chars - sum(word), 0)
  extra <- cell - word
  width <- word + if (sum(extra) > 0) pmin(spare * extra / sum(extra), extra) else 0
  width / sum(width)
}

## gt's Word XML -> same table, in the DEW table style ##
style_gt_xml <- function(xml) {
  rows  <- stringr::str_extract_all(xml, "(?s)<w:tr>.*?</w:tr>")[[1]]
  cells <- stringr::str_extract_all(rows, "(?s)<w:tc>.*?</w:tc>")
  
  # gt keeps every table on one page; let tables of more than 10 rows break, but keep
  # the header and row-group labels (merged cells) with the row below
  if (length(rows) > 10) {
    can_break <- !stringr::str_detect(rows, "<w:tblHeader|<w:gridSpan")
    for (row in unique(rows[can_break])) {
      xml <- stringr::str_replace_all(xml, stringr::fixed(row), stringr::str_remove_all(row, "<w:keepNext/>"))
    }
  }
  
  # share of the page width for each column, so that words do not split
  share <- gt_col_share(cells)
  
  # full width, header row styled by the "Table" style (bold, grey fill)
  tbl_pr <- paste0(
    "<w:tblPr><w:tblStyle w:val=\"Table\"/><w:tblW w:w=\"5000\" w:type=\"pct\"/>",
    "<w:tblLook w:firstRow=\"1\" w:lastRow=\"0\" w:firstColumn=\"0\" w:lastColumn=\"0\" ",
    "w:noHBand=\"1\" w:noVBand=\"1\"/></w:tblPr>",
    "<w:tblGrid>", paste0("<w:gridCol w:w=\"", round(share * 9600), "\"/>", collapse = ""), "</w:tblGrid>"
  )
  
  xml |>
    stringr::str_replace("(?s)<w:tblPr>.*?</w:tblPr>", tbl_pr) |>
    # no vertical lines, as in the HTML version
    stringr::str_replace_all("<w:(start|end) w:val=\"single\"[^>]*></w:\\1>", "") |>
    # template font and size; fonts and sizes set with gt::tab_style() are kept
    stringr::str_replace_all("<w:rFonts w:ascii=\"Calibri\" w:hAnsi=\"Calibri\"/>", "") |>
    stringr::str_replace_all("<w:sz w:val=\"20\"/>", "") |>
    stringr::str_replace_all("<w:pPr>", "<w:pPr><w:pStyle w:val=\"Compact\"/>") |>
    # alignment names that every Word version reads
    stringr::str_replace_all("<w:jc w:val=\"end\"/>", "<w:jc w:val=\"right\"/>") |>
    stringr::str_replace_all("<w:jc w:val=\"start\"/>", "<w:jc w:val=\"left\"/>")
}

## called by knitr for every gt table ##
knit_print_gt <- local({
  loadNamespace("gt") # gt registers its own printing first; ours then replaces it
  gt_default <- utils::getS3method("knit_print", "gt_tbl", envir = asNamespace("knitr"))
  
  function(x, ...) {
    if (!knitr::pandoc_to("docx")) return(gt_default(x, ...))
    
    caption <- x[["_options"]] |>
      dplyr::filter(parameter == "table_caption") |>
      dplyr::pull(value) |>
      unlist()
    if (length(caption) == 0 || is.na(caption)) {
      caption_md <- ""
    } else {
      # bookdown swaps (\#tab:label) for the table number
      caption_md <- paste0("::: {custom-style=\"Table caption\"}\n",
                           "<caption>(\\#tab:", knitr::opts_current$get("label"), ")", caption, "</caption>\n",
                           ":::\n\n")
    }
    
    # a gt::tab_header() title, if any, goes inside the table
    xml <- style_gt_xml(as.character(gt::as_word(x, caption_location = "embed")))
    knitr::asis_output(paste0("\n\n", caption_md, "```{=openxml}\n", xml, "\n```\n\n"))
  }
})

registerS3method("knit_print", "gt_tbl", knit_print_gt, envir = asNamespace("knitr"))
