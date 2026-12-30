#' Citation keys in text: "[@Butt2022; @Mason2025]" gives "Butt2022" and "Mason2025"
#'
#' Helper of write_citations(), also used in the chunk table-sources of 0060_appendices.Rmd.
#'
#' @param text character vector
#' @return unique keys, without the @
find_keys <- function(text) {
  # an @ inside a word, as in an email address, is not a citation
  keys <- stringr::str_extract_all(text, "(?<![\\w.])@\\w(?:[\\w:.#$%&+?<>~/-]*\\w)?")
  unique(stringr::str_remove(stats::na.omit(unlist(keys)), "^@"))
}

#' Replace citations in table text: "[@Butt2022]" becomes "(Butt et al. 2022)"
#'
#' Needed because pandoc does not read citations inside a gt table. Works for the usual forms:
#' [@Key], [@Key1; @Key2], [@Key, p. 5], [e.g. @Key] and @Key in a sentence. Other text is not changed.
#' Used in 0021_exposure_indicator.Rmd and in justify_table() (0060_appendices.Rmd).
#'
#' @param text character vector; citations are optional
#' @param bib_file,csl_file paths of the bib file and the citation style
#' @param html TRUE to return HTML, with links to the reference list
#' @return `text` with the citations written in the style of the report
write_citations <- function(text, bib_file, csl_file, html = FALSE) {
  as_html <- if (html) htmltools::htmlEscape else identity
  keys    <- find_keys(text)
  if (length(keys) == 0) return(as_html(text))
  
  ## stop if a key is not in the bib file; keys are case sensitive ##
  bib_keys <- stringr::str_match(readLines(bib_file, warn = FALSE), "^\\s*@\\w+\\{\\s*([^,\\s]+)")[, 2]
  missing  <- setdiff(keys, bib_keys)
  if (length(missing) > 0) {
    similar <- bib_keys[match(tolower(missing), tolower(bib_keys))]
    stop("Citation keys not found in ", basename(bib_file), ": ",
         paste0(missing, dplyr::if_else(is.na(similar), "", paste0(" (did you mean ", similar, "?)")), collapse = ", "),
         call. = FALSE)
  }
  
  ## write each citation with pandoc, one paragraph per citation ##
  pattern   <- "\\[[^\\[\\]]*(?<![\\w.])@\\w[^\\[\\]]*\\]|(?<![\\w.])@\\w(?:[\\w:.#$%&+?<>~/-]*\\w)?"
  citations <- unique(stats::na.omit(unlist(stringr::str_extract_all(text, pattern))))
  files     <- fs::file_temp(ext = c("md", "txt"))
  writeLines(paste0(citations, "\n"), files[1], useBytes = TRUE)
  rmarkdown::pandoc_convert(files[1], to = if (html) "html" else "plain", output = files[2], citeproc = TRUE,
                            options = c("--wrap=none",
                                        # pandoc writes links only if it also writes the reference list
                                        if (html) "--metadata=link-citations:true" else "--metadata=suppress-bibliography:true",
                                        paste0("--bibliography=", bib_file),
                                        paste0("--csl=", csl_file)))
  written <- readLines(files[2], encoding = "UTF-8")
  written <- if (html) {
    # drop the reference list: only the citations are paragraphs
    stringr::str_remove_all(stringr::str_subset(written, "^<p>"), "^<p>|</p>$")
  } else {
    written[written != ""]
  }
  stopifnot("pandoc did not return one line per citation" = length(written) == length(citations))
  
  # hold each place with a number while the rest of the text is escaped, so that the links are kept
  held <- stringr::str_replace_all(text, pattern, \(x) paste0("\u0001", match(x, citations), "\u0001"))
  stringr::str_replace_all(as_html(held), "\u0001\\d+\u0001", \(x) written[readr::parse_number(x)])
}
