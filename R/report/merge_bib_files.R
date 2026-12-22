#' Merge .bib files as text, removing duplicate citation keys
#'
#' Entries are kept exactly as written. Where a citation key occurs more than
#' once, the entry with the most non-empty fields is kept. Ties go to the entry
#' that comes first, following the order of `paths`.
#'
#' @param paths Character. Paths to .bib files, in order of preference.
#' @param out_file Character. Path of the merged .bib file.
#' @param ignore_fields Character. Fields that do not count towards
#' completeness, as they never appear in a reference list.
#'
#' @return `out_file`. Messages list the duplicates; a warning is given if
#' entries sharing a key have different titles (probably different works).
merge_bib_files <- function(paths,
                            out_file,
                            ignore_fields = c("abstract", "file", "keywords",
                                              "timestamp", "owner", "groups",
                                              "date-added", "date-modified")) {
  
  bib <- do.call(rbind, lapply(paths, read_bib_entries, ignore_fields = ignore_fields))
  
  # @string and @preamble have no citation key: keep, less exact repeats
  is_ref <- !is.na(bib$key)
  other <- unique(bib$text[!is_ref])
  refs <- bib[is_ref, ]
  
  # most fields first; order() is stable, so ties stay in the order of `paths`
  ranked <- refs[order(-refs$n_fields), ]
  best <- ranked[!duplicated(ranked$key), ]
  
  for (k in unique(refs$key[duplicated(refs$key)])) {
    d <- refs[refs$key == k, ]
    message("Duplicate key '", k, "': ",
            paste0(d$path, " (", d$n_fields, " fields)", collapse = ", "),
            ". Kept ", best$path[best$key == k], ".")
    if (length(unique(d$title[!is.na(d$title)])) > 1) {
      warning("Key '", k, "' has entries with different titles. ",
              "If they are different works, rename one key.", call. = FALSE)
    }
  }
  
  # original order of first appearance
  best <- best[match(unique(refs$key), best$key), ]
  
  writeLines(paste0(enc2utf8(c(other, best$text)), "\n"), out_file, useBytes = TRUE)
  
  out_file
}

#' Read a .bib file into a data frame, one row per entry
read_bib_entries <- function(path, ignore_fields = character()) {
  
  txt <- paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  
  if (grepl("(^|\n)[ \t]*@[A-Za-z]+[ \t]*\\(", txt)) {
    stop(path, ": entries written as @type(...) are not supported, use @type{...}")
  }
  
  chars <- strsplit(txt, "")[[1]]
  depth <- cumsum((chars == "{") - (chars == "}"))
  starts <- gregexpr("(^|(?<=\n))[ \t]*@[A-Za-z]+\\s*\\{", txt, perl = TRUE)[[1]]
  opens <- starts + attr(starts, "match.length") - 1
  
  res <- list()
  last_end <- 0
  
  for (i in seq_along(starts)) {
    
    if (starts[i] <= last_end) next # no entries in file (-1), or inside a field
    
    # closing brace that matches this entry's opening brace
    after <- which(depth[opens[i]:length(depth)] < depth[opens[i]])
    entry_start <- substr(txt, starts[i], min(starts[i] + 60, nchar(txt)))
    if (!length(after)) stop(path, ": unbalanced braces in entry starting ", entry_start)
    end <- opens[i] + after[1] - 1
    last_end <- end
    
    type <- tolower(gsub("[@{[:space:]]", "", substr(txt, starts[i], opens[i])))
    if (type == "comment") next
    
    # split into fields at commas that are outside inner braces and quotes
    body <- chars[seq_len(end - opens[i] - 1) + opens[i]]
    level <- cumsum((body == "{") - (body == "}"))
    quoted <- cumsum(body == "\"" & level == 0) %% 2 == 1
    piece <- cumsum(body == "," & level == 0 & !quoted)
    pieces <- trimws(sub("^,", "", vapply(split(body, piece), paste, "", collapse = "")))
    
    fields <- pieces[-1][grepl("^[^=]+=", pieces[-1])]
    names(fields) <- tolower(trimws(sub("=.*", "", fields)))
    values <- gsub("[{}\"[:space:]]+", " ", sub("^[^=]+=", "", fields))
    values <- trimws(values)
    counted <- unique(names(fields)[nzchar(values) & !names(fields) %in% ignore_fields])
    
    is_ref <- !type %in% c("string", "preamble")
    
    res[[length(res) + 1]] <- data.frame(
      path = path,
      key = if (is_ref) pieces[[1]] else NA_character_,
      n_fields = length(counted),
      # letters and digits only, so case and punctuation do not matter
      title = if (is_ref && "title" %in% names(fields)) {
        gsub("[^[:alnum:]]", "", tolower(values[names(fields) == "title"][1]))
      } else NA_character_,
      text = trimws(substr(txt, starts[i], end))
    )
  }
  
  if (!length(res)) return(NULL)
  
  do.call(rbind, res)
}