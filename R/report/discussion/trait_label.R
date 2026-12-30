#' Trait value of one species in words, e.g. "high" or "yes", or the number if it has no classes
#'
#' A trait made of several indicators, such as targeted predation, gives one label for each.
#'
#' @param code uCode of the species
#' @param trait iCode of the trait
#' @param coin coin from 010 (iData, iMeta)
#' @param trait_values table with iCode and values, e.g. "1 = low (under 2 km); 2 = moderate"
#' @return one string
trait_label <- function(code, trait, coin, trait_values) {
  parts <- if (trait %in% names(coin$iData)) trait else coin$iMeta$iCode[coin$iMeta$Parent %in% trait]

  one_label <- function(x) {
    value <- coin$iData[[x]][match(code, gsub("\\s+", "_", coin$iData$uCode))]
    if (is.na(value)) return("no data")
    # yes/no traits; a trait with more classes takes other values too
    if (all(coin$iData[[x]] %in% c(0, 1, NA))) return(if (value == 1) "yes" else "no")
    # a trait used under a second stressor has a suffix, as in 0021
    classes <- trait_values$values[match(stringr::str_remove(x, "_(ias|frag|po)$"), trait_values$iCode)]
    label <- stringr::str_match(classes, paste0("(?:^|[;:] )", value, "[\\s\u00a0]=[\\s\u00a0]([^;(]+)"))[, 2]
    if (!is.na(label)) return(stringr::str_squish(label))
    # traits without classes, e.g. "0 to 100% of foraging within 50 cm of the ground"
    paste0(signif(value, 3), if (startsWith(dplyr::coalesce(classes, ""), "0 to 100%")) "%")
  }

  labels <- purrr::map_chr(parts, one_label)
  if (length(parts) > 1) labels <- paste0(tolower(coin$iMeta$iName[match(parts, coin$iMeta$iCode)]), ": ", labels)
  paste(labels, collapse = "; ")
}
