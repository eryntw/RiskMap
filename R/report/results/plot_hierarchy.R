#' Hierarchy of the composite indicators, drawn with COINr::plot_framework()
#'
#' Uses indicator_tree().
#'
#' @param codes iCodes of the indicators to show
#' @param meta iMeta table of the coin; iName is used as the label of each box
#' @param data iData table of the coin, with uCode and a column per indicator
#' @return ggplot
plot_hierarchy <- function(codes, meta, data) {
  codes <- unname(codes)  # names would rename the columns in select()
  tree  <- indicator_tree(codes, meta)
  depth <- max(tree$Level)

  coin <- data |>
    dplyr::filter(!startsWith(uCode, "REF_")) |>  # reference species are not real taxa
    dplyr::select(uCode, dplyr::all_of(codes)) |>
    as.data.frame() |>
    COINr::new_coin(iMeta = as.data.frame(dplyr::select(tree, -real)), quietly = TRUE)

  # coloured by component
  chart <- COINr::plot_framework(coin, type = "stack", colour_level = depth - 1,
                                 text_colour = "grey10", text_size = 2.3, transparency = FALSE) +
    ggplot2::aes(label = iName)  # names, not codes; `text_label` needs COINr 1.1.15 or later
  box <- match(chart$data$iCode, tree$iCode)
  chart$layers[[1]]$aes_params$alpha <- dplyr::if_else(tree$real[box], 1, 0)
  chart$layers[[2]]$geom_params$check_overlap <- FALSE  # COINr would hide some names
  # only boxes with room for two lines are wrapped
  chart$data$iName <- dplyr::if_else(tree$Weight[box] > 1, stringr::str_wrap(chart$data$iName, 20), chart$data$iName)

  chart +
    # plot_framework() leaves out the top level, so it is added here
    ggplot2::annotate("tile", x = 1, y = 0.5, width = 0.9, height = 1, fill = "grey85", colour = "white") +
    ggplot2::annotate("text", x = 1, y = 0.5, label = "Vulnerability", size = 2.3, colour = "grey10") +
    ggplot2::scale_x_continuous(expand = c(0, 0)) +
    ggplot2::scale_y_continuous(expand = c(0, 0)) +
    ggplot2::scale_fill_manual(values = c(exposure = "#9cc9d3", status = "#f2c791"))
}
