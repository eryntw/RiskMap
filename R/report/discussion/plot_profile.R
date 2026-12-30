#' Species profiles side by side: points that each stressor and pressure group adds to the scores
#'
#' @param profiles profile_species() output of all species, row-bound, with the column Species (factor)
#' @return ggplot
plot_profile <- function(profiles) {
  bars <- profiles |>
    dplyr::distinct(Species, component, Branch, branch_points) |>
    dplyr::mutate(
      Component = factor(component, levels = c("exposure", "status"), labels = c("Exposure", "Pressure")),
      # largest first, by the mean of the species shown
      Branch    = stats::reorder(Branch, branch_points)
    )

  ggplot2::ggplot(bars, ggplot2::aes(branch_points, Branch, fill = Component)) +
    ggplot2::geom_col(width = 0.7) +
    ggplot2::geom_text(ggplot2::aes(label = round(branch_points)), hjust = -0.3, size = 2.8, colour = "grey20") +
    ggplot2::facet_grid(ggplot2::vars(Component), ggplot2::vars(Species), scales = "free_y", space = "free_y") +
    ggplot2::scale_fill_manual(values = c(Exposure = "#9cc9d3", Pressure = "#f2c791"), guide = "none") +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0, 0.15))) +
    ggplot2::labs(x = "Points added to the exposure or pressure score", y = NULL) +
    ggplot2::theme_minimal(base_size = 9) +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank(),
                   panel.grid.minor   = ggplot2::element_blank(),
                   strip.text         = ggplot2::element_text(face = "bold"),
                   panel.spacing      = ggplot2::unit(1, "lines"))
}
