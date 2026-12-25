# Draws the framework flow chart of 0020_methodology.Rmd. Not run by targets.
# After an edit, run from the project root: source("common/framework_chart.R")

## boxes: x, y = centre and w, h = size, all in inches; type sets the colour ##
nodes <- tibble::tribble(
  ~id,         ~x,   ~y,   ~w,   ~h,   ~type,       ~label,
  "wind",      0.47, 3.74, 0.76, 0.40, "input",     "Wind\nfarm",
  "solar",     1.35, 3.74, 0.76, 0.40, "input",     "Solar\nfarm",
  "mine",      2.23, 3.74, 0.76, 0.40, "input",     "Critical\nmineral mine",
  "stressor",  3.50, 3.74, 1.10, 0.40, "input",     "Stressors of\neach scenario",
  "trait_a",   0.55, 2.62, 0.92, 0.46, "input",     "Animal\ntraits",
  "trait_p",   0.55, 1.94, 0.92, 0.46, "input",     "Plant\ntraits",
  "evidence",  0.55, 0.62, 0.92, 0.62, "input",     "Listings,\nrange and\nhabitat",
  "impute_a",  1.89, 2.62, 1.36, 0.46, "impute",    "Imputation:\nhot or cold deck",
  "impute_p",  1.89, 1.94, 1.36, 0.62, "impute",    "Imputation:\nrandom forest, with or\nwithout phylogeny",
  "impute_s",  1.89, 0.62, 1.36, 0.62, "impute",    "Imputation:\nmedian of same kingdom\nand EPBC category",
  "animals",   3.50, 2.62, 1.00, 0.46, "component", "Animals",
  "plants",    3.50, 1.94, 1.00, 0.46, "component", "Plants",
  "pressure",  3.50, 0.62, 1.20, 0.62, "component", "Pressure",
  "vuln",      4.94, 2.28, 0.96, 0.46, "component", "Vulnerability\nscore (mean)",
  "matrix",    4.94, 0.62, 0.96, 0.46, "component", "Zone rating\n(risk matrix)",
  "sdm",       6.10, 1.45, 0.86, 0.46, "input",     "Species\ndistributions",
  "vuln_map",  6.10, 2.28, 0.86, 0.46, "output",    "Vulnerability\nmap",
  "zone_map",  6.10, 0.62, 0.86, 0.46, "output",    "Zoning\nmap"
)

## frames around boxes that belong together, with a title at the top ##
frames <- tibble::tribble(
  ~id,         ~xmin, ~xmax, ~ymin, ~ymax, ~title,
  "scenarios", 0.03,  2.67,  3.48,  4.20,  "Development scenarios",
  "exposure",  2.90,  4.10,  1.61,  3.12,  "Exposure"
)

## arrows, from edge to edge ##
arrows <- tibble::tribble(
  ~x,   ~y,   ~xend, ~yend,
  2.67, 3.74, 2.95,  3.74,  # scenarios to stressors
  3.50, 3.54, 3.50,  3.12,  # stressors to exposure
  1.01, 2.62, 1.21,  2.62,  # animal traits
  2.57, 2.62, 3.00,  2.62,
  1.01, 1.94, 1.21,  1.94,  # plant traits
  2.57, 1.94, 3.00,  1.94,
  1.01, 0.62, 1.21,  0.62,  # existing evidence
  2.57, 0.62, 2.90,  0.62,
  4.10, 2.28, 4.46,  2.28,  # exposure to both results
  4.10, 2.00, 4.60,  0.85,
  4.10, 0.62, 4.46,  0.62,  # pressure to both results
  4.10, 0.90, 4.60,  2.05,
  5.42, 2.28, 5.67,  2.28,  # to the maps
  5.42, 0.62, 5.67,  0.62,
  6.10, 1.68, 6.10,  2.05,
  6.10, 1.22, 6.10,  0.85
)

framework_chart <- ggplot2::ggplot() +
  ggplot2::geom_rect(data = frames,
                     ggplot2::aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
                     fill = "grey96", colour = "#005a6f", linewidth = 0.4) +
  ggplot2::geom_text(data = frames,
                     ggplot2::aes(x = (xmin + xmax) / 2, y = ymax - 0.12, label = title),
                     size = 2.8, fontface = "bold", colour = "#005a6f") +
  ggplot2::geom_segment(data = arrows,
                        ggplot2::aes(x = x, y = y, xend = xend, yend = yend),
                        arrow = grid::arrow(length = grid::unit(1.6, "mm"), type = "closed"),
                        colour = "grey40", linewidth = 0.4) +
  ggplot2::geom_tile(data = nodes,
                     ggplot2::aes(x = x, y = y, width = w, height = h, fill = type,
                                  colour = type, linetype = type), linewidth = 0.4) +
  ggplot2::geom_text(data = nodes, ggplot2::aes(x = x, y = y, label = label),
                     colour = ifelse(nodes$type == "component", "white", "black"),
                     size = 2.6, lineheight = 0.95) +
  ggplot2::scale_fill_manual(values = c(input = "white", impute = "#fdf0dc",
                                        component = "#005a6f", output = "#d5e8ec")) +
  ggplot2::scale_colour_manual(values = c(input = "#005a6f", impute = "#b8651b",
                                          component = "#005a6f", output = "#005a6f")) +
  ggplot2::scale_linetype_manual(values = c(input = "solid", impute = "dashed",
                                            component = "solid", output = "solid")) +
  ggplot2::coord_fixed(xlim = c(0, 6.56), ylim = c(0.25, 4.24), expand = FALSE) +
  ggplot2::theme_void() +
  ggplot2::theme(legend.position = "none")

fs::dir_create(here::here("report", "figures"))
ggplot2::ggsave(here::here("report", "figures", "framework_chart.png"), framework_chart,
                width = 6.56, height = 3.99, dpi = 300, bg = "white")
