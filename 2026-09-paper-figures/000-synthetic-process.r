#' ---
#' title: "The synthetic process behind the paper-figure experiments"
#' date: last-modified
#' ---
#'
#' Shows one 30 x 30 landscape of the process defined in `evoland.plus`
#' (`?evoland.plus::synthetic_landscape`) and its first two steps. Reads and writes nothing.

#| label: example
#| fig-asp: 0.3
library(evolandexp)

set.seed(1337)
landscape <- evoland.plus::synthetic_landscape(n_periods = 3L, n_cells = 30L)
terra::plot(landscape[["lulc"]], nc = 3, col = SYNTHETIC_COLORS)
