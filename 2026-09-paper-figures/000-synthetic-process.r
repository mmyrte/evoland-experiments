#' ---
#' title: "The synthetic process behind the paper-figure experiments"
#' date: last-modified
#' ---
#'
#' Shows one 30 x 30 landscape of the process defined in `evolandexp` (`?synthetic_process`) and
#' its first two steps. Reads and writes nothing.

#| label: example
#| fig-asp: 0.3
library(evolandexp)

set.seed(1337)
template <- synthetic_template(30)
drivers <- make_drivers(template)
Reduce(
  \(map, step) step_process(map, drivers),
  1:2,
  init = make_landscape(template, drivers),
  accumulate = TRUE
) |>
  plot_synthetic_maps()
