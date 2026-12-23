# the stepwise process is that of evoland.plus::synthetic_landscape(), and its changes follow
# true_probs()
if (!requireNamespace("evoland.plus", quietly = TRUE)) {
  exit_file("evoland.plus is not installed")
}
set.seed(1)
landscape <- evoland.plus::synthetic_landscape(n_periods = 2L, n_cells = 40L)
set.seed(1)
template <- synthetic_template(40L)
drivers <- make_drivers(template)
map_1 <- make_landscape(template, drivers)
map_2 <- step_process(map_1, drivers)
class_codes <- function(x) terra::values(x, mat = FALSE)
expect_equal(class_codes(map_1), class_codes(landscape[["lulc"]][[1]]))
expect_equal(class_codes(map_2), class_codes(landscape[["lulc"]][[2]]))

truth <- true_probs(map_1, drivers)
n_draws <- 200L
simulated <- replicate(n_draws, class_codes(step_process(map_1, drivers)))
truth[, frequency := rowMeans(simulated[cell, , drop = FALSE] == class), by = class]
z <- truth[,
  .(z = (sum(frequency) - sum(q)) / sqrt(sum(q * (1 - q)) / n_draws)),
  by = .(id_lulc_anterior, class)
]
expect_equal(nrow(z), 4L)
expect_true(all(abs(z[["z"]]) < 4))
