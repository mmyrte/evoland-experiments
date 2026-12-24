library(data.table)

# --- Maps and forecasts on five cells of class 1 and 2 ----------------------------------------

cells <- data.table(
  id_coord = c(11L, 12L, 13L, 14L, 15L),
  anterior = c(1L, 1L, 1L, 1L, 2L),
  observed = c(2L, 2L, 1L, 1L, 2L)
)
changes <- data.table(id_run = 7L, id_coord = c(11L, 12L, 14L), simulated = c(2L, 3L, 2L))
simulated <- simulated_map(7L, changes, cells)
expect_equal(simulated, c(2L, 3L, 1L, 2L, 2L))
expect_equal(simulated_map(7L, changes, cells[3:5]), c(1L, 2L, 2L))
expect_equal(simulated_map(8L, changes, cells), cells[["anterior"]])
expect_equal(
  change_outcome(cells[["anterior"]], cells[["observed"]], simulated),
  c("hit", "wrong hit", "persistence", "false alarm", "persistence")
)

rates <- observed_transitions(cells)
expect_equal(
  rates,
  data.table(id_lulc_anterior = 1L, id_lulc_posterior = 2L, count = 2L, rate = 0.5)
)
expect_equal(
  uniform_forecast(cells, rates) |> probability_matrix(cells, 1:3),
  cbind(c(0.5, 0.5, 0.5, 0.5, 0), c(0.5, 0.5, 0.5, 0.5, 1), 0)
)

# --- Placement --------------------------------------------------------------------------------

prob <-
  data.table(id_coord = 1:4, anterior = 1L, class = 2L, p = c(0.1, 0.4, 0.2, 0.3)) |>
  transition_percentiles()
expect_equal(prob[["percentile"]], c(0.25, 1, 0.5, 0.75))
unbiased <- prob[, mass_cdf(percentile, p)]
expect_equal(unbiased[["cdf"]], c(0.1, 0.3, 0.6, 1))
# all change on the most probable cell
expect_equal(ks_distance(1, unbiased), 0.6)
expect_equal(simulated_p_value(0.6, c(0.1, 0.5, 0.7)), 0.5)
