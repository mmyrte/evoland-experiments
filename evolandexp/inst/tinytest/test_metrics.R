library(data.table)

set.seed(42)
n_row <- 40L
n_col <- 50L
grid <- vm_grid(
  seq_len(n_row * n_col),
  row = rep(seq_len(n_row), each = n_col),
  col = rep(seq_len(n_col), n_row)
)
# 1 -> 2 and 2 -> 3, class 3 is fixed
change <- function(x, rate = 0.08) {
  i <- which(runif(length(x)) < rate & x != 3L)
  x[i] <- x[i] + 1L
  x
}
anterior <- sample(1:3, n_row * n_col, replace = TRUE, prob = c(0.5, 0.3, 0.2))
observed <- change(anterior)
simulated <- change(anterior)

# the same maps in a database, for the metrics of evoland.plus
if (!requireNamespace("evoland.plus", quietly = TRUE)) {
  exit_file("evoland.plus is not installed")
}
template <- terra::rast(
  nrows = n_row,
  ncols = n_col,
  extent = terra::ext(0, n_col * 100, 0, n_row * 100),
  crs = "EPSG:3857"
)
db <- create_synthetic_db(tempfile(fileext = ".evolanddb"), template)
rbind(
  data.table(id_run = 0L, parent_id_run = NA_integer_),
  data.table(id_run = 1:12, parent_id_run = 0L)
)[, description := paste("run", id_run)] |>
  evoland.plus::as_runs_t() |>
  db$commit("runs_t", method = "overwrite")
db_cells <- db$coords_minimal[, .(id_coord, cell = terra::cellFromXY(template, cbind(lon, lat)))]
as_period <- function(map, id_run, id_period) {
  db_cells[, .(id_run = id_run, id_coord, id_period = id_period, id_lulc = map[cell])]
}
# run 1 is observed, 2 the simulated map and 3 to 12 the members of an ensemble
members <- replicate(10, change(anterior), simplify = FALSE)
db$lulc_data_t <-
  c(
    list(as_period(anterior, 0L, 1L), as_period(anterior, 0L, 2L)),
    Map(as_period, c(list(observed, simulated), members), 1:12, 3L)
  ) |>
  rbindlist() |>
  evoland.plus::as_lulc_data_t()
db$trans_meta_t <- data.table(
  id_trans = 1:2,
  id_lulc_anterior = 1:2,
  id_lulc_posterior = 2:3,
  cardinality = 1L,
  frequency_rel = 0.5,
  frequency_abs = 0.1
) |>
  evoland.plus::as_trans_meta_t()
db$trans_viability_t <- data.table(id_run = 0L, id_trans = 1:2, is_viable = TRUE) |>
  evoland.plus::as_trans_viability_t()
scores <- score_runs(db, c(2L, 1L), id_run_reference = 1L)
expect_equal(scores[["id_run"]], c(2L, 1L))
mirai::daemons(2)
expect_equal(score_runs(db, c(2L, 1L), id_run_reference = 1L), scores, info = "in parallel")
mirai::daemons(0)

# Fuzzy Kappa Simulation
fks <- function(simulated, ...) {
  fuzzy_kappa_simulation(grid, anterior, observed, simulated, 3L, ...)[["fks"]]
}
expect_equal(fks(simulated, fuzzy_weights(radius = 0)), scores[1, ksim], info = "1 x 1 window")
expect_equal(fks(observed), 1)
expect_true(abs(fks(simulated)) < 0.1)
# each observed change placed on a neighbor, where the class allows it
shifted <- anterior
for (i in which(observed != anterior)) {
  j <- if (i %% n_col != 0L) i + 1L else i - 1L
  is_free <- anterior[j] == anterior[i] && shifted[j] == anterior[j]
  shifted[if (is_free) j else i] <- observed[i]
}
expect_true(
  fks(shifted) > fks(shifted, fuzzy_weights(radius = 0)) + 0.2,
  info = "near misses gain from the tolerance"
)
x <- sample(c(0, 0.25, 0.5, 1), 1e5, TRUE)
y <- sample(c(0, 0.5, 0.7), 1e5, TRUE)
expect_equal(evolandexp:::expected_min(x, y), mean(pmin(x, y)), tolerance = 0.02)

# AUC
index <- round(runif(2000), 2)
target <- runif(2000) < index
roc <- toc_curve(index, target, n_points = 1e6)[,
  .(
    tpr = hits / sum(target),
    fpr = (hits_false_alarms - hits) / sum(!target)
  )
]
expect_equal(
  auc(index, target),
  roc[, sum(diff(fpr) * (head(tpr, -1) + tail(tpr, -1)) / 2)],
  info = "trapezoidal area of the ROC"
)
expect_equal(auc(as.numeric(target), target), 1)

# the observed map as a simulation is perfect
expect_equal(scores[2, c(figure_of_merit, similarity_of_differences, auc_change)], c(1, 1, 1))
expect_equal(scores[2, c(quantity_disagreement, allocation_disagreement, brier)], c(0, 0, 0))

# a map scores the same as a forecast of the same classes, by either package
viable <- data.table(from = 1:2, to = 2:3)
map_scores <- score_maps(grid, anterior, observed, list(simulated), viable, 3L)
map_forecast <- list(`uniform forecast` = outer(simulated, 1:3, "==") + 0) |>
  score_forecasts(anterior, observed, viable, anterior != 3L)
expect_equal(map_scores[["fks_r2"]], fks(simulated, fuzzy_weights(radius = 2)))
expect_equal(map_forecast[["auc_transition"]], map_scores[["auc_transition"]])
expect_equal(
  map_forecast[, .(auc_change, brier)],
  scores[1, .(auc_change, brier)]
)

# ensembles, with the cells in the order asked for
ensembles <- list(uninformative = 3:12)
frequencies <- ensemble_frequencies(
  db,
  ensembles,
  id_run_reference = 1L,
  id_coord = db_cells[order(cell), id_coord],
  n_classes = 3L
)
expect_equal(
  frequencies[[1]],
  sapply(1:3, \(class) rowMeans(sapply(members, `==`, class)))
)
ensemble_scores <-
  score_ensembles(db, ensembles, frequencies, 1L, anterior, observed, viable)
expect_true(ensemble_scores[, abs(auc_change - 0.5) < 0.05 && abs(auc_transition - 0.5) < 0.05])
expect_equal(
  ensemble_scores[["auc_change"]],
  score_forecasts(
    c(frequencies, `uniform forecast` = frequencies),
    anterior,
    observed,
    viable,
    anterior != 3L
  )[1, auc_change]
)
