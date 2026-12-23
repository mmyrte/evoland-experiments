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

# Kappa Simulation
ksim <- kappa_simulation(anterior, observed, simulated)
expect_equal(ksim[["ksim"]], ksim[["ktransition"]] * ksim[["ktransloc"]])
expect_true(abs(ksim[["ksim"]]) < 0.1, info = "an independent allocation is near 0")
expect_equal(kappa_simulation(anterior, observed, observed)[["ksim"]], 1)
# 4 cells of class 1; observed 1 -> 2 on cells 1, 2; simulated on cells 2, 3:
# p_o = 2/4, p(2|1) = p(1|1) = 1/2 in both maps, p_e = 1/2, p_max = 1
expect_equal(
  kappa_simulation(c(1, 1, 1, 1), c(2, 2, 1, 1), c(1, 2, 2, 1)),
  data.table(ksim = 0, ktransition = 1, ktransloc = 0)
)

# Fuzzy Kappa Simulation
fks <- function(simulated, ...) {
  fuzzy_kappa_simulation(grid, anterior, observed, simulated, 3L, ...)[["fks"]]
}
expect_equal(fks(simulated, fuzzy_weights(radius = 0)), ksim[["ksim"]], info = "1 x 1 window")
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
  fks(shifted) > kappa_simulation(anterior, observed, shifted)[["ksim"]] + 0.2,
  info = "near misses gain from the tolerance"
)
x <- sample(c(0, 0.25, 0.5, 1), 1e5, TRUE)
y <- sample(c(0, 0.5, 0.7), 1e5, TRUE)
expect_equal(evolandexp:::expected_min(x, y), mean(pmin(x, y)), tolerance = 0.02)

# similarity of differences
if (requireNamespace("evoland.plus", quietly = TRUE)) {
  as_rast <- \(x) terra::rast(matrix(x, n_row, n_col, byrow = TRUE))
  for (from in 1:2) {
    expect_equal(
      similarity_of_differences(grid, anterior, observed, simulated, from, from + 1L)[[
        "similarity"
      ]],
      evoland.plus::calc_transition_similarity(
        as_rast(anterior),
        as_rast(observed),
        as_rast(simulated),
        from_class = from,
        to_class = from + 1L
      )[["similarity"]]
    )
  }
}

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

# disagreement and figure of merit
expect_equal(sum(disagreement(observed, simulated)), mean(observed != simulated))
expect_equal(
  figure_of_merit(anterior, observed, simulated)[, hits + wrong_hits + misses],
  sum(observed != anterior)
)

# ensembles
frequencies <- replicate(30, change(anterior)) |> class_frequencies(3L)
expect_equal(rowSums(frequencies), rep(1, length(anterior)))
viable <- data.table(from = 1:2, to = 2:3)
expect_true(
  score_forecast(anterior, observed, frequencies, viable, anterior != 3L, n_members = 30L)[,
    abs(auc_change - 0.5) < 0.05
  ],
  info = "an uninformative ensemble"
)

# a deterministic forecast scores the same as the map
scores <- score_maps(grid, anterior, observed, list(simulated), viable, anterior != 3L, 3L)
expect_equal(
  scores[, .(auc_change, auc_transition, brier)],
  score_forecast(anterior, observed, class_frequencies(list(simulated), 3L), viable, anterior != 3L)
)
expect_equal(scores[["ksim"]], ksim[["ksim"]])
