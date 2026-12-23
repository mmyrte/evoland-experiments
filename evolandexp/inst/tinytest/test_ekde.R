# The density estimator, against the same estimator written out without the grid search.

# share of the square of side `side` centered at `center` where all A[, k] . x + R[k] >= 0, by
# Sutherland-Hodgman clipping of the polygon
clip_square <- function(center, side, A, R) {
  P <- cbind(center[1] + side / 2 * c(-1, 1, 1, -1), center[2] + side / 2 * c(-1, -1, 1, 1))
  for (k in seq_along(R)) {
    g <- drop(P %*% A[, k]) + R[k]
    clipped <- NULL
    for (i in seq_len(nrow(P))) {
      j <- i %% nrow(P) + 1L
      if (g[i] >= 0) {
        clipped <- rbind(clipped, P[i, ])
      }
      if ((g[i] >= 0) != (g[j] >= 0)) {
        clipped <- rbind(clipped, P[i, ] + g[i] / (g[i] - g[j]) * (P[j, ] - P[i, ]))
      }
    }
    if (is.null(clipped)) {
      return(0)
    }
    P <- clipped
  }
  x <- P[, 1]
  y <- P[, 2]
  abs(sum(x * c(y[-1], y[1]) - c(x[-1], x[1]) * y)) / 2 / side^2
}
clip_interval <- function(center, side, A, R) {
  is_lower <- A[1, ] > 0
  positions <- -R / A[1, ]
  lower <- max(center - side / 2, positions[is_lower])
  upper <- min(center + side / 2, positions[!is_lower])
  max(0, upper - lower) / side
}

# every training row within (q - 1) / 2 cells of the query's cell counts with the inverse of the
# clipped volume around its own cell
brute_density <- function(model, X, Y, side) {
  cells <- function(X) {
    whitened <- sweep(X, 2L, model[["mean"]]) %*% model[["transform"]]
    trunc(sweep(whitened, 2L, model[["x_min"]]) / model[["dx"]])
  }
  clipped_volume <- function(center) {
    # the reference's rule for the half-spaces a hypercube is tested against
    is_near <-
      abs(drop(center %*% model[["A"]]) + model[["R"]]) /
        colSums(model[["A"]]^2) *
        apply(abs(model[["A"]]), 2L, max) <=
        side / 2
    if (!any(is_near)) {
      return(1)
    }
    clip <- if (model[["d"]] == 1L) clip_interval else clip_square
    clip(center, side, model[["A"]][, is_near, drop = FALSE], model[["R"]][is_near])
  }
  cells_x <- cells(X)
  weights <- if (length(model[["R"]]) > 0L) {
    centers <- sweep(cells_x * model[["dx"]], 2L, model[["x_min"]], "+") + 0.5 * model[["dx"]]
    1 / apply(centers, 1L, clipped_volume)
  } else {
    rep(1, nrow(X))
  }
  sums <- apply(cells(Y), 1L, function(cell) {
    distance <- apply(abs(sweep(cells_x, 2L, cell)), 1L, max)
    sum(weights[distance <= (model[["q"]] - 1L) / 2L])
  })
  whitened_y <- sweep(Y, 2L, model[["mean"]]) %*% model[["transform"]]
  is_outside <-
    rowSums(sweep(whitened_y %*% model[["A"]], 2L, model[["R"]] + 1e-7, "+") < 0) > 0
  sums[is_outside] <- 0
  sums / (nrow(X) * (2 * model[["h"]])^model[["d"]]) / model[["scale"]]
}

# integral of the estimate: the sum over all grid cells times their volume
grid_integral <- function(model) {
  margin <- (model[["q"]] - 1L) / 2L
  cells <-
    apply(model[["U"]], 2L, \(u) (min(u) - margin):(max(u) + margin), simplify = FALSE) |>
    expand.grid() |>
    as.matrix()
  # a point that truncates to the cell
  whitened <- sweep(
    (cells + ifelse(cells < 0, -0.5, 0.5)) * model[["dx"]],
    2L,
    model[["x_min"]],
    "+"
  )
  X <- sweep(whitened %*% solve(model[["transform"]]), 2L, model[["mean"]], "+")
  sum(ekde_predict(model, X)) * model[["dx"]]^model[["d"]] * model[["scale"]]
}

set.seed(1)
x1 <- matrix(rgamma(400, 2), ncol = 1)
y1 <- matrix(seq(-1, 9, length.out = 300), ncol = 1)
x2 <- cbind(rgamma(500, 2), 0)
x2[, 2] <- 0.6 * x2[, 1] + rexp(500)
y2 <- cbind(runif(400, -1, 8), runif(400, -1, 10))

# whitening and bandwidth
model <- ekde_fit(x2)
expect_equal(
  tcrossprod(model[["transform"]]),
  solve(cov(x2)),
  info = "Mazy (2022), Eq. 2.10"
)
expect_equal(
  model[["h"]],
  ((2 + 8)^((2 + 6) / 2) * pi * 2^-2 / (16 * 500 * (2 + 2) * gamma(2 / 2 + 4)))^(1 / (2 + 4)),
  info = "Mazy (2022), Eq. 2.24"
)
expect_equal(ekde_fit(x2, bandwidth = "scott")[["h"]], 500^(-1 / 6) * 1.288)
expect_equal(ekde_fit(x2, h = 0.3)[["h"]], 0.3)

# grid search and boundary correction
for (case in list(
  list(x = x1, y = y1, bounds = "none"),
  list(x = x1, y = y1, bounds = "left"),
  list(x = x1, y = y1, bounds = "both"),
  list(x = x2, y = y2, bounds = c("none", "none")),
  list(x = x2, y = y2, bounds = c("left", "left")),
  list(x = x2, y = y2, bounds = c("both", "left"))
)) {
  for (correction in c("reference", "kernel")) {
    model <- ekde_fit(case[["x"]], bounds = case[["bounds"]], boundary_correction = correction)
    query <- rbind(case[["y"]], case[["x"]][1:50, , drop = FALSE])
    side <- model[["h"]] * if (correction == "kernel") 2 else 1
    expect_equal(
      ekde_predict(model, query),
      brute_density(model, case[["x"]], query, side),
      tolerance = 1e-12,
      info = paste(ncol(query), "dimensions,", toString(case[["bounds"]]), correction)
    )
  }
}
expect_equal(grid_integral(ekde_fit(x1)), 1, tolerance = 1e-12)
expect_equal(grid_integral(ekde_fit(x2)), 1, tolerance = 1e-12)

# the fit does not depend on the order of the rows
expect_identical(ekde_fit(x2[sample(500), ], bounds = "left"), ekde_fit(x2, bounds = "left"))

# the clipped volume (Cho & Kim 2020) against exact areas and Monte Carlo
set.seed(2)
clipped_volume <- \(A, R) evolandexp:::ekde_unit_clipped_volume_cpp(A, R, 1e-14)
for (i in 1:200) {
  A <- matrix(rnorm(2 * 3), 2)
  R <- rnorm(3, 0.5)
  expect_equal(clipped_volume(A, R), clip_square(c(0.5, 0.5), 1, A, R), tolerance = 1e-10)
}
for (d in rep(c(3L, 5L), each = 5L)) {
  A <- matrix(rnorm(d * 2), d)
  R <- -colSums(A) * runif(2, 0.2, 0.6) # the hyperplanes cut the cube
  u <- matrix(runif(2e5 * d), ncol = d)
  share <- mean(rowSums(sweep(u %*% A, 2L, R, "+") >= 0) == 2)
  standard_error <- sqrt(share * (1 - share) / 2e5)
  expect_true(abs(clipped_volume(A, R) - share) < 4.5 * standard_error)
}

# bias at a bound: uniform data on [0, 1]
set.seed(3)
x <- matrix(runif(20000), ncol = 1)
query <- matrix(seq(0, 1, length.out = 20001), ncol = 1)
bias <- sapply(c("none", "reference", "kernel"), function(correction) {
  model <- ekde_fit(x, bounds = "both", lower = 0, upper = 1, boundary_correction = correction)
  h <- model[["h"]] * model[["scale"]]
  distance <- pmin(query, 1 - query)
  error <- ekde_predict(model, query) - 1
  c(
    bound = mean(error[distance <= h / 4]),
    interior = mean(error[distance >= 2 * h]),
    mass = mean(error)
  )
})
expect_true(all(abs(bias["interior", ]) < 0.02))
expect_true(abs(bias["bound", "reference"]) < 0.8 * abs(bias["bound", "none"]))
expect_true(abs(bias["bound", "kernel"]) < 0.6 * abs(bias["bound", "none"]))
expect_true(abs(bias["mass", "kernel"]) < 0.002 && abs(bias["mass", "none"]) > 0.02)
