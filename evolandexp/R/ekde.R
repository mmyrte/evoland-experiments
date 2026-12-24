# SPDX-License-Identifier: GPL-3.0-or-later
# Derived from ekde (BSD-3-Clause) and hyperclip (GPL-3.0) by François-Rémi Mazy, see
# inst/COPYRIGHTS. The arithmetic follows the reference (ekde/ekde/base.py,
# whitening_transformer.py) operation by operation, so that results agree to rounding.

#' Efficient Kernel Density Estimator
#'
#' The eKDE of Mazy & Longaretti (2022, <https://arxiv.org/abs/2203.17078>; Mazy 2022,
#' <https://theses.hal.science/tel-04382012v1>, Ch. 2): a box kernel with one bandwidth in
#' whitened space, evaluated on a grid.
#'
#' 1. *Whitening*: the data are transformed to unit covariance by their singular value
#'    decomposition (Eq. 2.10).
#' 2. *Bandwidth* `h` in whitened space, by default Terrell's maximal smoothing rule (Eq. 2.24).
#' 3. *Binning*: cells of width `2h / q` from the minimum of the whitened data, each weighted by
#'    its number of rows.
#' 4. *Box kernel*: the density at a point is the sum of the weights of the occupied cells within
#'    `(q - 1) / 2` cells of the point's cell in every coordinate.
#' 5. *Boundary correction* (Eq. 2.25): the weight of a cell near a bound is divided by the share
#'    of a hypercube around the cell that lies within the bounds (Cho & Kim 2020,
#'    <https://doi.org/10.13001/ela.2020.5085>). Rows outside the bounds get density 0.
#'
#' @section Differences from the reference:
#' - The signs of the singular vectors, which the whitening leaves open, place the grid and so
#'   change the estimate. The reference keeps those LAPACK returns, which depend on the order of
#'   the rows. Here the largest component of each vector is positive and the rows are sorted
#'   first, so the fit does not depend on their order.
#' - The hyperplane of a bound is written down directly instead of being solved for.
#' - Only the box kernel is ported: the other kernels of the reference don't integrate to 1.
#'
#' `boundary_correction = "reference"` clips a hypercube of side `h` as the reference does;
#' `"kernel"` clips the support of the kernel, side `2h`, as Eq. 2.25 states. Neither removes the
#' bias at a bound, but the latter keeps the mass within the bounds.
#'
#' The search visits all occupied cells within the kernel window, and the clipped volume all
#' vertices of the hypercube, so the cost grows fast with the number of features.
#'
#' @param X Numeric matrix, one row per observation (at most 30 columns).
#' @param bandwidth `"terrel"`, or `"scott"` (= `"silverman"`) widened by 1.288 for the box kernel.
#' @param h Fixed bandwidth in whitened units; overrides `bandwidth`.
#' @param q Odd number of cells per kernel width.
#' @param whiten Logical; without whitening, `h` is in the units of `X`.
#' @param bounds Per column, `"none"`, `"left"`, `"right"` or `"both"`.
#' @param lower,upper Per column, the position of the bounds; `NA` for the minimum or maximum of
#'   `X`.
#' @param boundary_correction `"reference"`, `"kernel"` or `"none"`.
#' @param zero Tolerance of the clipped volume.
#' @param model A fitted eKDE.
#' @param num_threads Number of threads; the result does not depend on it.
#'
#' @return `ekde_fit()`: the model, a list of plain vectors and matrices. `ekde_predict()`: the
#'   density at each row of `X`.
#' @export
ekde_fit <- function(
  X,
  bandwidth = "terrel",
  h = NULL,
  q = 51L,
  whiten = TRUE,
  bounds = "none",
  lower = NA_real_,
  upper = NA_real_,
  boundary_correction = "reference",
  zero = 1e-14
) {
  X <- as_double_matrix(X)
  n <- nrow(X)
  d <- ncol(X)
  stopifnot(
    "q must be odd" = q %% 2L == 1L,
    "missing or infinite values" = all(is.finite(X))
  )
  lower <- data.table::fcoalesce(rep_len(as.numeric(lower), d), apply(X, 2L, min))
  upper <- data.table::fcoalesce(rep_len(as.numeric(upper), d), apply(X, 2L, max))

  # sorted, so that the order of the rows does not even affect the rounding
  X <- X[order_rows(X), , drop = FALSE]

  whitening <- if (whiten) fit_whitening(X) else identity_whitening(d)
  Xw <- if (whiten) sweep(X, 2L, whitening[["mean"]]) %*% whitening[["transform"]] else X
  x_min <- apply(Xw, 2L, min)
  half_spaces <- bound_half_spaces(rep_len(bounds, d), lower, upper, whitening)

  h <- as.numeric(h %||% rule_bandwidth(bandwidth, n, d))
  dx <- h * 2 * 1 / q
  binned <- ekde_bin_cpp(Xw, x_min, dx)
  nu <- binned[["nu"]]
  if (length(half_spaces[["R"]]) > 0L && boundary_correction != "none") {
    centers <- t(t(binned[["U"]] * dx) + x_min) + 0.5 * dx
    side <- switch(boundary_correction, reference = h, kernel = 2 * h)
    nu <- nu /
      ekde_clipped_volumes_cpp(half_spaces[["A"]], half_spaces[["R"]], centers, side, zero)
  }

  list(
    d = d,
    n = n,
    mean = whitening[["mean"]],
    transform = whitening[["transform"]],
    scale = whitening[["scale"]],
    x_min = x_min,
    h = h,
    q = as.integer(q),
    dx = dx,
    U = binned[["U"]],
    nu = nu,
    A = half_spaces[["A"]],
    R = half_spaces[["R"]],
    normalization = n * (2 * h)^d
  )
}

#' @rdname ekde_fit
#' @export
ekde_predict <- function(model, X, num_threads = 1L) {
  X <- as_double_matrix(X)
  if (ncol(X) != model[["d"]]) {
    stop(glue::glue("expected {model[['d']]} columns, got {ncol(X)}"), call. = FALSE)
  }
  Xw <- sweep(X, 2L, model[["mean"]]) %*% model[["transform"]]
  # the tolerance is that of the reference (hyperplane.py side())
  is_outside <-
    seq_along(model[["R"]]) |>
    lapply(\(k) !(drop(Xw %*% model[["A"]][, k]) + model[["R"]][k] + 1e-7 >= 0)) |>
    Reduce(f = `|`, init = rep(FALSE, nrow(X)))
  sums <- ekde_box_sums_cpp(
    model[["U"]],
    model[["nu"]],
    Xw,
    model[["x_min"]],
    model[["dx"]],
    model[["q"]],
    as.integer(num_threads)
  )
  sums[is_outside] <- 0
  sums / model[["normalization"]] / model[["scale"]]
}

as_double_matrix <- function(X) {
  X <- as.matrix(X)
  storage.mode(X) <- "double"
  X
}

#' Lexicographic order of the rows of a matrix, ties broken by further vectors
#' @noRd
order_rows <- function(X, ...) {
  do.call(order, c(unname(as.data.frame(X)), list(...), method = "radix"))
}

#' Bandwidth rules in whitened space (`base.py`, `terrel_bandwidth()`, `scott_bandwidth()`)
#' @noRd
rule_bandwidth <- function(rule, n, d) {
  # Mazy (2022), Eq. 2.24, with the roughness of the box kernel, R(K) = 2^-d
  terrell <- function() {
    num <- (d + 8)^((d + 6) / 2) * pi^(d / 2) * (1 / 2)^d
    den <- 16 * n * gamma((d + 8) / 2) * (d + 2)
    (num / den)^(1 / (d + 4))
  }
  switch(
    rule,
    terrel = terrell(),
    scott = ,
    silverman = n^(-1 / (d + 4)) * 1.288,
    stop(glue::glue("unknown bandwidth rule {rule}"), call. = FALSE)
  )
}

identity_whitening <- function(d) {
  list(mean = rep(0, d), transform = diag(d), inverse = diag(d), scale = 1)
}

#' Whitening transformation of the rows of `X`: centre, matrix, its inverse and |det(inverse)|
#' @noRd
fit_whitening <- function(X) {
  n <- nrow(X)
  d <- ncol(X)
  is_constant <- apply(X, 2L, min) == apply(X, 2L, max)
  if (any(is_constant)) {
    constant <- toString(colnames(X)[is_constant] %||% which(is_constant))
    stop(glue::glue("constant column(s) cannot be whitened: {constant}"), call. = FALSE)
  }
  if (n <= d) {
    stop(glue::glue("whitening needs more than {d} rows, got {n}"), call. = FALSE)
  }
  center <- colMeans(X)
  sv <- svd(sweep(X, 2L, center), nu = 0L)
  singular_values <- sv[["d"]]
  stopifnot(
    "the columns are linearly dependent within these rows; cannot whiten" = min(singular_values) >
      max(singular_values) * 1e-12
  )
  v <- sv[["v"]]
  largest <- v[cbind(apply(abs(v), 2L, which.max), seq_len(d))]
  v <- v * rep(ifelse(largest < 0, -1, 1), each = d)
  inverse <- diag(singular_values, d) %*% t(v) / sqrt(n - 1)
  list(
    mean = center,
    transform = v %*% diag(1 / singular_values, d) * sqrt(n - 1),
    inverse = inverse,
    scale = abs(det(inverse))
  )
}

#' Bounds as half-spaces `A[, k] . x + R[k] >= 0` in whitened space, scaled to |R| = 1
#' @noRd
bound_half_spaces <- function(bounds, lower, upper, whitening) {
  d <- length(bounds)
  if (!all(bounds %in% c("none", "left", "right", "both"))) {
    stop("bounds must be none, left, right or both, not ", toString(bounds), call. = FALSE)
  }
  half_space <- function(k, position, sign) {
    a <- whitening[["inverse"]][, k]
    r <- whitening[["mean"]][k] - position
    norm <- if (abs(r) > 0) abs(r) else sqrt(sum(a^2))
    c(sign * a / norm, sign * r / norm)
  }
  half_spaces <-
    seq_len(d) |>
    lapply(function(k) {
      list(
        if (bounds[k] %in% c("left", "both")) half_space(k, lower[k], 1),
        if (bounds[k] %in% c("right", "both")) half_space(k, upper[k], -1)
      )
    }) |>
    unlist() |>
    as.numeric() |>
    matrix(nrow = d + 1L)
  list(A = half_spaces[seq_len(d), , drop = FALSE], R = half_spaces[d + 1L, ])
}
