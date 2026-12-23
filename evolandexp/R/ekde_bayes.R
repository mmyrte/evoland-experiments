# SPDX-License-Identifier: GPL-3.0-or-later
# Derived from clumpy, transition_probability_estimation/_bayes.py (GPL-3.0) by François-Rémi
# Mazy, see inst/COPYRIGHTS.

#' clumpy's `bayes_adjustment()`: P(v|z) = rho(z|v) / rho(z), its columns rescaled to the mean
#' `prior`; then rows that sum to more than 1 are rescaled to 1 and the columns again, until no
#' row exceeds 1 or `n_max` rounds have passed
#' @noRd
bayes_adjustment_clumpy <- function(dens_v, dens, prior, n_max) {
  rescale_columns <- function(P) {
    m <- colMeans(P)
    cols <- m != 0
    P[, cols] <- P[, cols, drop = FALSE] * rep(prior[cols] / m[cols], each = nrow(P))
    P
  }
  cap_rows <- function(P, row_sums) {
    big <- row_sums > 1
    P[big, ] <- P[big, , drop = FALSE] / row_sums[big]
    P
  }

  P <- matrix(0, nrow(dens_v), ncol(dens_v), dimnames = dimnames(dens_v))
  has_density <- dens > 0
  P[has_density, ] <- dens_v[has_density, , drop = FALSE] / dens[has_density]
  P <- rescale_columns(P)
  row_sums <- rowSums(P)
  rounds <- 0L
  while (any(row_sums > 1) && rounds < n_max) {
    P <- P |> cap_rows(row_sums) |> rescale_columns()
    row_sums <- rowSums(P)
    rounds <- rounds + 1L
  }
  if (rounds == n_max && any(row_sums > 1)) {
    warning(
      glue::glue(
        "classif.ekde: the clumpy adjustment stopped after n_corrections_max = {n_max} rounds ",
        "with {sum(row_sums > 1)} rows summing to more than 1 ",
        "(at most {format(max(row_sums), digits = 15)})"
      ),
      call. = FALSE
    )
  }
  P <- cap_rows(P, row_sums)
  P[!is.finite(P)] <- 0
  P
}

#' Prior-shift factors c_v such that P(v|z) = c_v P(v) rho(z|v) / sum_w c_w P(w) rho(z|w) has
#' mean P(v) over the rows of `dens_v`: clumpy's two rescaling steps applied to every row and
#' iterated to convergence (iterative proportional fitting). Rows where every density vanishes
#' are left out.
#' @noRd
ipf_factors <- function(dens_v, prior, n_max, tol) {
  factors <- stats::setNames(rep(1, length(prior)), names(prior))
  active <- prior > 0
  target <- prior[active]
  W <- dens_v[, active, drop = FALSE] * rep(target, each = nrow(dens_v))
  W <- W[rowSums(W) > 0, , drop = FALSE]
  if (nrow(W) == 0L) {
    return(factors)
  }
  cf <- rep(1, sum(active))
  converged <- FALSE
  for (it in seq_len(n_max)) {
    P <- W * rep(cf, each = nrow(W))
    m <- colMeans(P / rowSums(P))
    if (max(abs(m / target - 1)) < tol) {
      converged <- TRUE
      break
    }
    cf <- cf * target / m
    cf <- cf / max(cf)
  }
  if (!converged) {
    warning(
      glue::glue(
        "classif.ekde: the prior adjustment did not converge in ",
        "n_corrections_max = {n_max} iterations"
      ),
      call. = FALSE
    )
  }
  factors[active] <- cf
  factors
}

ipf_predict <- function(dens_v, prior, factors, zero_density) {
  W <- dens_v * rep(prior * factors, each = nrow(dens_v))
  row_sums <- rowSums(W)
  P <- W / row_sums
  is_empty <- !(row_sums > 0)
  if (any(is_empty)) {
    fill <- if (zero_density == "prior") prior else rep(1 / length(prior), length(prior))
    P[is_empty, ] <- rep(fill, each = sum(is_empty))
  }
  P
}
