#' Study Area on a Grid
#'
#' The fuzzy metrics look at the neighborhood of each cell, so they need the grid that the
#' vectors of class codes sit on.
#'
#' @param id_coord Identifiers of the cells of the study area.
#' @param row,col Their 1-based position, row 1 at the top.
#' @param coords Coordinates table of `evoland.plus`: `id_coord`, and `lon`, `lat` of the centers
#'   of square cells.
#' @param resolution Side of a cell, in the units of `lon` and `lat`.
#' @return A list of `id_coord`, the dimensions `nrow` and `ncol`, and `cell`, the row-major index
#'   of each cell.
#' @export
vm_grid <- function(id_coord, row, col) {
  stopifnot(
    "id_coord, row and col must have the same length" = length(id_coord) == length(row) &&
      length(row) == length(col)
  )
  list(
    id_coord = id_coord,
    nrow = max(row),
    ncol = max(col),
    cell = (as.integer(row) - 1L) * max(col) + as.integer(col)
  )
}

#' @rdname vm_grid
#' @export
vm_grid_from_coords <- function(coords, resolution) {
  lon <- coords[["lon"]]
  lat <- coords[["lat"]]
  vm_grid(
    coords[["id_coord"]],
    row = round((max(lat) - lat) / resolution) + 1L,
    col = round((lon - min(lon)) / resolution) + 1L
  )
}

#' Membership of every study cell in each of `n_categories` categories of `x`
#' @noRd
vm_membership <- function(grid, x, n_categories, weights) {
  map <- rep(NA_integer_, grid[["nrow"]] * grid[["ncol"]])
  map[grid[["cell"]]] <- as.integer(x)
  membership <-
    neighborhood_membership_cpp(map, grid[["nrow"]], grid[["ncol"]], n_categories, weights)
  membership[grid[["cell"]], , drop = FALSE]
}

#' Neighborhood Weights
#'
#' `fuzzy_weights()`: `2^(-d / halving)` within a Euclidean `radius` and 0 beyond. Hagen (2003)
#' and the Map Comparison Kit default to halving distance 2 and radius 4; radius 0 is the crisp
#' comparison. `dinamica_weights()`: the square window of Dinamica's and `evoland.plus`'s
#' similarity of differences, `exp(-d / decay_divisor)`.
#'
#' @param radius,halving Distances in cells.
#' @param window_size Odd number of cells.
#' @param decay_divisor Distance in cells at which the weight is 1 / e.
#' @return A square matrix centered on the cell.
#' @export
fuzzy_weights <- function(radius = 4, halving = 2) {
  distance <- window_distances(floor(radius))
  ifelse(distance > radius, 0, 2^(-distance / halving))
}

#' @rdname fuzzy_weights
#' @export
dinamica_weights <- function(window_size = 11L, decay_divisor = 2) {
  exp(-window_distances((window_size - 1) / 2) / decay_divisor)
}

window_distances <- function(half_width) {
  offset <- seq(-half_width, half_width)
  sqrt(outer(offset^2, offset^2, "+"))
}

#' Fuzzy Kappa Simulation
#'
#' [kappa_simulation()] with a tolerance for location (van Vliet et al. 2013,
#' <https://doi.org/10.1016/j.ecolmodel.2013.03.019>). The agreement of a cell is the two-way fuzzy
#' membership of Hagen (2003, <https://doi.org/10.1080/13658810210157822>) between the maps of
#' transitions: 1 if the transition is the same, else the weight of the nearest cell in the other
#' map with the same transition. The expected agreement follows Hagen-Zanker (2009,
#' <https://doi.org/10.1080/13658810802570317>), within each initial class: the two memberships
#' are drawn independently from their distributions in the two maps, which keeps the maps' own
#' spatial autocorrelation. With radius 0 it equals the Kappa Simulation.
#'
#' @inheritParams score_maps
#' @param simulated Integer vector of class codes: the simulated final map.
#' @param weights Matrix from [fuzzy_weights()].
#' @param observed_memberships `fuzzy_memberships()` of the observed map, if it is compared with
#'   several simulated ones.
#' @param final Integer vector of class codes: a final map.
#' @return `fuzzy_kappa_simulation()`: a data.table with the observed and the expected agreement
#'   and the statistic, `fks`. `fuzzy_memberships()`: a list of the transition codes of the cells
#'   and their matrix of memberships.
#' @export
fuzzy_kappa_simulation <- function(
  grid,
  anterior,
  observed,
  simulated,
  n_classes,
  weights = fuzzy_weights(),
  observed_memberships = fuzzy_memberships(grid, anterior, observed, n_classes, weights)
) {
  simulated_memberships <- fuzzy_memberships(grid, anterior, simulated, n_classes, weights)
  code_obs <- observed_memberships[["code"]]
  code_sim <- simulated_memberships[["code"]]
  member_obs <- observed_memberships[["membership"]]
  member_sim <- simulated_memberships[["membership"]]

  # two-way: the observed transition's membership in the simulated map, and vice versa
  cell <- seq_along(anterior)
  agreement <-
    pmin(member_sim[cbind(cell, code_obs)], member_obs[cbind(cell, code_sim)]) |>
    mean()

  # expected agreement of the cells of transition a in the observed and b in the simulated map
  expected_pair <- function(a, b, in_class) {
    if (a == b) {
      return(1)
    }
    expected_min(
      member_sim[in_class[code_sim[in_class] == b], a],
      member_obs[in_class[code_obs[in_class] == a], b]
    )
  }
  expected_in_class <- function(in_class) {
    CJ(a = unique(code_obs[in_class]), b = unique(code_sim[in_class]))[,
      mean(code_obs[in_class] == a) *
        mean(code_sim[in_class] == b) *
        expected_pair(a, b, in_class),
      by = .(a, b)
    ][, sum(V1)]
  }
  expected <-
    split(cell, anterior) |>
    vapply(
      \(in_class) length(in_class) / length(anterior) * expected_in_class(in_class),
      numeric(1)
    ) |>
    sum()

  data.table(
    fuzzy_agreement = agreement,
    fuzzy_expected = expected,
    fks = (agreement - expected) / (1 - expected)
  )
}

#' @rdname fuzzy_kappa_simulation
#' @export
fuzzy_memberships <- function(grid, anterior, final, n_classes, weights = fuzzy_weights()) {
  code <- (as.integer(anterior) - 1L) * n_classes + as.integer(final)
  list(code = code, membership = vm_membership(grid, code, n_classes^2, weights))
}

#' E(min(X, Y)) for independent X, Y given as samples of their (discrete) values in \[0, 1\]
#' @noRd
expected_min <- function(x, y) {
  if (length(x) == 0L || length(y) == 0L) {
    return(0)
  }
  values <- sort(unique(c(x[x > 0], y[y > 0])))
  if (length(values) == 0L) {
    return(0)
  }
  p_at_least <- \(sample) 1 - stats::ecdf(sample)(values - 1e-12)
  sum(diff(c(0, values)) * p_at_least(x) * p_at_least(y))
}

#' Fuzzy Similarity of Differences
#'
#' The fuzzy membership of the change of one transition in the other map, averaged over the
#' changed cells, and the smaller of the two directions (Hagen 2003, as in Dinamica EGO). There
#' is no correction for chance. Equal to `evoland.plus::calc_transition_similarity()`.
#'
#' @inheritParams fuzzy_kappa_simulation
#' @param from_class,to_class The transition.
#' @param weights Matrix from [dinamica_weights()].
#' @param observed_membership Membership of the cells in the observed change, if already known.
#' @return A data.table with the similarity (`NA` without any change) and the numbers of changed
#'   cells.
#' @export
similarity_of_differences <- function(
  grid,
  anterior,
  observed,
  simulated,
  from_class,
  to_class,
  weights = dinamica_weights(),
  observed_membership = change_membership(grid, is_observed, weights)
) {
  is_observed <- anterior == from_class & observed == to_class
  is_simulated <- anterior == from_class & simulated == to_class
  data.table(
    similarity = if (any(is_observed) || any(is_simulated)) {
      min(
        if (any(is_observed)) {
          mean(change_membership(grid, is_simulated, weights)[is_observed])
        },
        if (any(is_simulated)) mean(observed_membership[is_simulated])
      )
    } else {
      NA_real_
    },
    n_observed = sum(is_observed),
    n_simulated = sum(is_simulated)
  )
}

change_membership <- function(grid, is_change, weights) {
  vm_membership(grid, ifelse(is_change, 1L, 2L), 2L, weights)[, 1]
}
