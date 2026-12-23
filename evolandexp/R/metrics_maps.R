#' Figure of Merit
#'
#' The figure of merit of a simulated map with its components (Pontius et al. 2008,
#' <https://doi.org/10.1007/s00168-007-0138-2>), and the producer's and user's accuracy of
#' change.
#'
#' @param anterior,observed,simulated Integer vectors of class codes of the same cells: the
#'   initial map, and the observed and simulated final maps.
#' @return A data.table with one row.
#' @export
figure_of_merit <- function(anterior, observed, simulated) {
  is_observed <- anterior != observed
  is_simulated <- anterior != simulated
  data.table(
    hits = sum(is_observed & is_simulated & simulated == observed),
    wrong_hits = sum(is_observed & is_simulated & simulated != observed),
    misses = sum(is_observed & !is_simulated),
    false_alarms = sum(!is_observed & is_simulated)
  )[,
    let(
      figure_of_merit = hits / (hits + wrong_hits + misses + false_alarms),
      producers_accuracy = hits / (hits + wrong_hits + misses),
      users_accuracy = hits / (hits + wrong_hits + false_alarms)
    )
  ][]
}

#' Quantity and Allocation Disagreement
#'
#' Shares of the cells (Pontius & Millones 2011, <https://doi.org/10.1080/01431161.2011.552923>);
#' their sum is the total disagreement of the two maps.
#'
#' @inheritParams figure_of_merit
#' @param classes The class codes.
#' @return A data.table with one row.
#' @export
disagreement <- function(observed, simulated, classes = sort(unique(c(observed, simulated)))) {
  shares <- table(factor(observed, classes), factor(simulated, classes)) / length(observed)
  p_observed <- rowSums(shares)
  p_simulated <- colSums(shares)
  agreement <- diag(shares)
  data.table(
    quantity_disagreement = sum(abs(p_observed - p_simulated)) / 2,
    allocation_disagreement = sum(2 * pmin(p_observed - agreement, p_simulated - agreement)) / 2
  )
}

#' Kappa Simulation
#'
#' Cohen's kappa with the expected agreement of a random allocation of the *change* from the
#' initial map, so that persistence does not inflate it (van Vliet et al. 2011,
#' <https://doi.org/10.1016/j.ecolmodel.2011.01.017>). It is the product of `ktransition`, the
#' agreement in the quantity of each transition, and `ktransloc`, that in their location.
#'
#' @inheritParams figure_of_merit
#' @return A data.table with one row.
#' @export
kappa_simulation <- function(anterior, observed, simulated) {
  shares <-
    merge(
      transition_shares(anterior, observed),
      transition_shares(anterior, simulated),
      by = c("anterior", "final"),
      all = TRUE,
      suffixes = c("_obs", "_sim")
    ) |>
    data.table::setnafill(fill = 0, cols = c("p_obs", "p_sim"))
  shares <-
    data.table(anterior = anterior)[,
      .N,
      by = anterior
    ][,
      .(anterior, w = N / sum(N))
    ][shares, on = "anterior"]
  p_agree <- mean(observed == simulated)
  p_expected <- shares[, sum(w * p_obs * p_sim)]
  p_max <- shares[, sum(w * pmin(p_obs, p_sim))]
  data.table(
    ksim = (p_agree - p_expected) / (1 - p_expected),
    ktransition = (p_max - p_expected) / (1 - p_expected),
    ktransloc = (p_agree - p_expected) / (p_max - p_expected)
  )
}

#' Transition shares p(final | anterior) of a map
#' @noRd
transition_shares <- function(anterior, final) {
  data.table(anterior = anterior, final = final)[,
    .N,
    by = .(anterior, final)
  ][,
    .(final, p = N / sum(N)),
    by = anterior
  ]
}

#' Scores of Simulated Maps
#'
#' Every single-map metric for each simulated map: [figure_of_merit()], [disagreement()],
#' [kappa_simulation()], [fuzzy_kappa_simulation()] with the given radii,
#' [similarity_of_differences()] and the AUC per transition averaged over the transitions with
#' their observed change as weights, the AUC of any change ([auc_scores()]), and the multiclass
#' Brier score of the map as a hard forecast.
#'
#' @inheritParams figure_of_merit
#' @param grid [vm_grid()] of the cells.
#' @param simulated Integer matrix with one column per simulated map, or a (named) list of
#'   vectors.
#' @param viable data.table of the modelled transitions, columns `from` and `to`.
#' @param eligible Logical vector: the cells that can change, over which the Brier score and the
#'   AUC of any change are computed.
#' @param n_classes Largest class code.
#' @param fuzzy_radii Radii of the Fuzzy Kappa Simulation, in cells.
#' @return A data.table with one row per simulated map.
#' @export
score_maps <- function(
  grid,
  anterior,
  observed,
  simulated,
  viable,
  eligible,
  n_classes,
  fuzzy_radii = c(2, 4)
) {
  # everything that depends only on the observed map is computed once
  fuzzy_settings <-
    lapply(fuzzy_radii, fuzzy_weights) |>
    lapply(function(weights) {
      list(
        weights = weights,
        observed_memberships = fuzzy_memberships(grid, anterior, observed, n_classes, weights)
      )
    })
  transitions <- Map(
    function(from, to) {
      is_change <- anterior == from & observed == to
      list(
        from_class = from,
        to_class = to,
        observed_membership = change_membership(grid, is_change, dinamica_weights()),
        n_observed = sum(is_change)
      )
    },
    viable[["from"]],
    viable[["to"]]
  )
  n_observed <- vapply(transitions, `[[`, integer(1), "n_observed")

  score_map <- function(simulated) {
    fks <- vapply(
      fuzzy_settings,
      function(setting) {
        fuzzy_kappa_simulation(
          grid,
          anterior,
          observed,
          simulated,
          n_classes,
          setting[["weights"]],
          setting[["observed_memberships"]]
        )[["fks"]]
      },
      numeric(1)
    )
    similarity <- vapply(
      transitions,
      function(transition) {
        similarity_of_differences(
          grid,
          anterior,
          observed,
          simulated,
          transition[["from_class"]],
          transition[["to_class"]],
          observed_membership = transition[["observed_membership"]]
        )[["similarity"]]
      },
      numeric(1)
    )
    is_changed <- simulated != anterior
    cbind(
      figure_of_merit(anterior, observed, simulated),
      disagreement(observed, simulated),
      kappa_simulation(anterior, observed, simulated),
      data.table::as.data.table(as.list(stats::setNames(fks, paste0("fks_r", fuzzy_radii)))),
      data.table(
        similarity_of_differences = sum(similarity * n_observed, na.rm = TRUE) /
          sum(n_observed[!is.na(similarity)])
      ),
      auc_scores(
        anterior,
        observed,
        p_change = as.numeric(is_changed),
        p_trans = data.table(i = which(is_changed), final = simulated[is_changed], p = 1),
        viable = viable,
        eligible = eligible
      ),
      data.table(brier = 2 * mean(simulated[eligible] != observed[eligible]))
    )
  }

  if (is.matrix(simulated)) {
    simulated <- apply(simulated, 2L, identity, simplify = FALSE)
  }
  simulated |> lapply(score_map) |> data.table::rbindlist()
}
