#' ---
#' title: "PIE benchmark: greedy (rank-and-fill) allocation of every estimator's potentials"
#' date: last-modified
#' ---
#'
#' Allocates the observed 1991 → 1999 demand with
#' evoland's greedy allocator, which fills each demand with the cells of highest potential,
#' on the potentials of each estimator (`010`, `020`), and writes the maps of the registered
#' realisations into the evoland database. Prints the figure of merit per estimator.

#| label: setup
#| output: false
library(evoland.plus)
source("2026-09-model-comparison/common.r")

#| label: allocate
allocate_crossing("greedy", alloc_greedy_spec(arbitration = "joint"))
