#' ---
#' title: "PIE benchmark: Dinamica EGO allocation of every estimator's potentials"
#' date: last-modified
#' ---
#'
#' Allocates the observed 1991 → 1999 demand with
#' Dinamica EGO's Expander and Patcher, driven by evoland,
#' on the potentials of each estimator (`010`, `020`), and writes the maps of the registered
#' realisations into the evoland database. Prints the figure of merit per estimator.

#| label: setup
#| output: false
library(evoland.plus)
source("2026-09-model-comparison/common.r")

#| label: allocate
allocate_crossing("dinamica", alloc_dinamica_spec())
