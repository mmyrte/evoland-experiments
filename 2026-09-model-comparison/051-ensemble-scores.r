#' ---
#' title: "PIE benchmark: ensemble-level scores"
#' date: last-modified
#' ---
#'
#' Scores every ensemble of `050-compare.r` as a probabilistic forecast with evoland's
#' `brier_score_v()`: the Brier score over the three classes and all cells, its fair version (Ferro
#' 2014), which corrects for the finite number of members, and the skill of both relative to the
#' uniform forecast. Reads the database, into which `050` imported all maps, and writes
#' `figures/pie-ensemble-brier.csv`.

#| label: setup
#| output: false
library(evoland.plus)
source("2026-09-model-comparison/common.r")
db <- evoland_db$new(path = DB_PATH)

#| label: brier
members <- fread(file.path(FIGURES_DIR, "pie-fom-per-run.csv"))
figure_of_merit <- fread(file.path(FIGURES_DIR, "pie-ensemble-summary.csv"))[,
  .(ensemble, figure_of_merit)
]
brier <-
  brier_score_v(
    db,
    id_period_anterior = 2L,
    id_period_post = 3L,
    id_run_reference = ID_RUN_OBSERVED,
    ensembles = with(members, split(id_run, ensemble)),
    changeable_only = FALSE
  )[, .(
    ensemble,
    n_members,
    n_cells,
    brier,
    brier_fair,
    brier_reference,
    brier_skill = skill,
    brier_fair_skill = skill_fair
  )][
    figure_of_merit,
    on = "ensemble"
  ]
brier[order(-brier_fair_skill)]
fwrite(brier, file.path(FIGURES_DIR, "pie-ensemble-brier.csv"))
