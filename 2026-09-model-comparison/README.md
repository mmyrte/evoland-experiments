# Model comparison (2026-09)

A benchmark of `evoland.plus` against other pattern-based land-use change models, as an estimator × allocator matrix (Fig. 3 of the paper, [mmyrte/evoland-plus-paper](https://github.com/mmyrte/evoland-plus-paper)).
Every tool gets the same data, periods and quantities of change, so the comparison is about methods and not about inputs.
It is also a complete small study that shows how to use `evoland.plus` end to end.
Open work is in [`TODO.md`](TODO.md).

## Two landscapes

- **Synthetic** (`PIE_DATASET=synthetic`), the main case in the paper: 98 181 cells whose process of change is known, so there is a signal to learn and a score can be read against what is attainable.
- **Plum Island Ecosystems** (PIE, the default): land use of 1985, 1991 and 1999 in three classes, shipped with lulcc and used in its model description paper ([Moulds et al., 2015](https://doi.org/10.5194/gmd-8-3215-2015)). It is real, published, and not our home turf, but it holds little signal about location.

Both run through the same scripts, with separate data, databases, `results*/` and `figures*/`.

## Protocol

The protocol is a backcast: calibrate on the first transition, allocate the second in one step, and validate against its observed map, which sits in a run no model can read.
Quantities are prescribed: transition-based tools get the observed transition counts, class-total tools the observed class areas.
Every stochastic pairing is realized 20 times.

| Estimators | Allocators |
| --- | --- |
| logistic regression, random forest, naive Bayes (`evoland.plus`, mlr3) | uPAM and rank-and-fill (`evoland.plus`) |
| Weights of Evidence (Dinamica EGO) | expander and patcher (Dinamica EGO, through `evoland.plus`) |
| Bayes-eKDE (CLUMPY) | CLUE-S and Ordered (lulcc), CLUMondo (CLUinPy) |

Estimators and allocators are decoupled so that any pair can be crossed:

- **Each estimator writes one surface**, its transition potentials, into a run of its own; the transition-based allocators read it from there.
- **Class-total allocators need a suitability per class**, not per transition. They get each estimator's class probabilities: the adjusted potential of every transition out of a cell's class, and the remainder for staying.
- **Only transitions seen in calibration are allowed**, for every allocator.
- **Each tool also runs as shipped**, with its own estimator, as a reference outside the matrix. These models of class presence are fitted on all cells, as the others are, and not on the samples of the tools' demos.

What cannot be decoupled stays with its owner: Weights of Evidence uses Dinamica's distance maps where the others use neighborhood counts, and each allocator keeps its own parameters.

## Steps

Run with `./execute-all.sh --workers 3 '2026-09-model-comparison/0*.r'`, once per landscape; see the repository README for the setup.

| Step | What it does |
| --- | --- |
| [`000-pie-data.r`](000-pie-data.r), [`000-synthetic-data.r`](000-synthetic-data.r) | Write the input maps and demand of either landscape |
| [`010-evoland-calibrate.r`](010-evoland-calibrate.r) | Builds the database and its runs, fits the three mlr3 estimators |
| [`015-clumpy-kde.r`](015-clumpy-kde.r), [`015-dinamica-woe.r`](015-dinamica-woe.r) | The Bayes-eKDE and Weights of Evidence estimators; Dinamica as shipped |
| [`020-potentials.r`](020-potentials.r) | Imports the external potentials and derives class probabilities |
| `030-alloc-evoland-*.r` | uPAM, Dinamica and rank-and-fill on every estimator |
| `040-alloc-*.r` | lulcc and CLUinPy on every estimator, and as shipped |
| [`050-compare.r`](050-compare.r) | Imports the external maps as runs; figure of merit, disagreement, variance shares |
| [`051-ensemble-scores.r`](051-ensemble-scores.r), [`051-validation-metrics.r`](051-validation-metrics.r) | Ensembles scored as forecasts; further metrics for every map |
| [`052-check-greedy-ordered.r`](052-check-greedy-ordered.r) | Rank-and-fill against lulcc's Ordered model, cell by cell |
| `060-*.r` | Fig. 3 and the figures for the appendix |
| [`070d-lulcc-moulds2015.r`](070d-lulcc-moulds2015.r) | Reproduces Fig. 8 of Moulds et al. (2015) |
| [`080-scaling/`](080-scaling/) | Time and memory on PIE tiled up to 4.1 M cells |

The `051-` steps read the database, into which `050-compare.r` imports every map; the `060-` steps read only `results*/` and `figures*/`.

## Findings

1. **Which choice matters depends on the score.** By the figure of merit, estimator and allocator matter about equally on PIE, and the estimator somewhat more on the synthetic landscape. By the Brier score, nearly all variance is the allocator's.
2. **The figure of merit and the forecast score rank allocators in opposite order**, as in Fig. 2: concentrating change on probable cells raises the one and lowers the other.
3. **On PIE there is little to learn.** Every pairing beats random placement, none by much, and no ensemble is clearly a better forecast than the quantities alone.
4. **The tools' own estimators are their weak part, not their allocators.** Given the class probabilities of the logistic regression, CLUE-S, Ordered and CLUMondo have a higher figure of merit than with the presence models they ship with, on both landscapes; CLUE-S's large excess of change disappears.
5. **Class-total allocators simulate net change.** They leave out the swaps between classes, and with them the false alarms, which location metrics reward.

## What it takes to run the other tools

- **lulcc** runs from R but depends on retired packages, and needs some it only suggests. CLUE-S's tolerances are absolute cell counts, so it stops converging on large domains. Ordered with `stochastic = TRUE` corrupts the map where suitabilities are small, so the matrix uses it deterministically.
- **CLUinPy** is configured by a text file and positional Excel workbooks, pins no dependencies and cannot be seeded; the driver seeds Python's generator from outside. CLUMondo has no solution where many cells have the same class probability, because it converts them all at once: on the synthetic landscape, naive Bayes saturates on more than a thousand cells, the demand is never met within the tolerance, and Fig. 3 marks the pairing `n/c`.
- **Dinamica EGO** runs headless from plain-text scripts but is closed source. Its members cannot be replayed: each run draws a new seed. `CalcWOfEProbabilityMap` differs between identical parallel runs, so the Weights of Evidence steps run single-threaded. `AllocateTransitions` depletes the probability map it is given, so probabilities are written by a script that does not allocate.
