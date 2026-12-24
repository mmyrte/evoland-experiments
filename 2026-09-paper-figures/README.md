# Paper figures (2026-09)

Fig. 2 of the `evoland.plus` model description paper ([mmyrte/evoland-plus-paper](https://github.com/mmyrte/evoland-plus-paper)), and the verification of the allocators the paper reports.
Everything runs on small synthetic landscapes whose process of change is known, so that a simulated map can be judged against the truth and not only against one observed outcome.
Open work is in [`TODO.md`](TODO.md).

## Steps

Run with `./execute-all.sh --workers 3 '2026-09-paper-figures/0*.r'`; see the repository README for the setup.

| Step | Output | Question |
| --- | --- | --- |
| [`000-synthetic-process.r`](000-synthetic-process.r) | | Shows the synthetic process of evoland.plus that the `010` steps simulate (`?evoland.plus::synthetic_landscape`) |
| [`010-fig2-ensembles.r`](010-fig2-ensembles.r) | `results/fig2/` | Allocates the ensembles of Fig. 2 on a backcast and scores them |
| [`010-skill-attribution.r`](010-skill-attribution.r) | `figures/skill-attribution.csv` | Is skill lost in the potentials or in the allocation? |
| [`010-learner-comparison.r`](010-learner-comparison.r) | `figures/learner-comparison.*` | Which learner and how much data recover the true probabilities? |
| [`010-verify-clumpy.r`](010-verify-clumpy.r) | `results/verification/clumpy-*.csv` | Are uSAM and the uPAM patch grower those of CLUMPY? |
| [`010-verify-clumpy-original/`](010-verify-clumpy-original/) | its own `results/` | Does CLUMPY as published in 2022 behave like the repaired copy? |
| [`010-verify-greedy-lulcc.r`](010-verify-greedy-lulcc.r) | `results/verification/greedy-lulcc*.csv` | Is rank-and-fill the same procedure as lulcc's Ordered model? |
| [`010-verify-upam-bias.r`](010-verify-upam-bias.r) | `results/verification/upam-bias*.csv` | When does uPAM place change in proportion to the potentials? |
| [`010d-observed-fit-seeds.r`](010d-observed-fit-seeds.r) | `results/verification/observed-fit-seeds.csv` | Is the observed map of Fig. 2 a typical draw of the process? |
| [`020-validation-metrics.r`](020-validation-metrics.r) | `results/fig2/metrics-*.csv`, `toc.csv` | How do the common validation metrics score the maps of Fig. 2? |
| [`020-verify-placement.r`](020-verify-placement.r) | `results/verification/placement-*.csv` | Does each allocator place change where its potentials say? |
| [`030-fig2-plot.r`](030-fig2-plot.r) | `figures/fig2a-fom.pdf`, `figures/fig2b-ensembles.pdf` | |
| [`030-metric-relations-plot.r`](030-metric-relations-plot.r) | `figures/metric-*.pdf` | |

The `030` steps read only `results/`, so the figures can be redrawn on a machine without the allocators.
`020-validation-metrics.r` also reads the database that `010-fig2-ensembles.r` leaves.
Figures are copied by hand to `figures/` in the paper repository.

## Design of the Fig. 2 experiment

- **Landscape.** 90 × 90 cells; accessibility and site quality drive four logistic transitions between forest, arable and urban land, with a small lake that never changes. The process changes cells independently, given their neighborhood.
- **Backcast.** Models and allocation parameters are calibrated on period 1 → 2, and period 3 is allocated. The observed period 3 sits in a sibling run that no ensemble member can read.
- **Demand** is the observed quantity of each transition, so the experiment is about *where* change goes, not how much.
- **Potentials** come from a random forest with large leaves: with one calibration period, the best learner of `010-learner-comparison` other than logistic regression, which has a home advantage on a logistic process.
- **Allocators.** All receive the same potentials, 100 realizations each: uSAM and uPAM of `evoland.plus`, Dinamica EGO driven through `evoland.plus`, CLUE-S in lulcc and CLUMondo in CLUinPy. Rank-and-fill is deterministic, one map. CLUE-S and CLUMondo allocate class totals, so they receive class probabilities and the observed class areas.
- **uPAM appears twice**, with aggregation avoided (the default, as in CLUMPY) and allowed. Avoiding aggregation keeps patch sizes and elongations independent draws from their calibrated distributions, but on a landscape where probable cells lie close together it displaces change to less probable ones.
- **Skill** is measured against the *uniform forecast*, which knows the quantity of change but not its location: every cell of a class gets the same probability of each transition. It is 0 for a forecast no better than that, and 1 for a perfect one.

## Findings

**A single map is the wrong unit for judging a stochastic allocator.**
The figure of merit ranks allocators by how much they concentrate change on the most probable cells, and the observed change does not concentrate that way.
Kappa Simulation, its fuzzy variant and the area under the TOC curve share this preference; a location tolerance does not remove it.
Scored as probabilistic forecasts, the order reverses: the uSAM ensemble is as good as the potentials it samples from, and the near-deterministic allocators fall below the uniform forecast.

**The skill is lost in estimation, not in allocation** (`010-skill-attribution`, `010-learner-comparison`).
uSAM passes the potentials on unchanged.
What separates the potentials from the truth is mostly the calibration of the learner, then the amount of data, and hardly the set of predictors.
The ceiling itself is low, because the events are rare.

**The allocators do what their methods say.**

| Allocator | Reference | Result |
| --- | --- | --- |
| uSAM | CLUMPY, replaying its random numbers | identical maps |
| uPAM, growing one patch | CLUMPY's patcher | `evoland.plus`'s patch is always one the published algorithm can produce; CLUMPY adds a connectedness step and approximates the elongation moments |
| rank-and-fill | lulcc's Ordered model | identical wherever each growing class has a single source |
| uSAM, whole ensemble | the potentials (Kolmogorov–Smirnov) | not rejected |
| uPAM, whole ensemble, aggregation allowed | the potentials (Kolmogorov–Smirnov) | narrowly rejected: D = 0.006, p = 0.01 |
| uPAM, whole ensemble, aggregation avoided | the potentials (Kolmogorov–Smirnov) | rejected: D = 0.016, p = 0.002 |

**uPAM is unbiased cell by cell only if patches are single cells.**
Nearly all patches estimated on the Fig. 2 landscape are, so there uPAM is biased mostly by avoiding aggregation.
With larger patches, only the pivot is drawn from the potentials; the rest grows into the best-scoring neighbors.
Mazy (2022, App. 3.A.2) therefore assumes potentials that vary little over a patch, which a process that changes single cells violates (`010-verify-upam-bias`).
Averaged over a neighborhood of 7 × 7 cells, change follows such potentials closely (largest gap below 1 %).
On potentials that vary smoothly, growth toward the best neighbors shifts change to more probable cells even at that scale (gap 2–7 %).

**The observed map of Fig. 2 is a lucky draw.**
It follows the true probabilities more closely than nearly every other seed (`010d-observed-fit-seeds`), so the figure must not suggest that observed change usually lies that close to its expectation.
