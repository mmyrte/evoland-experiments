# TODO: 2026-09-model-comparison

Open work only; design and findings are in [`README.md`](README.md).

## Analysis

- [ ] **Variance shares in the paper** move by a few points between reruns, because Dinamica draws new seeds: report a range, or find a way to seed each member.
- [ ] **Bayes-eKDE does not replay on the synthetic landscape.** The reference takes the signs of its whitening transformation from LAPACK, and they depend on row order. `classif.ekde` in `evolandexp` fixes the signs; decide whether step `015-clumpy-kde` should use it.
- [ ] **Reliability diagrams** per estimator and ensemble, to check whether naive Bayes gains under uPAM because its probabilities are overconfident.
- [ ] **Weights of Evidence on the predictors of `evoland.plus`**, to separate binning from Dinamica's distance maps.
- [ ] **Sensitivity of the class-total allocators:** CLUE-S without conversions out of built land; elasticity and resistance at zero, since the class probabilities already carry persistence; CLUinPy's neighborhood weights, which come from its tutorial.
- [ ] **Dinamica's default patch parameters** in place of the estimates of `evoland.plus`, to show what a typical user gets.
- [ ] **Rerun the scaling benchmark**; its results predate the matrix.
- [ ] Decide which metric figure goes into the appendix, and whether the variance shares per metric belong in the paper.
- [ ] A table of tool versions for the paper.

## To report upstream

- **lulcc 1.0.4:** `ExpVarRasterList()` and `glmModels()` need `gsubfn` and `caret`, which are only suggested. `OrderedModel(stochastic = TRUE)` writes `NA` indices when its draws cannot supply enough cells, and the C code then reads out of range (reproducer: `ordered_stochastic = TRUE` in `040-alloc-lulcc.r`, seed 11501).
- **Dinamica EGO:** `CalcWOfEProbabilityMap` is not deterministic in parallel (reproducer: `probabilities.ego`, run three times with default settings). `AllocateTransitions` changes its input map in place; check whether that is documented.
