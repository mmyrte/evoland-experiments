# TODO: 2026-09-paper-figures

Open work only; design and findings are in [`README.md`](README.md).

## Decisions for the paper

- [ ] Which metric figure goes into the paper (main text or appendix), and whether Fig. 2b should show a kappa next to the figure of merit.
- [ ] How to present that patch sizes estimated from a neighborhood-driven process are spurious clusters, and that uPAM on them moves change to less probable cells: discussion, or a panel in the appendix.
- [ ] Show the spread of draws of the true process in Fig. 2b (a), or use a more typical seed: the observed map is an unusually good fit (`010d-observed-fit-seeds`).

## Experiments

- [ ] Replicate `010-skill-attribution` over several seeds per domain size; with one each, size and landscape are confounded.
- [ ] Give Dinamica EGO replayable members: it draws a fresh seed per run, and `-predefined-seed` gives every run the same one.
- [ ] Find out why the predictors rpart selects in `010-learner-comparison` moved between versions of `evoland.plus`.
- [ ] Recompute `table.csv` of `010-verify-clumpy-original`: its standard errors of the curve gaps come from a bootstrap that ignored repeated draws (fixed in `analyse.r`), and its ensembles are not in the repository.
