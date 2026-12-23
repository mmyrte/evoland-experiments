# Development instructions

If you are a human, take these instructions as guidance.
If you are an agent, follow these instructions.

This repository holds the experiments that use the R package [`evoland.plus`](https://github.com/ethzplus/evoland.plus), among them those behind the paper on it.
Each experiment is a dated directory (`<year>-<month>-<name>/`) with a `README.md` and numbered steps, run from the repository root.

## Where things go

| What                                                             | Where                           |
| ---------------------------------------------------------------- | ------------------------------- |
| Purpose of an experiment, rationale for its design, main findings | its `README.md`                 |
| What a step reads, does and writes; why a line is as it is        | header and comments of the step |
| Open work                                                        | the experiment's `TODO.md`      |
| Functions used by two or more steps or experiments               | the R package in `evolandexp/`  |
| Settings shared by the steps of one experiment                   | its `common.r`                  |
| The history of a script or a result                              | commit messages                 |

- Don't `source()` functions from another step; move them into `evolandexp`.
- Steps are numbered in running order, in tens; steps with the same number don't depend on each other. A `d` after the number (`010d-`) marks a diagnostic that nothing depends on.
- Raw outputs go to `results/`, figures to `figures/`, both within the experiment.

## Setup

`rv sync` installs all dependencies including `evolandexp`, see `rproject.toml`; without rv, use `R CMD INSTALL evolandexp`.
Reinstall the package after changing it: the steps and their mirai daemons load the installed version.

## Style

Read [`devdocs/style.md`](devdocs/style.md) before writing or editing code or prose.
The rules that apply everywhere:

- In R, prefer an unbroken pipe with a short comment over naming intermediate results that are used only once.
- Comment why, not what.
- Let errors propagate; only add guards where the default message would confuse the user.
- Format what you change: `air format <file>` for R, `git clang-format` for C++.
- Don't reformat or rewrite code unrelated to your change.

## Changing a step

A change of style must not change results.
Random numbers are part of the result: keep the order of the draws.
Run the step before and after, and compare its CSV and parquet outputs.
Dinamica EGO is not reproducible between runs, even with a seed, so compare the steps downstream of it on the same maps.

## Testing the package

- All tests: `R -e "tinytest::build_install_test('evolandexp')"`
- One file: `R -e "pkgload::load_all('evolandexp'); tinytest::run_test_file('evolandexp/inst/tinytest/<file>.R')"`
- After changing a `#'` block or an Rcpp export: `R -e "roxygen2::roxygenize('evolandexp')"`; commit `man/`, `NAMESPACE` and the `RcppExports` files.
