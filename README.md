# evoland-experiments

Experiments with [`evoland.plus`](https://github.com/ethzplus/evoland.plus), not meant for general use.
Each dated directory is a self-contained experiment with a numbered pipeline, a `README.md` (purpose, design, findings) and a `TODO.md` (open work).

## Experiments

| Status | Directory | Purpose |
| --- | --- | --- |
| active | [`2026-05-ssp-ch/`](2026-05-ssp-ch/) | The [SSP-CH scenarios](https://ssp-ch-szenarien.wsl.ch/en/) re-implemented on `evoland.plus` with reproducible data sources |
| active | [`2026-09-paper-figures/`](2026-09-paper-figures/) | Fig. 2 of the model description paper, and the verification of the allocators against CLUMPY and lulcc |
| active | [`2026-09-model-comparison/`](2026-09-model-comparison/) | Fig. 3 of the paper: estimators crossed with the allocators of `evoland.plus`, lulcc, Dinamica EGO and CLUinPy |
| dormant | [`2026-07-ssp-rsofun/`](2026-07-ssp-rsofun/) | Process-based predictors of land-use suitability from [rsofun](https://github.com/mmyrte/rsofun); a design record |
| reference | [`2025-10-valparish/`](2025-10-valparish/) | An early complete pipeline, not expected to run |

Code that several experiments share is the R package [`evolandexp/`](evolandexp/): the validation metrics that `evoland.plus` does not have, the mlr3 learners `classif.grrf` and `classif.ekde`, and access to the Python tools.
The code follows the style guide in [`AGENTS.md`](AGENTS.md).

## Setup

- **R packages**: `rproject.toml`, installed with [rv](https://a2-ai.github.io/rv-docs/) (`rv sync`), pins `evoland.plus` and installs `evolandexp`. Without rv, R uses its default library; `R_LIBS` can point to another build of `evoland.plus`.
- **Python** (the 2026-09 experiments): `uv sync`. CLUinPy is cloned on first use.
- **Dinamica EGO** (the 2026-09 experiments): see `vignette("install-dinamica", package = "evoland.plus")`. Its license forbids redistribution; the dev container takes it from a private image.
- **Reports**: the [Quarto CLI](https://quarto.org) and git-lfs.
- Use a UTF-8 locale (`LC_ALL=C.UTF-8`), or labels are written with escaped characters.

The dev container in `.devcontainer/` provides all of this.

## Conventions

- **Steps are named `NNN[d]-slug.{qmd,r}`** and run in lexical order.
  Steps that share a number are independent and may run in parallel; a step that needs another gets the next number.
  Multiples of ten mark phases of the pipeline.
  A trailing `d` marks a diagnostic, which nothing depends on.
- **Run steps from the repository root** with `./execute-all.sh [--workers N] '<glob>'`, e.g. `'2026-05-ssp-ch/0[0-3][0-9]-*.qmd'`.
- **Reports** go to `html-reports/` beside the sources, tracked by git-lfs and committed ad hoc.
- **State** lives in a DuckLake database per experiment (`*.evolanddb`, git-ignored).
- **Results** of expensive steps go to `results/` (Parquet through git-lfs, CSV). Plot steps read only those, so figures can be redrawn elsewhere.
- **Data** are downloaded from public sources and checked against their md5 sum with `evoland.plus::download_and_verify()` where possible.

## Threads without a home

- **Interventions:** `evoland.plus` should offer an interface to build them on, and not implement them; see [`2026-05-ssp-ch/TODO.md`](2026-05-ssp-ch/TODO.md), Interventions.
- **Ecosystem services:** a standard interface from land-use projections to ecosystem service models; see [evoland-plus-HPC](https://github.com/ethzplus/evoland-plus-HPC/).
- **Water routing:** a lightweight stand-in (e.g. WhiteboxTools) before coupling WASIM; see [`2026-07-ssp-rsofun/README.md`](2026-07-ssp-rsofun/README.md), section 1.
