# Style guide

Adapted from the [style guide of `evoland.plus`](https://github.com/ethzplus/evoland.plus/tree/develop/devdocs/style), which also covers its database schema, table classes and SQL.
Where this file is silent, that guide applies.

## R

Base: the [tidyverse style guide](https://style.tidyverse.org/), as enforced by air (`air.toml`, line width 100).

### Syntax

- Pipe with the native `|>`, using the `_` placeholder for non-first arguments: `grep(pattern = "_t$", x = _)`.
- Don't name an intermediate result that is only used on the next line; continue the pipe instead.
  The flow of data should be visible in the shape of the code:

  ```r
  named_table_out <-
    named_table_in |>
    transformation() |>
    # keep only the cells that can still change
    filter_step()
  ```

- Do name a result that is used twice, or that marks a step the reader would look for.
- Operate on whole vectors, groups (`by`) or lists (`lapply()`, `Map()`, `rbindlist(idcol = )`) rather than filling a result by index.
  Loops are for side effects, sequential processes (one step needs the one before it) and hot loops.
- A block that appears twice with different values is a function, or a table of values to iterate over.
- `\(x)` for one-line anonymous functions, `function(x) { ... }` when the body spans lines.
- Subset lists and data.frame columns with `[["name"]]`, not `$name`, which partially matches.
  `$` is for R6 members (`db$runs_t`).
- Scripts attach the packages they use throughout (`data.table`, `ggplot2`, `evoland.plus`, `evolandexp`) and call the others as `pkg::fun()`.
  Package code always uses `pkg::fun()`; `@importFrom` is only for operators and symbols used in non-standard evaluation.

### data.table

- Work by reference: `setDT()`, `setorder()`, `setnames()`, `:=`.
  `copy()` only when the original must not change, with a comment saying so.
- Break chained `[...]` structurally, like pipes:

  ```r
  brier <-
    scores[
      metric == "brier"
    ][,
      .(value = mean(value)),
      by = .(allocator, estimator)
    ]
  ```

- Inside `[...]`, a column shadows a variable of the same name.
  Pass such a variable in through `env`, wrapped in `I()`: `runs[.(ids), on = "id_run", env = list(ids = I(id_run))]`.

### Naming

- Identifiers are `id_<entity>`, booleans `is_*` or `has_*`, counts `n_*`; quantities with a fixed unit carry it as a suffix (`elapsed_s`).
- Constants of a package or script are `SCREAMING_SNAKE_CASE`; Rcpp exports end in `_cpp`.
- Use the column names of `evoland.plus` (`id_coord`, `id_lulc_anterior`, `id_lulc_posterior`) for what they mean there, and don't invent abbreviations.

### Errors and messages

- Assertions use the named `stopifnot()` form, `stopifnot("periods must not overlap" = nrow(overlapping) == 0)`.
- Other errors use `stop(glue::glue(...), call. = FALSE)`, saying what was expected and what was found.
- Progress goes through `message()`; `print()` and `cat()` show results.

### Tests

- Use tinytest, sparingly; prefer `expect_equal()` against a literal value or table over many scalar checks.

## C++

For hot loops only; validation and data preparation stay in R.

- Format with `.clang-format` (LLVM base).
- Export with `// [[Rcpp::export]]` and the suffix `_cpp`; exports are internal and called from an R function that checks the inputs.
- Raise errors with `Rcpp::stop()`; call `Rcpp::checkUserInterrupt()` in long loops.
- Draw random numbers only through R's generator (`R::unif_rand()`), so that `set.seed()` makes runs reproducible.
- R is 1-based and C++ 0-based: convert once, at the boundary.
- Helpers that are not exported are `static`.
- Each exported function gets a `/** ... */` block: what it computes, its parameters with units and indexing, and what it returns.
  Name the source and the equation or section for an algorithm from the literature, and keep license notices.

## Prose

- State what something is and does; no marketing copy, and no rhetorical contrasts such as "it's not x, it's y".
- American spelling. `evoland.plus` in backticks, code identifiers too, functions with parentheses.
- Cite methods with author, year, a link (DOI preferred) and the equation or section.
- Markdown: one sentence per line, so that diffs show single sentences.
- A `README.md` says why an experiment is designed as it is and what it found.
  It leaves out parameter values, run logs and tables that a script or a result file already holds.
- The header of a script says in a few lines what the step reads, does and writes.
  If a comment explains the design of the experiment or interprets a result, it belongs in the `README.md`.
- roxygen: the title is a short noun phrase in title case; parameters state type, unit and range where they aren't obvious.
- Code chunks have a kebab-case `#| label:`.

### Commit messages

- Subject: `<scope>: <what changed>`, at most about 72 characters; the scope is the experiment, step or function.
- The body gives the rationale; what changed is evident from the diff.
