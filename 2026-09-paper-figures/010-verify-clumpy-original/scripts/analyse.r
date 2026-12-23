# Placement of change in the ensembles of the original clumpy (2022 commit), the repaired clumpy and
# evoland: by the percentile of the changed cells among the candidates for the same transition
# (?evolandexp::transition_percentiles), against the true probabilities and against the potentials
# each allocator was given.
#
# CMP_DATA      exported landscape of Fig. 2 (landscape.csv, transitions.csv, truth.csv,
#               ranger-potentials.csv)
# CMP_ORIG      output directory of the original's runs (orig-changes.csv, orig-stats.csv,
#               clumpy-potentials-orig.csv); table.csv, patch-stats.csv, per-run.csv,
#               orig-vs-repaired.csv and cdfs.rds are written there
# CMP_REPAIRED  optional: output directory of the repaired clumpy (clumpy-changes.csv,
#               clumpy-stats.csv, clumpy-potentials.csv) and of run_evoland.r (evo_*.rds)

suppressMessages(library(data.table))
library(evolandexp)

data_dir <- Sys.getenv("CMP_DATA")
orig_dir <- Sys.getenv("CMP_ORIG")
repaired_dir <- Sys.getenv("CMP_REPAIRED")
stopifnot(
  "CMP_DATA is not set" = nzchar(data_dir),
  "CMP_ORIG is not set" = nzchar(orig_dir)
)
has_repaired <- nzchar(repaired_dir) && file.exists(file.path(repaired_dir, "clumpy-changes.csv"))
N_BOOTSTRAP <- 100L
PERCENTILE_GRID <- seq(0, 1, by = 0.005)
set.seed(1)

land <- fread(file.path(data_dir, "landscape.csv"))[order(cell), .(cell, from = lulc2)]
transitions <- fread(file.path(data_dir, "transitions.csv"))
truth <- fread(file.path(data_dir, "truth.csv"))[, .(from, to, cell, p = q)]

# --- Potentials -------------------------------------------------------------------------------

potentials <- list(
  ranger = fread(file.path(data_dir, "ranger-potentials.csv"))[
    transitions,
    on = "id_trans",
    .(from, to, cell, p = value)
  ],
  orig = fread(file.path(orig_dir, "clumpy-potentials-orig.csv")),
  repaired = if (has_repaired) fread(file.path(repaired_dir, "clumpy-potentials.csv"))
) |>
  Filter(f = Negate(is.null))

# candidates without a potential have potential 0
percentiles <- lapply(potentials, function(x) {
  copy(truth)[,
    p := 0
  ][
    x,
    on = .(cell, from, to),
    p := i.p
  ] |>
    transition_percentiles(by = c("from", "to"))
}) |>
  rbindlist(idcol = "potentials")
percentiles_truth <- transition_percentiles(truth, by = c("from", "to"))

# --- Ensembles --------------------------------------------------------------------------------
#
# One row per changed cell. `reference` is the single-cell ensemble of the same implementation on
# the same potentials.

label_clumpy <- function(changes, implementation, own_potentials) {
  changes[, .(
    variant = paste(implementation, variant),
    impl = implementation,
    run_variant = variant,
    potentials = fifelse(grepl("-rangerpot$", variant), "ranger", own_potentials),
    reference = paste(
      implementation,
      fifelse(grepl("-rangerpot$", variant), "mono-rangerpot", "mono")
    ),
    run = seed,
    cell,
    post
  )]
}
read_evoland <- function(path) {
  tag <- sub("^evo_(.*)\\.rds$", "\\1", basename(path))
  runs <- readRDS(path)
  data.table(
    variant = tag,
    impl = "evoland",
    run_variant = tag,
    potentials = if (grepl("ranger", tag)) "ranger" else "repaired",
    reference = paste0("evo08-usam-", sub("^.*-", "", tag)),
    run = rep(runs[["seeds"]], each = ncol(runs[["posts"]])),
    cell = rep(seq_len(ncol(runs[["posts"]])), times = nrow(runs[["posts"]])),
    post = as.vector(t(runs[["posts"]]))
  )
}

orig_changes <- fread(file.path(orig_dir, "orig-changes.csv"))
changes <- label_clumpy(orig_changes, "original", "orig")
if (has_repaired) {
  repaired_changes <- fread(file.path(repaired_dir, "clumpy-changes.csv"))[
    variant %in% orig_changes[["variant"]]
  ]
  evoland_changes <-
    list.files(
      repaired_dir,
      "^evo_evo(08-u[sp]am|1067-merge)-(clumpy|ranger)\\.rds$",
      full.names = TRUE
    ) |>
    lapply(read_evoland)
  changes <- rbindlist(c(
    list(changes, label_clumpy(repaired_changes, "repaired", "repaired")),
    evoland_changes
  ))
}
ensembles <- unique(changes[, .(variant, impl, run_variant, potentials, reference)])

changes <- changes[
  land,
  on = "cell",
  nomatch = NULL
][
  from != post
][
  percentiles_truth,
  on = .(cell, from, post = to),
  percentile_true := i.percentile
][
  percentiles,
  on = .(potentials, cell, from, post = to),
  percentile_pot := i.percentile
][
  order(match(variant, ensembles[["variant"]]))
]

# --- Scores per realisation -------------------------------------------------------------------

per_run <- changes[,
  .(
    n_changed = .N,
    share_top5_true = mean(percentile_true > 0.95),
    share_top5_pot = mean(percentile_pot > 0.95)
  ),
  by = .(variant, run)
]
cdfs <- changes[,
  .(
    x = PERCENTILE_GRID,
    cdf_true = ecdf(percentile_true)(PERCENTILE_GRID),
    cdf_pot = ecdf(percentile_pot)(PERCENTILE_GRID)
  ),
  by = .(variant, run)
]
allocated <- changes[,
  .N,
  by = .(variant, run, from, to = post)
][,
  .(allocated = mean(N)),
  by = .(variant, from, to)
] |>
  dcast(variant ~ paste0("q", from, to), value.var = "allocated")

# --- Table per ensemble -----------------------------------------------------------------------

standard_error <- function(x) sd(x) / sqrt(length(x))
standard_error_diff <- function(se_a, se_b) sqrt(se_a^2 + se_b^2)

# the largest gap between the median curves of two ensembles, with the standard deviation over
# resampled realisations
curve_gap <- function(name, reference_name, curve) {
  curves <- lapply(c(name, reference_name), \(v) cdfs[variant == v])
  runs <- lapply(curves, \(x) unique(x[["run"]]))
  # a run drawn repeatedly counts repeatedly
  median_curve <- function(cdf, runs) {
    cdf[.(runs), on = "run", allow.cartesian = TRUE][, median(get(curve)), keyby = x][["V1"]]
  }
  largest_gap <- function(runs) {
    gap <- median_curve(curves[[1]], runs[[1]]) - median_curve(curves[[2]], runs[[2]])
    gap[which.max(abs(gap))]
  }
  resampled <- replicate(N_BOOTSTRAP, largest_gap(lapply(runs, sample, replace = TRUE)))
  list(gap = largest_gap(runs), se = sd(resampled))
}

shares <- per_run[,
  .(
    n_real = .N,
    top5_true = mean(share_top5_true),
    top5_true_se = standard_error(share_top5_true),
    top5_pot = mean(share_top5_pot),
    top5_pot_se = standard_error(share_top5_pot),
    n_changed = mean(n_changed)
  ),
  by = variant
]
with_reference <- ensembles[reference %in% variant & reference != variant]
against_reference <- shares[
  with_reference,
  on = "variant"
][
  shares,
  on = c(reference = "variant"),
  nomatch = NULL,
  .(
    variant,
    d_top5_true = top5_true - i.top5_true,
    d_top5_true_se = standard_error_diff(top5_true_se, i.top5_true_se),
    d_top5_pot = top5_pot - i.top5_pot,
    d_top5_pot_se = standard_error_diff(top5_pot_se, i.top5_pot_se)
  )
]
gaps <- with_reference[,
  {
    gap_true <- curve_gap(variant, reference, "cdf_true")
    gap_pot <- curve_gap(variant, reference, "cdf_pot")
    .(
      cdf_gap_true = gap_true[["gap"]],
      cdf_gap_true_se = gap_true[["se"]],
      cdf_gap_pot = gap_pot[["gap"]],
      cdf_gap_pot_se = gap_pot[["se"]]
    )
  },
  by = .(variant, reference)
][,
  !"reference"
]

table <-
  list(ensembles, allocated, shares, against_reference, gaps) |>
  Reduce(f = \(x, y) merge(x, y, by = "variant", all.x = TRUE, sort = FALSE)) |>
  _[,
    quota_short := (q12 + q13 + q21 + q23) / sum(transitions[["quota"]]) - 1
  ] |>
  setcolorder(c("impl", "run_variant", "potentials", "n_real"))
fwrite(table, file.path(orig_dir, "table.csv"))
fwrite(per_run, file.path(orig_dir, "per-run.csv"))
saveRDS(list(cdfs = cdfs, tab = table), file.path(orig_dir, "cdfs.rds"))

options(width = 250)
print(
  table[, .(
    variant,
    n_real,
    top5_true,
    top5_true_se,
    d_top5_true,
    d_top5_true_se,
    top5_pot,
    d_top5_pot,
    d_top5_pot_se,
    cdf_gap_true,
    cdf_gap_pot,
    n_changed,
    q12,
    q13,
    q21,
    q23,
    quota_short
  )],
  digits = 3
)

# --- Original against repaired, variant by variant --------------------------------------------

if (has_repaired) {
  z_score <- function(a, b, se_a, se_b) (a - b) / standard_error_diff(se_a, se_b)
  original_vs_repaired <- table[impl == "original"][
    table[impl == "repaired"],
    on = "run_variant",
    nomatch = NULL,
    .(
      variant = run_variant,
      n_orig = n_real,
      n_rep = i.n_real,
      top5_true_orig = top5_true,
      top5_true_rep = i.top5_true,
      diff_top5_true = top5_true - i.top5_true,
      z_top5_true = z_score(top5_true, i.top5_true, top5_true_se, i.top5_true_se),
      top5_pot_orig = top5_pot,
      top5_pot_rep = i.top5_pot,
      diff_top5_pot = top5_pot - i.top5_pot,
      z_top5_pot = z_score(top5_pot, i.top5_pot, top5_pot_se, i.top5_pot_se),
      d_top5_true_orig = d_top5_true,
      d_top5_true_rep = i.d_top5_true,
      z_d_true = z_score(d_top5_true, i.d_top5_true, d_top5_true_se, i.d_top5_true_se),
      d_top5_pot_orig = d_top5_pot,
      d_top5_pot_rep = i.d_top5_pot,
      z_d_pot = z_score(d_top5_pot, i.d_top5_pot, d_top5_pot_se, i.d_top5_pot_se),
      n_changed_orig = n_changed,
      n_changed_rep = i.n_changed
    )
  ]
  fwrite(original_vs_repaired, file.path(orig_dir, "orig-vs-repaired.csv"))
  print(original_vs_repaired, digits = 3)
}

# --- Patch statistics per variant and transition ----------------------------------------------

patch_stats <- rbind(
  fread(file.path(orig_dir, "orig-stats.csv"))[, impl := "original"],
  if (has_repaired) {
    fread(file.path(repaired_dir, "clumpy-stats.csv"))[
      variant %in% orig_changes[["variant"]]
    ][,
      impl := "repaired"
    ]
  },
  fill = TRUE
)[,
  .(
    n_real = uniqueN(seed),
    quota = quota[1],
    allocated = mean(allocated),
    attempts = mean(attempts),
    failed = mean(failed),
    mean_patch = mean(mean_patch, na.rm = TRUE),
    refits = mean(refits),
    seconds = mean(seconds)
  ),
  by = .(impl, variant, from, to)
]
fwrite(patch_stats, file.path(orig_dir, "patch-stats.csv"))
