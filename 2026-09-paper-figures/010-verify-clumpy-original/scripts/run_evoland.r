# evoland's allocate_clumpy_cpp() on the Fig. 2 landscape, with the patch parameters and rates that
# 010-fig2-ensembles.r passes, on a given set of potentials. Needs evoland.plus before 1.0.
#
# Usage: Rscript run_evoland.r <lib> <potentials: clumpy|ranger> <method: usam|upam> <tag>
#                              <seed0> <n> [avoid (old lib only)] [batch_size] [area_dist 0|1]
#
# CMP_DATA      exported landscape
# CMP_REPAIRED  output directory of run_repaired.py (clumpy-potentials.csv); evo_<tag>.rds is
#               written there

suppressMessages(library(data.table))

# optional arguments may be missing or "NA"
args <- commandArgs(TRUE)
optional_arg <- function(position, default) {
  arg <- args[position]
  if (is.na(arg) || arg == "NA") default else methods::as(arg, class(default))
}
is_usam <- args[3] == "usam"
tag <- args[4]
seeds <- as.integer(args[5]) + seq_len(as.integer(args[6])) - 1L
avoid_aggregation <- optional_arg(7, TRUE)

data_dir <- Sys.getenv("CMP_DATA")
repaired_dir <- Sys.getenv("CMP_REPAIRED")
stopifnot(
  "CMP_DATA is not set" = nzchar(data_dir),
  "CMP_REPAIRED is not set" = nzchar(repaired_dir)
)

evoland <- loadNamespace("evoland.plus", lib.loc = args[1])
allocate_clumpy_cpp <- get("allocate_clumpy_cpp", evoland)

land <- fread(file.path(data_dir, "landscape.csv"))[order(cell)]
transitions <- fread(file.path(data_dir, "transitions.csv"))
potentials <- if (args[2] == "clumpy") {
  fread(file.path(repaired_dir, "clumpy-potentials.csv"))[
    transitions,
    on = .(from, to),
    .(id_trans, cell, value = p)
  ]
} else {
  fread(file.path(data_dir, "ranger-potentials.csv"))
}
by_transition <- lapply(transitions[["id_trans"]], \(id) potentials[id_trans == id & value > 0])

settings <- list(
  nrow = 90L,
  ncol = 90L,
  trans_from = transitions[["from"]],
  trans_to = transitions[["to"]],
  # uSAM runs on single cells
  area_mean = if (is_usam) rep(1, nrow(transitions)) else transitions[["area_mean"]],
  area_var = if (is_usam) rep(0, nrow(transitions)) else transitions[["area_var"]],
  elongation = transitions[["elongation"]],
  target_rate = transitions[["rate"]],
  method = if (is_usam) 0L else 1L,
  batch_size = optional_arg(8, 0L),
  rarefy = TRUE,
  shuffle = TRUE,
  area_dist = optional_arg(9, 0L),
  n_bins = 100L
)
if ("avoid_aggregation" %in% names(formals(allocate_clumpy_cpp))) {
  settings[["avoid_aggregation"]] <- avoid_aggregation
}

allocate_once <- function(seed) {
  set.seed(seed)
  warnings <- character()
  start <- proc.time()[["elapsed"]]
  posterior <- withCallingHandlers(
    do.call(
      allocate_clumpy_cpp,
      c(
        list(
          landscape = land[["lulc2"]],
          prob_cell = lapply(by_transition, `[[`, "cell"),
          prob_value = lapply(by_transition, `[[`, "value")
        ),
        settings
      )
    ),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  list(
    posterior = posterior,
    warnings = paste(warnings, collapse = " | "),
    seconds = proc.time()[["elapsed"]] - start
  )
}
runs <- lapply(seeds, allocate_once)
warnings <- vapply(runs, `[[`, character(1), "warnings")
seconds <- vapply(runs, `[[`, numeric(1), "seconds")

saveRDS(
  list(
    posts = do.call(rbind, lapply(runs, `[[`, "posterior")),
    warns = warnings,
    secs = seconds,
    seeds = seeds,
    lib = getNamespaceInfo(evoland, "path"),
    args = settings
  ),
  file.path(repaired_dir, paste0("evo_", tag, ".rds"))
)
message(tag, ": mean ", mean(seconds), " s per realisation; first warning: ", warnings[1])
