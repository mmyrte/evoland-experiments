# evoland's allocate_clumpy_cpp() on the Fig. 2 landscape, with the patch parameters and rates
# the experiment passes (captured call), on a given set of potentials.
# Usage: Rscript run_evoland.r <lib> <potentials: clumpy|ranger> <method: usam|upam> <tag>
#                              <seed0> <n> [avoid (old lib only)] [batch_size] [area_dist 0|1]
args <- commandArgs(TRUE)
lib <- args[1]; pot <- args[2]; meth <- args[3]; tag <- args[4]
seed0 <- as.integer(args[5]); n <- as.integer(args[6])
avoid <- if (length(args) >= 7 && args[7] != "NA") as.logical(args[7]) else NA
batch <- if (length(args) >= 8) as.integer(args[8]) else 0L
area_dist <- if (length(args) >= 9) as.integer(args[9]) else 0L
suppressMessages(library(data.table))
ns <- loadNamespace("evoland.plus", lib.loc = lib)
f <- get("allocate_clumpy_cpp", ns)
# CMP_DATA: the exported landscape; CMP_REPAIRED: output dir of run_repaired.py (clumpy-potentials.csv),
# where evo_<tag>.rds is written
D <- Sys.getenv("CMP_DATA"); C <- Sys.getenv("CMP_REPAIRED"); stopifnot(nzchar(D), nzchar(C))
land <- fread(file.path(D, "landscape.csv"))[order(cell)]
tr <- fread(file.path(D, "transitions.csv"))
P <- if (pot == "clumpy") {
  fread(file.path(C, "clumpy-potentials.csv"))[tr, on = .(from, to), id_trans := i.id_trans][, .(id_trans, cell, value = p)]
} else {
  fread(file.path(D, "ranger-potentials.csv"))
}
P <- P[value > 0]
a <- list(
  landscape = as.integer(land$lulc2), nrow = 90L, ncol = 90L,
  trans_from = tr$from, trans_to = tr$to,
  prob_cell = lapply(tr$id_trans, function(t) P[id_trans == t, as.integer(cell)]),
  prob_value = lapply(tr$id_trans, function(t) P[id_trans == t, value]),
  area_mean = tr$area_mean, area_var = tr$area_var, elongation = tr$elongation,
  target_rate = tr$rate, method = if (meth == "usam") 0L else 1L, batch_size = batch,
  rarefy = TRUE, shuffle = TRUE, area_dist = area_dist, n_bins = 100L
)
# uSAM as the experiment runs it: mono-pixel parameters (rarefy then divides by 1)
if (meth == "usam") { a$area_mean <- rep(1, nrow(tr)); a$area_var <- rep(0, nrow(tr)) }
if ("avoid_aggregation" %in% names(formals(f))) a$avoid_aggregation <- if (is.na(avoid)) TRUE else avoid
posts <- matrix(0L, n, 8100L); warns <- character(n); secs <- numeric(n)
for (i in seq_len(n)) {
  set.seed(seed0 + i - 1L)
  w <- character()
  t0 <- proc.time()[["elapsed"]]
  posts[i, ] <- withCallingHandlers(do.call(f, a), warning = function(x) {
    w <<- c(w, conditionMessage(x)); invokeRestart("muffleWarning")
  })
  secs[i] <- proc.time()[["elapsed"]] - t0
  warns[i] <- paste(w, collapse = " | ")
}
saveRDS(list(posts = posts, warns = warns, secs = secs, seeds = seed0 + seq_len(n) - 1L,
  lib = getNamespaceInfo(ns, "path"), args = a[setdiff(names(a), c("prob_cell", "prob_value", "landscape"))]),
  file.path(C, paste0("evo_", tag, ".rds")))
cat(tag, ": mean", mean(secs), "s per realisation; first warning:", warns[1], "\n")
