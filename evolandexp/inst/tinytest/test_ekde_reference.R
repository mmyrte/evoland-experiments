# The port of the eKDE against the Python reference: clumpy, ekde and hyperclip, in the uv
# environment of the repository. Set EKDE_REFERENCE_PYTHON to the absolute path of its
# interpreter, `<repository>/.venv/bin/python`; the tests run in another directory.
library(data.table)
lgr::get_logger("mlr3")$set_threshold("warn")

reference_python <- Sys.getenv("EKDE_REFERENCE_PYTHON", project_python())
if (!file.exists(reference_python)) {
  exit_file("no Python reference")
}

# writes the tables with all 17 digits, so that both sides read the same doubles; returns a
# function that reads the outputs
run_reference <- function(config, tables) {
  work_dir <- tempfile("ekde-reference-")
  dir.create(work_dir)
  for (name in names(tables)) {
    as.data.table(tables[[name]])[,
      lapply(.SD, \(x) if (is.double(x)) sprintf("%.17g", x) else x)
    ] |>
      fwrite(file.path(work_dir, paste0(name, ".csv")))
  }
  jsonlite::write_json(config, file.path(work_dir, "config.json"), auto_unbox = TRUE, digits = NA)
  output <- system2(
    reference_python,
    c(system.file("ekde-reference", "reference.py", package = "evolandexp"), work_dir),
    stdout = TRUE,
    stderr = TRUE
  )
  if (!is.null(attr(output, "status"))) {
    stop("the reference failed:\n", paste(output, collapse = "\n"))
  }
  function(name) as.matrix(fread(file.path(work_dir, paste0(name, ".csv")), header = TRUE))
}
expect_close <- function(current, target, tolerance, ...) {
  expect_true(all(abs(current - target) <= tolerance * pmax(abs(target), 1e-300)), ...)
}
# ekde_fit() sorts the rows before whitening, the reference takes them in the order given; the
# same order makes both round alike
sort_rows <- function(X) {
  X <- X[do.call(order, unname(as.data.frame(X))), , drop = FALSE]
  colnames(X) <- paste0("x", seq_len(ncol(X)))
  X
}

# clipped volumes
set.seed(4)
for (d in c(2L, 4L)) {
  A <- matrix(rnorm(d * d), d)
  R <- rnorm(d)
  centers <- matrix(rnorm(300 * d, sd = 0.5), ncol = d)
  read <- run_reference(
    list(mode = "volumes", h = 0.8, zero = 1e-14),
    list(A = A, R = data.table(r = R), C = centers)
  )
  volumes <- evolandexp:::ekde_clipped_volumes_cpp(A, R, centers, 0.8, 1e-14)
  expect_true(max(abs(volumes - read("volumes")[, 1])) < 1e-12)
}

# densities
x1 <- matrix(rgamma(400, 2), ncol = 1)
x2 <- cbind(rgamma(500, 2), 0)
x2[, 2] <- 0.6 * x2[, 1] + rexp(500)
for (case in list(
  list(x = x1, bounds = "none"),
  list(x = x1, bounds = "left"),
  list(x = x2, bounds = c("left", "both")),
  list(x = cbind(x2, x2[, 1] * rexp(500)), bounds = rep("left", 3))
)) {
  train <- sort_rows(case[["x"]])
  query <- train + rnorm(length(train))
  read <- run_reference(
    list(mode = "density", bounds = as.list(case[["bounds"]]), canonical_signs = TRUE),
    list(train = train, pred = query)
  )
  model <- ekde_fit(train, bounds = case[["bounds"]])
  expect_close(ekde_predict(model, query), read("density")[, 1], 1e-10)
}

# Bayes-eKDE with clumpy's adjustment
make_case <- function(n, d, n_classes, seed) {
  set.seed(seed)
  x <- matrix(rgamma(n * d, 2), ncol = d)
  if (d >= 5) {
    x[, 4:5] <- rpois(n * 2, 3) # integer counts, with ties
  }
  signal <- x[, 1] - 0.5 * x[, 2] + 0.3 * x[, 3]
  y <- if (n_classes == 2L) {
    as.integer(runif(n) < plogis(-3 + signal))
  } else {
    z <- signal + rnorm(n)
    cut(z, quantile(z, c(0, 0.6, 0.9, 1)), labels = FALSE, include.lowest = TRUE)
  }
  row_order <- do.call(order, unname(as.data.frame(x)))
  data.table(sort_rows(x), y = y[row_order])
}
for (case in list(
  list(train = make_case(4000, 3, 3L, 5), pred = make_case(3000, 3, 3L, 6), remainder = "1"),
  list(train = make_case(6000, 5, 2L, 7), pred = make_case(5000, 5, 2L, 8), remainder = "0")
)) {
  query <- case[["pred"]][, !"y"]
  read <- run_reference(
    list(mode = "bayes", bounds = rep("left", ncol(query)), canonical_signs = TRUE, seed = 1),
    list(train = case[["train"]], pred = query)
  )
  learner <- mlr3::lrn(
    "classif.ekde",
    bounds = "left",
    adjustment = "clumpy",
    remainder_class = case[["remainder"]],
    predict_type = "prob"
  )
  learner$train(mlr3::as_task_classif(
    copy(case[["train"]])[, y := factor(y)],
    target = "y"
  ))
  densities <- learner$densities(query)
  expect_close(densities, read("dens_v")[, colnames(densities)], 1e-8)
  marginal <- ekde_fit(as.matrix(query), bounds = "left") |> ekde_predict(as.matrix(query))
  expect_close(marginal, read("dens")[, 1], 1e-8)
  # the adjustment may stop at its limit of rounds, as in the reference
  prob <- suppressWarnings(learner$predict_newdata(query)$prob)
  others <- setdiff(colnames(prob), case[["remainder"]])
  expect_true(max(abs(prob[, others] - read("prob")[, others])) < 1e-8)
}
