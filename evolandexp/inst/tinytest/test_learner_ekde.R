library(data.table)
lgr::get_logger("mlr3")$set_threshold("warn")

make_data <- function(n, seed, n_classes) {
  set.seed(seed)
  x <- matrix(rgamma(n * 3, 2), ncol = 3, dimnames = list(NULL, c("a", "b", "c")))
  signal <- x[, 1] - 0.5 * x[, 2] + 0.3 * x[, 3]
  y <- if (n_classes == 2L) {
    factor(runif(n) < plogis(-3 + signal), c("FALSE", "TRUE"))
  } else {
    cut(signal + rnorm(n), c(-Inf, 1, 3, Inf), labels = c("p", "q", "r"))
  }
  cbind(as.data.table(x), y = y)
}
make_learner <- function(...) {
  mlr3::lrn("classif.ekde", predict_type = "prob", bounds = "left", ...)
}

# probabilities consistent with the priors
for (n_classes in 2:3) {
  dat <- make_data(3000, 11 + n_classes, n_classes)
  task <- mlr3::as_task_classif(dat, target = "y")
  prior <- prop.table(table(dat[["y"]]))
  prob <- make_learner()$train(task)$predict(task)$prob
  expect_true(all(prob >= 0 & prob <= 1))
  expect_equal(rowSums(prob), rep(1, nrow(dat)))
  expect_equal(colMeans(prob), c(prior)[colnames(prob)], tolerance = 1e-9)

  # without the adjustment, Bayes' rule with the mixture as rho(z)
  unadjusted <- make_learner(adjustment = "none")$train(task)
  joint <- sweep(unadjusted$densities(dat), 2L, prior[task$class_names], "*")
  expect_equal(unadjusted$predict(task)$prob, joint / rowSums(joint))
}

dat <- make_data(3000, 13, 2L)
task <- mlr3::as_task_classif(dat, target = "y", positive = "TRUE")
learner <- make_learner()$train(task)
prob <- learner$predict(task)$prob

# neither the threads nor the order of the rows matter
threaded <- make_learner(num_threads = 3L)$train(task)
expect_identical(threaded$model, learner$model)
expect_identical(threaded$predict(task)$prob, prob)
shuffled <- sample(nrow(dat))
expect_identical(
  make_learner()$train(mlr3::as_task_classif(dat[shuffled], target = "y"))$model[["kde"]],
  learner$model[["kde"]][c("FALSE", "TRUE")]
)
expect_identical(learner$predict_newdata(dat[shuffled])$prob, prob[shuffled, ])

# clumpy's adjustment: the negative class takes the remainder; its loop does not converge here
prob_clumpy <- suppressWarnings(
  make_learner(adjustment = "clumpy")$train(task)$predict(task)$prob
)
expect_true(all(prob_clumpy >= 0 & prob_clumpy <= 1))
expect_equal(rowSums(prob_clumpy), rep(1, nrow(dat)))

# where every density is 0
expect_equal(
  learner$predict_newdata(data.table(a = 100, b = 100, c = 100))$prob[1, ],
  learner$model[["prior"]]
)

response <- mlr3::lrn("classif.ekde", bounds = "left")$train(task)$predict(task)
expect_true(response$score(mlr3::msr("classif.acc")) > 0.8)

expect_error(mlr3::lrn("classif.ekde")$train(mlr3::tsk("german_credit")))
expect_error(
  data.table(a = rnorm(100), b = 1, y = factor(rep(c("u", "v"), 50))) |>
    mlr3::as_task_classif(target = "y") |>
    mlr3::lrn("classif.ekde")$train(),
  "constant column.*b"
)

# a stored learner predicts in a session that has not attached the package, and on a daemon
path <- tempfile(fileext = ".qs2")
qs2::qs_save(list(learner = learner, task = task, prob = prob), path)
script <- sprintf(
  "x <- qs2::qs_read('%s'); cat(identical(x$learner$predict(x$task)$prob, x$prob))",
  path
)
expect_equal(
  system2(
    file.path(R.home("bin"), "Rscript"),
    c("--no-init-file", "-e", shQuote(script)),
    stdout = TRUE
  ),
  "TRUE"
)
if (requireNamespace("mirai", quietly = TRUE)) {
  mirai::daemons(1)
  result <- mirai::mirai(
    {
      learner$train(task)
      list(prob = learner$predict(task)$prob, model = learner$model)
    },
    learner = make_learner(),
    task = task
  )[]
  mirai::daemons(0)
  expect_identical(result, list(prob = prob, model = learner$model))
}

# as a transition model of evoland.plus, on the numeric predictors of its test database
helper <- system.file("tinytest", "helper_testdb.R", package = "evoland.plus")
if (nzchar(helper)) {
  library(evoland.plus)
  source(helper, local = TRUE)
  db <- suppressMessages(make_test_db(
    include_neighbors = FALSE,
    include_trans_preds = TRUE,
    include_alloc_params = FALSE
  ))
  numeric_preds <- db$pred_meta_t[data_type %in% c("float", "int"), id_pred]
  suppressMessages({
    db$trans_preds_t <- db$trans_preds_t[, is_selected := id_pred %in% numeric_preds]
    models <- fit_full_models(db, learner = make_learner())
    db$trans_models_t <- models
    predict_trans_pot(
      db,
      id_period_post = 4L,
      select_score = "no.crossval",
      select_maximize = TRUE
    )
  })
  potentials <- db$trans_pot_t
  expect_true(setequal(potentials[["id_trans"]], trans_meta_v(db)[is_viable == TRUE, id_trans]))
  expect_true(potentials[, all(value >= 0 & value <= 1)])

  # the mean potential over the training rows is the transition rate
  trans <- trans_meta_v(db)[id_trans == models[["id_trans"]][1]]
  train <- pred_wide_v(
    db,
    id_period_anterior = db$periods_t[
      is_extrapolated == FALSE & id_period > 0L,
      head(id_period, -1)
    ],
    id_trans = trans[["id_trans"]],
    id_pred = sort(numeric_preds)
  )[id_lulc_anterior == trans[["id_lulc_anterior"]] & !is.na(id_lulc_posterior)]
  fitted <- qs2::qs_deserialize(models[["learner_full"]][[1]])
  expect_equal(
    mean(fitted$predict_newdata(train)$prob[, "TRUE"]),
    train[, mean(id_lulc_posterior == trans[["id_lulc_posterior"]])],
    tolerance = 1e-9
  )
}
