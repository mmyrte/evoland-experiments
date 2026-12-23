lgr::get_logger("mlr3")$set_threshold("warn")

# two informative features, one redundant copy of the first, three nuisance features
set.seed(42)
n <- 600L
dat <- data.frame(
  x1 = rnorm(n),
  x2 = rnorm(n),
  noise1 = rnorm(n),
  noise2 = runif(n),
  noise3 = factor(sample(letters[1:4], n, replace = TRUE))
)
dat[["x1_copy"]] <- dat[["x1"]] + rnorm(n, sd = 0.3)
dat[["y"]] <- factor(dat[["x1"]] + dat[["x2"]] + rnorm(n, sd = 0.5) > 0)
task <- mlr3::as_task_classif(dat, target = "y", positive = "TRUE")
x <- task$data(cols = task$feature_names)
y <- task$truth()
nuisance <- c("noise1", "noise2", "noise3")

train <- function(..., seed = 1) {
  learner <- mlr3::lrn("classif.grrf", ...)
  set.seed(seed)
  learner$train(task)
}
plain_forest <- function(num.trees, seed = 1) {
  set.seed(seed)
  ranger::ranger(x = x, y = y, num.trees = num.trees, importance = "impurity", num.threads = 1L)
}
tree_sizes <- function(forest) {
  seq_len(forest[["num.trees"]]) |>
    vapply(\(tree) nrow(ranger::treeInfo(forest, tree)), integer(1))
}

expect_equal(
  mlr3::lrn("classif.grrf")$param_set$default[c("gamma", "lambda", "num.trees", "max.depth")],
  list(gamma = 0.5, lambda = 1, num.trees = 500L, max.depth = 0L)
)

# the coefficient of Deng & Runger (2013)
model <- train(gamma = 0.7, lambda = 0.6, num.trees = 50L)$model
importance <- plain_forest(50L)[["variable.importance"]]
expect_equal(model[["importance_initial"]], importance)
expect_equal(model[["coef_reg"]], (1 - 0.7) * 0.6 + 0.7 * importance / max(importance))
expect_equal(model[["forest"]][["call"]][["regularization.factor"]], unname(model[["coef_reg"]]))

# parameters reach ranger
forest <- train(
  num.trees = 7L,
  mtry = 3L,
  min.node.size = 5L,
  max.depth = 2L,
  replace = FALSE,
  splitrule = "extratrees",
  balance_classes = TRUE
)$model[["forest"]]
expect_equal(
  forest[c("num.trees", "mtry", "min.node.size", "max.depth", "replace", "splitrule")],
  list(
    num.trees = 7,
    mtry = 3,
    min.node.size = 5,
    max.depth = 2,
    replace = FALSE,
    splitrule = "extratrees"
  )
)
expect_true(all(tree_sizes(forest) <= 7L))
expect_equal(
  forest[["call"]][["case.weights"]],
  as.numeric(n / (2 * table(y)[as.character(y)])),
  info = "balance_classes = TRUE"
)

# replacing all values leaves the declared defaults in place
learner <- mlr3::lrn("classif.grrf", max.depth = 2L)
learner$param_set$values <- list(num.trees = 5L)
forest <- learner$train(task)$model[["forest"]]
expect_equal(forest[["call"]][["num.threads"]], 1L)
expect_null(forest[["call"]][["case.weights"]])
expect_true(any(tree_sizes(forest) > 7L))

# gamma = 0, lambda = 1 is an ordinary random forest
model <- train(gamma = 0, lambda = 1, num.trees = 50L)$model
expect_null(model[["importance_initial"]])
expect_identical(
  model[["forest"]][c("variable.importance", "predictions")],
  plain_forest(50L)[c("variable.importance", "predictions")]
)
expect_true(all(train(gamma = 0, lambda = 0.5, num.trees = 10L)$model[["coef_reg"]] == 0.5))

# nuisance features score below informative ones, more so than in the first forest
learner <- train(gamma = 0.9, num.trees = 200L, seed = 4)
importance <- learner$importance()
nuisance_share <- \(x) sum(x[nuisance]) / sum(x)
expect_true(max(importance[nuisance]) < min(importance[c("x1", "x2")]))
expect_true(
  nuisance_share(importance) < nuisance_share(learner$model[["importance_initial"]])
)

# as a filter, here and on a mirai daemon
filter <- mlr3filters::flt("importance", learner = mlr3::lrn("classif.grrf", num.trees = 20L))
filter$calculate(task)
expect_true(setequal(names(filter$scores), task$feature_names) && all(filter$scores >= 0))
if (requireNamespace("mirai", quietly = TRUE)) {
  mirai::daemons(1)
  scores <- mirai::mirai(filter$calculate(task)$scores, filter = filter, task = task)[]
  mirai::daemons(0)
  expect_true(setequal(names(scores), task$feature_names))
}

# probability prediction
split <- mlr3::partition(task)
prediction <-
  mlr3::lrn("classif.grrf", num.trees = 50L, predict_type = "prob")$train(
    task,
    split[["train"]]
  )$predict(task, split[["test"]])
expect_equal(colnames(prediction$prob), task$class_names)
expect_equal(rowSums(prediction$prob), rep(1, length(split[["test"]])))
expect_true(prediction$score(mlr3::msr("classif.auc")) > 0.8)
