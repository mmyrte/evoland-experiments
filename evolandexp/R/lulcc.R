#' Prescribed Class Probabilities in lulcc
#'
#' lulcc allocates on the predictions of a list of fitted models. To make it allocate on given
#' probabilities, the explanatory variable of each class is the logit of its probability, and its
#' model a binomial GLM on that variable whose coefficients are set to (0, 1), so that the
#' prediction returns the probability. The GLMs are fitted only to obtain the model objects.
#'
#' @param prob RasterStack of the probability of each class, in the order of the categories of
#'   `obs`.
#' @param obs lulcc's `ObsLulcRasterStack`.
#' @param cells Indices of the raster cells to fit the GLMs on.
#' @return A list of lulcc's `ExpVarRasterList` `ef` and `PredictiveModelList` `models`.
#' @export
lulcc_fixed_models <- function(prob, obs, cells) {
  # bounded away from 0 and 1 to keep the logit finite
  suitability <- raster::stack(raster::calc(
    prob,
    \(p) stats::qlogis(pmin(pmax(p, 1e-6), 1 - 1e-6))
  ))
  names(suitability) <- paste0("suit_", seq_len(raster::nlayers(prob)))
  ef <- lulcc::ExpVarRasterList(x = suitability, pattern = "suit")
  models <- suppressWarnings(lulcc::glmModels(
    formula = Map(stats::reformulate, names(suitability), obs@labels) |> unname(),
    family = stats::binomial,
    data = lulcc::getPredictiveModelInputData(obs = obs, ef = ef, cells = cells, t = 0),
    obs = obs
  ))
  models@models <- lapply(models@models, function(model) {
    model[["coefficients"]][] <- c(0, 1)
    model
  })
  list(ef = ef, models = models)
}
