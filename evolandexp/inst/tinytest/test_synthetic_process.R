# the stepwise process is that of evoland.plus::synthetic_landscape()
if (!requireNamespace("evoland.plus", quietly = TRUE)) {
  exit_file("evoland.plus is not installed")
}
set.seed(1)
landscape <- evoland.plus::synthetic_landscape(n_periods = 2L, n_cells = 40L)
set.seed(1)
template <- terra::rast(landscape[["lulc"]][[1]])
drivers <- make_drivers(template)
map_1 <- make_landscape(template, drivers)
map_2 <- step_process(map_1, drivers)
class_codes <- function(x) terra::values(x, mat = FALSE)
expect_equal(class_codes(map_1), class_codes(landscape[["lulc"]][[1]]))
expect_equal(class_codes(map_2), class_codes(landscape[["lulc"]][[2]]))

# the probabilities arrive at the coordinates of the cells they belong to
db <- create_synthetic_db(tempfile(fileext = ".evolanddb"), template)
truth <- true_probabilities(landscape, db, id_period = 2L)
anterior <- maps_to_long(landscape[["lulc"]], db)[id_period == 1L]
expect_equal(nrow(truth), nrow(landscape[["probabilities"]]))
expect_equal(anterior[truth, on = "id_coord", id_lulc], truth[["id_lulc_anterior"]])
