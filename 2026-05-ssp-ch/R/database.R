# Database helpers shared by the steps.

# Settings and provenance of the steps, one row per key. The later steps overwrite their own keys.
commit_reporting <- function(db, values) {
  data.table::as.data.table(values)[, .(key, value = as.character(value))] |>
    evoland.plus::as_ducklake_db_t(class_name = "reporting_t", key_cols = "key") |>
    db$commit("reporting_t", method = "upsert")
}

# The land use of one period, on the model grid. The ingestion steps use it as the template to
# rasterize onto or to resample to.
lulc_rast <- function(db, id_period, id_run = 0L) {
  db$fetch("lulc_data_t", where = paste("id_period =", id_period), id_run = id_run) |>
    evoland.plus::as_lulc_data_t() |>
    terra::rast(coords = db$coords_minimal, value_col = "id_lulc", layer_cols = character())
}

# The class names of every transition, with its viability in run 0
name_transitions <- function(db) {
  classes <- db$lulc_meta_t[, .(id_lulc, name)]
  evoland.plus::trans_meta_v(db)[
    classes,
    on = c(id_lulc_anterior = "id_lulc"),
    name_anterior := i.name
  ][
    classes,
    on = c(id_lulc_posterior = "id_lulc"),
    name_posterior := i.name
  ][, .(id_trans, id_lulc_anterior, id_lulc_posterior, name_anterior, name_posterior, is_viable)]
}
