# Allocation helpers shared by 080 (backcast), 090 (extrapolation) and 091 (2030 ensemble).
#
# The workers run through map_evoland(), which gives each mirai daemon its own connection to the
# DuckLake: it takes concurrent writers, and every member writes only its own run. The daemons
# need the functions of this file, see start_workers().
#
# Deterministic changes ------------------------------------------------------------------------
#
# `det_change_t` holds land use imposed on the allocated map after allocation: one row per
# (id_run, id_period, id_coord) with the class to impose. It is read through the run lineage
# like the tables of evoland.plus, so a scenario run's assignments reach all of its members.
# Glacier change is the only producer so far: observed in the backcast (080), GloGEM
# projections in the extrapolation (052-ingest-glacier-projections -> 090/091).

# Start `n` daemons that know the functions of the `helpers` files. They share the working
# directory, because DuckLake rejects the data path of a catalog spelled differently.
start_workers <- function(n, helpers) {
  mirai::daemons(n)
  mirai::everywhere(
    {
      setwd(wd)
      for (helper in helpers) {
        source(helper)
      }
    },
    wd = getwd(),
    helpers = helpers
  )
}

det_change_table <- "det_change_t"

as_det_change_t <- function(x) {
  x <- data.table::as.data.table(x)[, .(
    id_run = as.integer(id_run),
    id_period = as.integer(id_period),
    id_coord = as.integer(id_coord),
    id_lulc = as.integer(id_lulc)
  )]
  # a run without rows for a period takes the assignments of its closest ancestor
  data.table::setattr(x, "inherit_by", "id_period")
  evoland.plus::as_ducklake_db_t(
    x,
    class_name = det_change_table,
    key_cols = c("id_run", "id_period", "id_coord"),
    partition_cols = "id_run"
  )
}

# The deterministic assignments for one period, through the run's lineage
read_det_change <- function(db, id_run, id_period) {
  if (!det_change_table %in% db$list_tables()) {
    return(data.table::data.table(id_coord = integer(0), id_lulc = integer(0)))
  }
  db$get_query(
    "select id_coord, id_lulc from {det_read_expr} where id_period = {id_period}",
    det_read_expr = db$get_read_expr(det_change_table, id_run = id_run)
  )
}

# Impose `assignments` (id_coord, id_lulc) on an allocated lulc_data_t, by reference
apply_det_change <- function(lulc, assignments) {
  lulc[assignments, on = "id_coord", id_lulc := i.id_lulc]
}

# Member allocation -----------------------------------------------------------------------------

# Allocate one period for one member run, impose the deterministic change and commit the map.
# The potentials come from the run `potentials_ancestor` generations up the lineage, which must
# hold them. The allocation replays, as allocate_one_period() seeds it with the run's `rng_seed`.
# Returns a one-row summary.
allocate_member_period <- function(
  db,
  id_run,
  id_period_post,
  select_score,
  select_maximize,
  potentials_ancestor
) {
  started <- Sys.time()
  det_change <- read_det_change(db, id_run, id_period_post)
  lulc <-
    evoland.plus::allocate_one_period(
      db,
      id_period_post = id_period_post,
      select_score = select_score,
      select_maximize = select_maximize,
      id_run = id_run,
      potentials_ancestor = potentials_ancestor
    ) |>
    apply_det_change(det_change)
  db$commit(lulc, "lulc_data_t", method = "upsert")

  data.table::data.table(
    id_run = id_run,
    id_period = id_period_post,
    n_cells = nrow(lulc),
    n_det_change = nrow(det_change),
    seconds = as.numeric(difftime(Sys.time(), started, units = "secs"))
  )
}

# Worker of 080: one member run allocates one period on the potentials of an ancestor
allocate_member <- function(item, db, ...) {
  allocate_member_period(db, id_run = item[["id_run"]], ...)
}

# Worker of 090: one member run walks consecutive periods. It predicts its own potentials for
# every period (forced, so a re-run never reuses the potentials of an earlier, different map, nor
# compounds interventions) and edits them by the interventions. `interventions` holds the
# intervention tables by SSP and period (see `interventions_for_period()`).
extrapolate_member <- function(
  item,
  db,
  id_periods,
  select_score,
  select_maximize,
  interventions
) {
  lapply(id_periods, function(p) {
    intervention_log <- predict_scenario_pot(
      db,
      id_run = item[["id_run"]],
      id_period_post = p,
      select_score = select_score,
      select_maximize = select_maximize,
      interventions = interventions[[item[["ssp"]]]][[as.character(p)]]
    )
    allocate_member_period(
      db,
      id_run = item[["id_run"]],
      id_period_post = p,
      select_score = select_score,
      select_maximize = select_maximize,
      potentials_ancestor = 0L
    )[, `:=`(
      n_cells_intervened = sum(intervention_log$n_cells_edited, na.rm = TRUE),
      # a mask that is not ingested; the warning raised for it stays inside the daemon
      interventions_skipped = toString(unique(intervention_log[is.na(n_trans), intervention]))
    )]
  }) |>
    data.table::rbindlist()
}

# Worker of 091: one scenario run predicts its potentials once, applies the scenario's
# interventions to them, then allocates its members one after another from them. `item` holds the
# members of one scenario.
allocate_scenario_members <- function(
  item,
  db,
  id_period_post,
  select_score,
  select_maximize,
  interventions
) {
  intervention_log <- predict_scenario_pot(
    db,
    id_run = item[["parent_id_run"]][1L],
    id_period_post = id_period_post,
    select_score = select_score,
    select_maximize = select_maximize,
    interventions = interventions[[item[["ssp"]][1L]]]
  )
  allocated <-
    item[["id_run"]] |>
    lapply(
      allocate_member_period,
      db = db,
      id_period_post = id_period_post,
      select_score = select_score,
      select_maximize = select_maximize,
      potentials_ancestor = 1L
    ) |>
    data.table::rbindlist()
  list(allocated = allocated, interventions = intervention_log)
}

# Predict the potentials of a run, forced because a re-run must not compound interventions onto
# already-edited potentials, and edit them. Returns the log of the interventions.
predict_scenario_pot <- function(
  db,
  id_run,
  id_period_post,
  select_score,
  select_maximize,
  interventions
) {
  evoland.plus::predict_trans_pot(
    db,
    id_period_post = id_period_post,
    select_score = select_score,
    select_maximize = select_maximize,
    force = TRUE,
    id_run = id_run
  )
  apply_allocation_interventions(db, id_run, id_period_post, interventions)
}
