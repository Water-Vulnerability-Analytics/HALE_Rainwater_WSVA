#' Catchment area that a fixed storage needs to meet a constant daily demand
#'
#' Runs the daily yield-after-spillage tank model (`hi_tank_yas()`) over a grid of
#' catchment areas for every rainfall series and demand, and returns the smallest area
#' with no shortfall on any day of the record. Works for any site and storage.
#'
#' @param P matrix of daily rainfall (mm), one named column per series (e.g. "Historical").
#' @param storage_gal storage volume (gallons).
#' @param gpd constant daily demands (gallons per day).
#' @param acres catchment areas to try (acres), increasing.
#' @param treated_gal,filter_gpd optional treatment step (see `hi_tank_yas()`).
#' @return data.table: `CF` (column name of `P`), `gpd`, `acres_100` (NA if no area in `acres` suffices).
hi_catchment_needed <- function(P, storage_gal, gpd, acres, eff = 0.8, m2_per_acre = 4046.856,
                                treated_gal = NULL, filter_gpd = Inf) {
  DM <- sapply(gpd, function(g) rep(g, nrow(P)))
  sims <- data.table::CJ(series_id = seq_len(ncol(P)), dem_id = seq_along(gpd), acres = acres)
  sims[, `:=`(area_m2 = acres * m2_per_acre, tank_gal = storage_gal)]
  sims <- hi_tank_yas(P, DM, sims, eff = eff, treated_gal = treated_gal, filter_gpd = filter_gpd)
  sims[, .(acres_100 = hi_smallest_meeting(acres, rel_time, 100, tol = 1e-9)),
       by = .(CF = colnames(P)[series_id], gpd = gpd[dem_id])]
}

#' Dependable yield: the largest constant daily demand a catchment and storage meet on every day
#'
#' Tries demands from `step` to `max_gpd`, in steps of `step`, with the daily tank model
#' (`hi_shortfall_days()`) for each rainfall series, and returns the largest with no shortfall
#' on any day of the record. Works for any site and storage.
#'
#' @param P matrix of daily rainfall (mm), one named column per series.
#' @param area_m2 catchment area (m²).
#' @param storage_gal storage volume (gallons).
#' @param treated_gal,filter_gpd optional treatment step (see `hi_tank_yas()`).
#' @return named numeric vector of gallons per day, one per column of `P` (NA if even `step` falls short).
hi_dependable_yield <- function(P, area_m2, storage_gal, eff = 0.8, step = 50, max_gpd = 10000,
                                treated_gal = NULL, filter_gpd = Inf) {
  g <- seq(step, max_gpd, by = step)
  sapply(colnames(P), function(s) {
    ok <- vapply(g, function(d) !any(hi_shortfall_days(P[, s], area_m2, storage_gal, d, eff = eff,
                                                      treated_gal = treated_gal, filter_gpd = filter_gpd)), TRUE)
    if (any(ok)) max(g[ok]) else NA_real_
  })
}
