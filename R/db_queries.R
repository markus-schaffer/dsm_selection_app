#' Database Query Functions
#'
#' Functions for querying the PostgreSQL database and performing data aggregation.

#' Load zone geometries from database
#'
#' @param conn Database connection object
#' @return sf object with sub_zone and geometry columns
#' @export
load_zone_geometries <- function(conn) {
  query <- "
  SELECT
      sub_zone,
      geometry AS geometry_wkt
  FROM public.distribution_zone;
  "
  result <- DBI::dbGetQuery(conn, query)

  if (nrow(result) == 0) {
    return(NULL)
  }

  zones_sf <- st_as_sf(result, wkt = "geometry_wkt", crs = 25832)
  st_transform(zones_sf, 4326)
}

#' Query building data from public.bldgs_bbr_shm_epc
#'
#' @param conn Database connection object
#' @param sub_zones Character vector of selected sub_zone values
#' @return data.table with building data
#' @export
query_building_data <- function(conn, sub_zones) {
  if (length(sub_zones) == 0) {
    return(data.table())
  }

  placeholders <- paste0("$", seq_along(sub_zones), collapse = ", ")
  query <- sprintf("\n    SELECT sub_zone,\n           bldg_group,\n           shm_id,\n           building_id_hash,\n           epc_label_id,\n           epc_bldg_id,\n           bldg_type,\n           bldg_representative_period,\n           bldg_is_renovated,\n           bldg_sup_heating_code,\n           energy_label_classification,\n           total_heat_loss_coefficient,\n           infiltration,\n           window_to_wall_share,\n           win_conductance_share,\n           time_constant,\n           volume_to_envelope_area_ratio,\n           epc_has_secondary_heating\n    FROM public.bldgs_bbr_shm_epc\n    WHERE sub_zone IN (%s)\n  ", placeholders)

  result <- DBI::dbGetQuery(conn, query, params = as.list(sub_zones)) |> setDT()
  if ("epc_label_id" %in% names(result)) {
    result[, epc_label_id := as.character(epc_label_id)]
  }
  if ("epc_bldg_id" %in% names(result)) {
    result[, epc_bldg_id := as.character(epc_bldg_id)]
  }

  result
}

#' Merge building data with on-the-fly SHM metrics
#'
#' @param building_data Building data from public.bldgs_bbr_shm_epc
#' @param daily_energy_use_data Mean daily usage data keyed by shm_id
#' @param peak_contribution_data Peak metrics keyed by shm_id
#' @return List with group_data and meter_data tables
#' @export
merge_aggregated_data <- function(building_data, daily_energy_use_data, peak_contribution_data) {
  group_data <- copy(building_data)
  meter_data <- unique(building_data[, .(sub_zone, bldg_group, shm_id)])

  if (!is.null(daily_energy_use_data) && nrow(daily_energy_use_data) > 0) {
    group_data <- merge(group_data, daily_energy_use_data, by = "shm_id", all.x = TRUE)
    meter_data <- merge(meter_data, daily_energy_use_data, by = "shm_id", all.x = TRUE)
  }

  if (!is.null(peak_contribution_data) && nrow(peak_contribution_data) > 0) {
    group_data <- merge(group_data, peak_contribution_data, by = "shm_id", all.x = TRUE)
    meter_data <- merge(meter_data, peak_contribution_data, by = "shm_id", all.x = TRUE)
  }

  metric_cols <- c("avg_daily_kwh", "peak_value_kwh", "peak_contribution")
  for (col_name in metric_cols) {
    if (!col_name %in% names(group_data)) {
      group_data[, (col_name) := NA_real_]
    }
    if (!col_name %in% names(meter_data)) {
      meter_data[, (col_name) := NA_real_]
    }
  }

  list(group_data = group_data, meter_data = unique(meter_data))
}

#' Query customer BBR data for selected building groups
#'
#' @param conn Database connection object
#' @param bldg_groups Character vector of selected bldg_group values
#' @return data.table with customer BBR data
#' @export
query_customer_bbr <- function(conn, bldg_groups) {
  if (length(bldg_groups) == 0) {
    return(data.table())
  }

  placeholders <- paste0("$", seq_along(bldg_groups), collapse = ", ")
  query <- sprintf("\n    SELECT *\n    FROM public.cust_bbr\n    WHERE bldg_group IN (%s)\n  ", placeholders)

  DBI::dbGetQuery(conn, query, params = as.list(bldg_groups)) |> setDT()
}

#' Query mean daily energy use per SHM
#'
#' Computes the mean daily kWh for each SHM over the selected date range from
#' the precomputed \\code{public.processed_shm_daily} table.
#'
#' @param conn Database connection object
#' @param sub_zones Character vector of sub_zone values to filter by
#' @param time_start POSIXct start time
#' @param time_end POSIXct end time
#' @return data.table with columns \\code{shm_id} and \\code{avg_daily_kwh}
#' @export
query_daily_energy_use <- function(conn, sub_zones, time_start, time_end) {
  if (length(sub_zones) == 0) {
    return(data.table())
  }

  placeholders <- paste0("$", seq_along(sub_zones), collapse = ", ")
  p_start <- length(sub_zones) + 1L
  p_end <- length(sub_zones) + 2L

  query <- sprintf("\n    WITH zone_shms AS (\n      SELECT DISTINCT shm_id\n      FROM public.bldgs_bbr_shm_epc\n      WHERE sub_zone IN (%s)\n    )\n    SELECT d.shm_id, AVG(d.daily_kwh) AS avg_daily_kwh\n    FROM public.processed_shm_daily d\n    JOIN zone_shms z USING (shm_id)\n    WHERE d.day >= (($%d::timestamptz AT TIME ZONE 'Europe/Copenhagen')::date)\n      AND d.day < (($%d::timestamptz AT TIME ZONE 'Europe/Copenhagen')::date)\n    GROUP BY d.shm_id\n    ORDER BY d.shm_id\n  ", placeholders, p_start, p_end)

  params <- c(as.list(sub_zones), list(time_start, time_end))
  DBI::dbGetQuery(conn, query, params = params) |> setDT()
}

#' Query peak contribution per hourly SHM within sub_zone
#'
#' Peak contribution is the mean hourly kWh inside the selected hour window,
#' normalised by the sum of that same mean across all hourly SHMs in the same
#' sub_zone. Daily-only meters are excluded.
#'
#' @param conn Database connection object
#' @param sub_zones Character vector of sub_zone values to filter by
#' @param time_start POSIXct start time
#' @param time_end POSIXct end time
#' @param hour_start Integer start hour (0-23)
#' @param hour_end Integer end hour (0-23)
#' @return data.table with columns \\code{shm_id}, \\code{peak_value_kwh}, and
#'   \\code{peak_contribution}
#' @export
query_peak_contribution <- function(conn, sub_zones, time_start, time_end,
                                    hour_start = 0L, hour_end = 23L) {
  if (length(sub_zones) == 0) {
    return(data.table())
  }

  placeholders <- paste0("$", seq_along(sub_zones), collapse = ", ")
  p_start <- length(sub_zones) + 1L
  p_end <- length(sub_zones) + 2L
  p_hs <- length(sub_zones) + 3L
  p_he <- length(sub_zones) + 4L

  query <- sprintf("\n    WITH zone_shms AS (\n      SELECT DISTINCT shm_id, sub_zone\n      FROM public.bldgs_bbr_shm_epc\n      WHERE sub_zone IN (%s)\n    ),\n    hourly_deltas AS (\n      SELECT\n        p.shm_id,\n        z.sub_zone,\n        p.time_rounded,\n        p.heat_energy_kwh - LAG(p.heat_energy_kwh) OVER (\n          PARTITION BY p.shm_id ORDER BY p.time_rounded\n        ) AS delta_kwh\n      FROM public.processed_shm p\n      JOIN zone_shms z ON p.shm_id = z.shm_id\n      WHERE p.shm_is_hourly = TRUE\n        AND p.time_rounded >= $%d\n        AND p.time_rounded < $%d\n    ),\n    window_means AS (\n      SELECT\n        shm_id,\n        sub_zone,\n        AVG(delta_kwh) AS peak_value_kwh\n      FROM hourly_deltas\n      WHERE delta_kwh IS NOT NULL\n        AND EXTRACT(HOUR FROM time_rounded AT TIME ZONE 'Europe/Copenhagen')\n              BETWEEN $%d AND $%d\n      GROUP BY shm_id, sub_zone\n    ),\n    zone_totals AS (\n      SELECT sub_zone, SUM(peak_value_kwh) AS zone_peak_value_kwh\n      FROM window_means\n      GROUP BY sub_zone\n    )\n    SELECT\n      w.shm_id,\n      w.peak_value_kwh,\n      w.peak_value_kwh / NULLIF(z.zone_peak_value_kwh, 0) AS peak_contribution\n    FROM window_means w\n    JOIN zone_totals z ON w.sub_zone = z.sub_zone\n    ORDER BY w.shm_id\n  ", placeholders, p_start, p_end, p_hs, p_he)

  params <- c(as.list(sub_zones), list(time_start, time_end, hour_start, hour_end))
  DBI::dbGetQuery(conn, query, params = params) |> setDT()
}

#' Query processed SHM data for SHM IDs
#'
#' @param conn Database connection object
#' @param shm_ids Vector of SHM IDs
#' @param time_start POSIXct start time
#' @param time_end POSIXct end time
#' @param hour_start Integer start hour (0-23)
#' @param hour_end Integer end hour (0-23)
#' @return data.table with time series data
#' @export
query_processed_shm <- function(conn, shm_ids, time_start = NULL, time_end = NULL,
                                hour_start = 0L, hour_end = 23L) {
  if (length(shm_ids) == 0) {
    return(data.table())
  }

  params <- as.list(shm_ids)
  placeholders <- paste0("$", seq_along(shm_ids), collapse = ", ")
  clauses <- c(sprintf("shm_id IN (%s)", placeholders))
  next_param <- length(params) + 1L

  if (!is.null(time_start)) {
    clauses <- c(clauses, sprintf("time_rounded >= $%d", next_param))
    params <- c(params, list(time_start))
    next_param <- next_param + 1L
  }
  if (!is.null(time_end)) {
    clauses <- c(clauses, sprintf("time_rounded < $%d", next_param))
    params <- c(params, list(time_end))
    next_param <- next_param + 1L
  }
  if (!(is.null(hour_start) || is.null(hour_end) || (hour_start == 0L && hour_end == 23L))) {
    clauses <- c(
      clauses,
      sprintf(
        "EXTRACT(HOUR FROM time_rounded AT TIME ZONE 'Europe/Copenhagen') BETWEEN $%d AND $%d",
        next_param,
        next_param + 1L
      )
    )
    params <- c(params, list(hour_start, hour_end))
  }

  query <- sprintf("\n    SELECT shm_id, time_rounded, heat_energy_kwh\n    FROM public.processed_shm\n    WHERE %s\n    ORDER BY shm_id, time_rounded\n  ", paste(clauses, collapse = "\n      AND "))

  result <- DBI::dbGetQuery(conn, query, params = params) |> setDT()
  if (nrow(result) > 0) {
    result[, heat_energy_kwh := heat_energy_kwh - shift(heat_energy_kwh, n = 1L, type = "lag"), by = "shm_id"]
  }

  result
}
