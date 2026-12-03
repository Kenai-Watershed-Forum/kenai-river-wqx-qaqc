# Q9 helpers: site names, dates and times as they appear in `dat`.

# One row per site (river-mile order, names from baseline_sites.csv), one column per collection
# date found in the data. Each cell is the earliest collection time (HH:MM) among primary
# results (field QC samples are left out); blank where the site has no primary result that day.
# `sites_ref` is reference/baseline_sites.csv read with colClasses = "character".
site_event_times <- function(dat, sites_ref) {
  prim <- dat[is.na(dat$sample_condition), , drop = FALSE]
  cells <- prim |>
    dplyr::group_by(monitoring_location_id, collect_date) |>
    dplyr::summarise(
      time = if (all(is.na(collect_time))) "(no time)" else
        substr(format(hms::as_hms(min(as.numeric(collect_time), na.rm = TRUE))), 1, 5),
      .groups = "drop"
    ) |>
    dplyr::mutate(collect_date = as.character(collect_date)) |>
    tidyr::pivot_wider(names_from = collect_date, values_from = time, values_fill = "")

  ref <- data.frame(
    monitoring_location_id = sub("^KENAI_WQX-", "", sites_ref$MonitoringLocationIdentifier),
    site_code = sites_ref$MonitoringLocationName,
    river_mile = suppressWarnings(as.numeric(sites_ref$river_mile)),
    site_name = sites_ref$location_name,
    stringsAsFactors = FALSE
  )
  cells |>
    dplyr::left_join(ref, by = "monitoring_location_id") |>
    dplyr::arrange(river_mile, monitoring_location_id) |>
    dplyr::relocate(monitoring_location_id, site_code, river_mile, site_name)
}

# Result rows with no collection time (informational)
missing_collect_times <- function(dat) {
  dat |>
    dplyr::filter(is.na(collect_time)) |>
    dplyr::distinct(lab_name, monitoring_location_id, sample, collect_date, sample_type) |>
    dplyr::arrange(lab_name, collect_date, sample)
}
