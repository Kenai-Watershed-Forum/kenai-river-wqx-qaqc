# unit_scale.R
#
# Q40 helpers: find Characteristic/event groups whose detected values split into two clusters
# far apart in magnitude, the signature of results recorded in inconsistent units (for example
# mS/cm and uS/cm under one unit label). The unit label cannot reveal this, so magnitude is used.
#
#   unit_scale_gaps(df)                          -> one row per characteristic, unit and event:
#                                                   n, gap (largest log10 gap between sorted
#                                                   neighbours), lo and hi (values either side)
#   flag_unit_scale(gaps, threshold, reviewed)   -> gaps plus `flagged` (gap >= threshold and not
#                                                   acknowledged) and `reviewed_reason`
#   unit_scale_values(df, gaps)                  -> the individual results of the given groups,
#                                                   with side = "below gap" / "above gap"
#
# `df` needs characteristic_name, result_unit, result_value, result_detection_condition,
# activity_start_date. Non-detects, blank and non-positive values are ignored.
# `reviewed` has columns characteristic_name, collect_date, reason (year_files/unit_scale_reviewed.csv).

.unit_scale_detected <- function(df) {
  df |>
    dplyr::mutate(event = as.Date(activity_start_date),
                  result_unit = dplyr::coalesce(result_unit, "(missing)")) |>
    dplyr::filter(!dplyr::coalesce(result_detection_condition == "Not Detected", FALSE),
                  !is.na(result_value), result_value > 0)
}

unit_scale_gaps <- function(df) {
  .unit_scale_detected(df) |>
    dplyr::summarise(
      n = dplyr::n(),
      {
        o <- sort(log10(result_value))
        g <- diff(o)
        i <- if (length(g)) which.max(g) else NA_integer_
        tibble::tibble(gap = if (length(g)) max(g) else 0,
                       lo  = if (is.na(i)) NA_real_ else 10^o[i],
                       hi  = if (is.na(i)) NA_real_ else 10^o[i + 1])
      },
      .by = c(characteristic_name, result_unit, event)
    ) |>
    dplyr::arrange(dplyr::desc(gap))
}

read_unit_scale_reviewed <- function(path = here::here("year_files/unit_scale_reviewed.csv")) {
  cols <- c("characteristic_name", "collect_date", "reason")
  if (!file.exists(path)) {
    return(tibble::tibble(characteristic_name = character(), collect_date = as.Date(character()),
                          reason = character()))
  }
  x <- utils::read.csv(path, colClasses = "character", na.strings = "") |> tibble::as_tibble()
  if (!all(cols %in% names(x))) {
    stop(basename(path), " needs columns: ", paste(cols, collapse = ", "), call. = FALSE)
  }
  if (anyNA(x$reason)) stop("Every row in ", basename(path), " needs a reason", call. = FALSE)
  x$collect_date <- as.Date(x$collect_date)
  if (anyNA(x$collect_date)) stop("collect_date in ", basename(path), " must be YYYY-MM-DD", call. = FALSE)
  x[cols]
}

flag_unit_scale <- function(gaps, threshold, reviewed = read_unit_scale_reviewed()) {
  if (!is.numeric(threshold) || length(threshold) != 1 || is.na(threshold) || threshold <= 0) {
    stop("unit scale threshold must be one positive number", call. = FALSE)
  }
  gaps |>
    dplyr::left_join(dplyr::rename(reviewed, event = collect_date, reviewed_reason = reason),
                     by = c("characteristic_name", "event")) |>
    dplyr::mutate(flagged = gap >= threshold & is.na(reviewed_reason))
}

unit_scale_values <- function(df, gaps) {
  groups <- gaps |> dplyr::select(characteristic_name, result_unit, event, lo, hi)
  .unit_scale_detected(df) |>
    dplyr::inner_join(groups, by = c("characteristic_name", "result_unit", "event")) |>
    dplyr::mutate(side = dplyr::if_else(result_value < sqrt(lo * hi), "below gap", "above gap")) |>
    dplyr::select(characteristic_name, result_unit, event, side, monitoring_location_id,
                  activity_id, result_value) |>
    dplyr::arrange(characteristic_name, event, result_value)
}
