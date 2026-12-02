# plausible_ranges.R
#
# Q39 helpers. The ranges file (reference/plausible_ranges.csv) has columns
# characteristic_name, result_unit, min_plausible, max_plausible, basis. Blank bound = no bound.
# A row with characteristic_name "*" is the default for every characteristic reported in that
# unit that has no row of its own (for example, any concentration in ug/L cannot be negative).
#
#   read_plausible_ranges(path)        -> tibble, bounds numeric, units lower-cased in `unit_key`
#   apply_plausible_ranges(df, ranges) -> df plus min_plausible, max_plausible, range_source
#                                         ("specific", "default" or "none") and `outside`
#
# `df` needs characteristic_name, result_unit, result_value and result_detection_condition.
# Units are matched case-insensitively (cfu/100mL and cfu/100ml are the same unit).
# Non-detects are never "outside"; results with no value or no unit-matched range are not either.

read_plausible_ranges <- function(path = here::here("reference/plausible_ranges.csv")) {
  readr::read_csv(path, show_col_types = FALSE,
                  col_types = readr::cols(.default = readr::col_character(),
                                          min_plausible = readr::col_double(),
                                          max_plausible = readr::col_double())) |>
    dplyr::mutate(unit_key = tolower(trimws(result_unit)))
}

apply_plausible_ranges <- function(df, ranges) {
  specific <- ranges |>
    dplyr::filter(characteristic_name != "*") |>
    dplyr::transmute(characteristic_name, unit_key,
                     min_s = min_plausible, max_s = max_plausible, has_s = TRUE)
  default <- ranges |>
    dplyr::filter(characteristic_name == "*") |>
    dplyr::transmute(unit_key, min_d = min_plausible, max_d = max_plausible, has_d = TRUE)

  df |>
    dplyr::mutate(unit_key = tolower(trimws(result_unit)),
                  result_value = suppressWarnings(as.numeric(result_value)),
                  nondetect = dplyr::coalesce(result_detection_condition == "Not Detected", FALSE)) |>
    dplyr::left_join(specific, by = c("characteristic_name", "unit_key")) |>
    dplyr::left_join(default, by = "unit_key") |>
    dplyr::mutate(
      range_source = dplyr::case_when(dplyr::coalesce(has_s, FALSE) ~ "specific",
                                      dplyr::coalesce(has_d, FALSE) ~ "default",
                                      TRUE ~ "none"),
      min_plausible = dplyr::if_else(range_source == "specific", min_s, min_d),
      max_plausible = dplyr::if_else(range_source == "specific", max_s, max_d),
      outside = !nondetect & !is.na(result_value) &
        ((!is.na(min_plausible) & result_value < min_plausible) |
           (!is.na(max_plausible) & result_value > max_plausible))
    ) |>
    dplyr::select(-unit_key, -min_s, -max_s, -has_s, -min_d, -max_d, -has_d)
}
