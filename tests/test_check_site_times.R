library(testthat)
library(dplyr)
source(here::here("functions", "check_site_times.R"))

sites <- data.frame(
  MonitoringLocationIdentifier = c("KENAI_WQX-10", "KENAI_WQX-20"),
  MonitoringLocationName = c("S_m_05", "S_m_01"),
  river_mile = c("5", "1"),
  location_name = c("Site Five", "Site One")
)
d <- tibble::tribble(
  ~lab_name, ~monitoring_location_id, ~sample, ~sample_type, ~sample_condition, ~collect_date, ~collect_time,
  "L", "10", "a", "Primary", NA, as.Date("2030-05-01"), hms::as_hms("09:30:15"),
  "L", "10", "a", "Primary", NA, as.Date("2030-05-01"), hms::as_hms("09:10:00"),
  "L", "20", "b", "Primary", NA, as.Date("2030-05-01"), hms::as_hms("08:00:00"),
  "L", "20", "b", "Primary", NA, as.Date("2030-07-01"), hms::as_hms("10:00:00"),
  "L", "20", "c", "Dup", "Field Duplicate", as.Date("2030-07-02"), hms::as_hms("10:05:00"),
  "L", "30", "d", "Primary", NA, as.Date("2030-07-01"), NA
)

test_that("grid is ordered by river mile with one column per date", {
  out <- site_event_times(d, sites)
  expect_equal(out$monitoring_location_id, c("20", "10", "30"))
  expect_true(all(c("2030-05-01", "2030-07-01") %in% names(out)))
  expect_false("2030-07-02" %in% names(out))
  expect_equal(out[["2030-05-01"]][out$monitoring_location_id == "10"], "09:10")
  expect_equal(out[["2030-05-01"]][out$monitoring_location_id == "30"], "")
  expect_equal(out[["2030-07-01"]][out$monitoring_location_id == "30"], "(no time)")
  expect_true(is.na(out$site_name[out$monitoring_location_id == "30"]))
})

test_that("missing times are listed", {
  out <- missing_collect_times(d)
  expect_equal(nrow(out), 1)
  expect_equal(out$monitoring_location_id, "30")
})
