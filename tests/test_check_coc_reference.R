library(testthat)
library(dplyr)
source(here::here("functions", "check_coc_reference.R"))

d <- tibble::tribble(
  ~lab_name, ~lab_sample, ~sample, ~monitoring_location_id, ~sample_type, ~collect_date, ~collect_time, ~rec_date, ~analyte, ~analytical_method_raw, ~analytical_method, ~epa_analysis_id,
  "Lab1", "L-1", "RM 5-Site One", "1", "Primary",   as.Date("2030-05-01"), hms::as_hms("09:00:00"), as.Date("2030-05-02"), "Alpha", "M 1", "M1", "M1",
  "Lab1", "L-1", "RM 5-Site One", "1", "Primary",   as.Date("2030-05-01"), hms::as_hms("09:00:00"), as.Date("2030-05-02"), "Beta",  "M 2", "M2", "M2",
  "Lab1", "L-2", "RM 5-Site One", "1", "Field Duplicate", as.Date("2030-05-01"), hms::as_hms("09:05:00"), as.Date("2030-05-02"), "Alpha", "M 1", "M1", "M1",
  "Meter", NA, "RM 5-Site One", "1", "Primary", as.Date("2030-05-01"), hms::as_hms("09:00:00"), NA, "pH", "P", "P", "P"
)

test_that("methods table groups by lab, date and raw method", {
  out <- coc_methods_table(d, "P")
  expect_equal(nrow(out), 2)
  expect_false("Meter" %in% out$lab_name)
  expect_equal(out$n_samples[out$analytical_method_raw == "M 1"], 2)
  expect_equal(out$analytes[out$analytical_method_raw == "M 1"], "Alpha")
})

test_that("samples table has one row per lab sample, duplicates kept", {
  out <- coc_samples_table(d, "P")
  expect_equal(nrow(out), 2)
  expect_equal(out$n_analytes[out$lab_sample == "L-1"], 2)
  expect_equal(out$analytes[out$lab_sample == "L-1"], "Alpha; Beta")
})

test_that("without an in-situ list nothing is dropped", {
  expect_equal(nrow(coc_samples_table(d)), 3)
})

test_that("counts table gives counts by type and a Total row", {
  out <- coc_counts_table(d, "P")
  expect_equal(nrow(out), 3)
  expect_equal(out$sample_type, c("Field Duplicate", "Primary", "Total"))
  expect_equal(out$n_lab_samples, c(1, 1, 2))
  expect_equal(out$n_site_labels, c(1, 1, 1))
})
