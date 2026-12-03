library(testthat)
library(dplyr)
source(here::here("functions", "check_lab_supporting_info.R"))

d <- tibble::tribble(
  ~dat_row, ~lab_name, ~analytical_method, ~epa_analysis_id, ~analyte, ~sample, ~collect_date, ~units, ~loq, ~lod, ~dl,
  1L, "LabA", "M1", "M1", "Alpha", "S1", as.Date("2030-05-01"), "mg/L", 0.5, 0.2, 0.1,
  2L, "LabA", "M1", "M1", "Beta",  "S1", as.Date("2030-05-01"), "mg/L", NA,  NA,  NA,
  3L, "LabA", "M1", "M1", "Gamma", "S1", as.Date("2030-05-01"), NA,     0.5, 0.2, 0.1,
  4L, "LabB", "M2", "M2", "Delta", "S1", as.Date("2030-05-01"), "mg/L", 1,   NA,  1,
  5L, "Meter", "P", "P",  "pH",    "S1", as.Date("2030-05-01"), "None", NA,  NA,  NA
)

test_that("summary reports percentages and source, drops in-situ", {
  out <- lab_limit_summary(d, "P", "LabB")
  expect_equal(nrow(out), 2)
  expect_equal(out$limit_source, c("Laboratory file", "Project-entered"))
  expect_equal(out$pct_with_loq[out$lab_name == "LabA"], 66.7)
  expect_equal(out$pct_with_units[out$lab_name == "LabA"], 66.7)
  expect_equal(out$loq_values[out$lab_name == "LabB"], "1")
})

test_that("missing table flags lab-file rows only", {
  out <- lab_missing_limits(d, "P", "LabB")
  expect_equal(sort(out$dat_row), c(2L, 3L))
  expect_equal(out$missing[out$dat_row == 2], "reporting limit")
  expect_equal(out$missing[out$dat_row == 3], "unit")
})

test_that("empty result when nothing is missing", {
  expect_equal(nrow(lab_missing_limits(d[c(1, 4), ], "P", "LabB")), 0)
})
