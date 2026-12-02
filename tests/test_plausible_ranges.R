library(testthat)
library(dplyr)

source(here::here("functions/plausible_ranges.R"))

rng <- tibble::tribble(
  ~characteristic_name, ~result_unit, ~min_plausible, ~max_plausible, ~basis,
  "pH", "None", 0, 14, "physical",
  "Specific conductance", "uS/cm", 1, 60000, "judgment",
  "*", "ug/L", 0, NA, "default",
  "*", "cfu/100ml", 0, NA, "default"
) |> mutate(unit_key = tolower(result_unit))

dat <- tibble::tribble(
  ~characteristic_name, ~result_unit, ~result_value, ~result_detection_condition,
  "pH", "None", 15, NA,
  "pH", "None", 7, NA,
  "Specific conductance", "uS/cm", 0.05, NA,
  "Zinc", "ug/L", -1, NA,
  "Zinc", "ug/L", 5, NA,
  "Zinc", "ug/L", 0, "Not Detected",
  "Zinc", NA, NA, "Not Detected",
  "Fecal Coliform", "cfu/100mL", 3, NA,
  "Iron", "mg/L", -5, NA
)

test_that("specific, default and missing ranges are applied", {
  out <- apply_plausible_ranges(dat, rng)
  expect_equal(out$range_source,
               c("specific", "specific", "specific", "default", "default", "default", "none",
                 "default", "none"))
  expect_equal(out$outside,
               c(TRUE, FALSE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE))
})

test_that("units match case-insensitively", {
  out <- apply_plausible_ranges(dat, rng)
  expect_equal(out$range_source[out$characteristic_name == "Fecal Coliform"], "default")
})

test_that("non-detects with a missing unit or value are never outside", {
  out <- apply_plausible_ranges(dat, rng)
  expect_false(any(out$outside[out$result_detection_condition %in% "Not Detected"]))
})

test_that("character result values are coerced", {
  d <- dat |> mutate(result_value = as.character(result_value))
  expect_equal(apply_plausible_ranges(d, rng)$outside, apply_plausible_ranges(dat, rng)$outside)
})

test_that("the shipped ranges file reads and has numeric bounds", {
  r <- read_plausible_ranges(here::here("reference/plausible_ranges.csv"))
  expect_true(all(c("characteristic_name", "result_unit", "min_plausible", "max_plausible", "basis") %in% names(r)))
  expect_type(r$min_plausible, "double")
  expect_false(anyDuplicated(r[, c("characteristic_name", "unit_key")]) > 0)
})
