library(testthat)
library(dplyr)

source(here::here("functions/unit_scale.R"))

mk <- function(vals, name = "Specific conductance", date = "2000-01-01", cond = NA_character_) {
  tibble::tibble(characteristic_name = name, result_unit = "uS/cm",
                 result_value = vals, result_detection_condition = cond,
                 activity_start_date = date, monitoring_location_id = "1",
                 activity_id = paste0("a", seq_along(vals)))
}

test_that("mixed-scale values give a gap of about three decades", {
  g <- unit_scale_gaps(mk(c(0.05, 0.08, 0.1, 80, 90, 150)))
  expect_equal(g$gap, log10(80 / 0.1))
  expect_equal(c(g$lo, g$hi), c(0.1, 80))
})

test_that("flag_unit_scale applies the threshold and acknowledgments", {
  g <- unit_scale_gaps(bind_rows(mk(c(0.05, 80, 90)),
                                 mk(c(60, 90, 120), name = "Turbidity")))
  none <- read_unit_scale_reviewed(tempfile())
  f <- flag_unit_scale(g, 2, none)
  expect_equal(f$characteristic_name[f$flagged], "Specific conductance")

  rev <- tibble::tibble(characteristic_name = "Specific conductance",
                        collect_date = as.Date("2000-01-01"), reason = "tidal site")
  f2 <- flag_unit_scale(g, 2, rev)
  expect_false(any(f2$flagged))
  expect_equal(f2$reviewed_reason[f2$characteristic_name == "Specific conductance"], "tidal site")
})

test_that("groups are separated by event and non-detects, blanks and zeros are ignored", {
  d <- bind_rows(mk(c(60, 80, 100), date = "2000-01-01"),
                 mk(c(0.06, 0.08), date = "2000-06-01"),
                 mk(c(0, NA, 1e-6), cond = c(NA, NA, "Not Detected"), date = "2000-01-01"))
  g <- unit_scale_gaps(d)
  expect_equal(nrow(g), 2)
  expect_true(all(g$gap < 1))
})

test_that("a single value has no gap", {
  expect_equal(unit_scale_gaps(mk(5))$gap, 0)
})

test_that("unit_scale_values labels the sides of the gap", {
  d <- mk(c(0.05, 0.08, 80, 90))
  g <- unit_scale_gaps(d)
  v <- unit_scale_values(d, g)
  expect_equal(v$side, c("below gap", "below gap", "above gap", "above gap"))
})

test_that("bad threshold or reviewed file stops", {
  g <- unit_scale_gaps(mk(c(1, 2)))
  expect_error(flag_unit_scale(g, NA), "positive number")
  f <- tempfile(fileext = ".csv")
  writeLines("characteristic_name,collect_date,reason\nTurbidity,2000-01-01,", f)
  expect_error(read_unit_scale_reviewed(f), "needs a reason")
})
