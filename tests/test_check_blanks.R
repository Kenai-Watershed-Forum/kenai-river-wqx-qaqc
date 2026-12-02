library(testthat)
library(here)
source(here("functions", "check_blanks.R"))
source(here("functions", "finalize_qc_status.R"))

TB <- "Quality Control Sample-Trip Blank"
FB <- "Quality Control Sample-Field Blank"
PS <- "Field Msr/Obs"

mk <- function(type, loc, id, char = "Zinc", frac = "Total", value = 1, cond = NA,
               date = "2030-05-01") {
  data.frame(activity_type = type, activity_id = id, monitoring_location_id = loc,
             activity_start_date = as.Date(date), characteristic_name = char,
             result_sample_fraction = frac, result_value = value, result_unit = "ug/L",
             result_detection_condition = cond, result_detection_limit_value_1 = 0.5,
             result_detection_limit_unit_1 = "ug/L", stringsAsFactors = FALSE)
}

dat <- rbind(
  mk(PS, "S1", "S1-a", value = 3),
  mk(PS, "S2", "S2-a", value = 40),
  mk(PS, "S2", "S2-b", frac = "Dissolved", value = 2),
  mk(PS, "S3", "S3-a", date = "2030-07-01", value = 9),
  mk(FB, "S1", "S1-FB", value = 1, cond = "Present Below Quantification Limit"),
  mk(FB, "S1", "S1-FB2", char = "Copper", value = NA, cond = "Not Detected"),
  mk(TB, "T1", "T1-TB", char = "Benzene", value = NA, cond = "Not Detected")
)

test_that("only detections are listed, and related primaries match date, Characteristic, fraction", {
  p <- assess_blanks(dat, 5)
  expect_equal(unique(p$blank_activity_id), "S1-FB")
  expect_equal(sort(p$primary_activity_id), c("S1-a", "S2-a"))
  expect_true(all(p$needs_decision))
  expect_equal(p$ratio[p$primary_activity_id == "S1-a"], 3)
  expect_true(p$below_multiple[p$primary_activity_id == "S1-a"])
  expect_false(p$below_multiple[p$primary_activity_id == "S2-a"])
})

test_that("a related primary that is a non-detect is listed but needs no decision", {
  d <- rbind(dat, mk(PS, "S4", "S4-a", value = NA, cond = "Not Detected"))
  p <- assess_blanks(d, 5)
  nd <- p[p$primary_location %in% "S4", ]
  expect_equal(nrow(nd), 1)
  expect_false(nd$needs_decision)
  msg <- tryCatch(check_blank_decisions(p, NULL), error = function(e) conditionMessage(e))
  expect_match(msg, "S1, 05/01/2030, Zinc")
  expect_false(grepl("S4", msg))
})

test_that("a detection with no related primary needs no decision; no detections gives zero rows", {
  d <- rbind(dat, mk(FB, "S1", "S1-FB3", char = "Lead", value = 2))
  p <- assess_blanks(d, 5)
  lead <- p[p$characteristic_name == "Lead", ]
  expect_equal(nrow(lead), 1)
  expect_false(lead$needs_decision)
  expect_equal(nrow(assess_blanks(dat[dat$activity_id %in% c("S1-a", "T1-TB"), ], 5)), 0)
})

test_that("trip blank detections are matched to every site", {
  d <- rbind(dat, mk(TB, "T1", "T1-TB2", char = "Zinc", value = 1, cond = NA))
  p <- assess_blanks(d, 5)
  tb <- p[p$blank_type == "Trip blank", ]
  expect_equal(sort(tb$primary_location), c("S1", "S2"))
})

test_that("every related primary needs a decision; a blank location covers all sites", {
  p <- assess_blanks(dat, 5)
  dec <- function(loc, frac = "Total", flag = "N")
    data.frame(activity_start_date = as.Date("2030-05-01"), characteristic_name = "Zinc",
               monitoring_location_id = loc, result_sample_fraction = frac, flag = flag,
               stringsAsFactors = FALSE)
  expect_error(check_blank_decisions(p, NULL), "S1, 05/01/2030, Zinc")
  expect_error(check_blank_decisions(p, dec("S1")), "S2, 05/01/2030, Zinc")
  expect_silent(check_blank_decisions(p, rbind(dec("S1"), dec("S2", flag = "Y"))))
  expect_silent(check_blank_decisions(p, dec("")))
  expect_silent(check_blank_decisions(p, dec("", frac = "")))
  # A decision for the other fraction does not count
  expect_error(check_blank_decisions(p, dec("", frac = "Dissolved")), "Zinc")
})

test_that("a blank-location Y row rejects every site's result but not blank QC samples", {
  e <- rbind(
    mk(PS, "S1", "S1-a"), mk(PS, "S2", "S2-a"), mk(FB, "S1", "S1-FB"),
    mk(PS, "S2", "S2-b", frac = "Dissolved")
  )
  e$qc_status <- "Accepted"; e$qc_fail_reason <- NA_character_
  e$result_analytical_method_id <- "m"
  mf <- data.frame(activity_start_date = as.Date("2030-05-01"), characteristic_name = "Zinc",
                   monitoring_location_id = "", result_sample_fraction = "Total", flag = "Y",
                   notes = "blank detection", stringsAsFactors = FALSE)
  out <- finalize_qc_status(e, NULL, mf)
  expect_equal(out$qc_status, c("Rejected", "Rejected", "Accepted", "Accepted"))
})
