library(testthat)
library(dplyr)

source(here::here("functions/check_detection_limits.R"))

uom <- c("ug/l", "mg/l", "NTU", "cfu/100ml")
LOQ <- "Practical Quantitation Limit"; MDL <- "Method Detection Level"

# One valid lab row per call; override fields to build a problem
row <- function(id = "a1", value = 10, qual = "=", cond = NA_character_, loq = 5, mdl = 1,
                unit = "ug/L", lunit = unit, lab = "SGS", method = "200.8", ch = "Zinc",
                t1 = LOQ, date = "2000-01-01") {
  tibble(dat_row = as.integer(sub("[^0-9]", "", id)), activity_id = id, monitoring_location_id = "1",
         characteristic_name = ch, activity_start_date = date,
         result_value = value, result_unit = unit, result_qualifier = qual,
         result_detection_condition = cond,
         result_detection_limit_type_1 = t1, result_detection_limit_value_1 = loq,
         result_detection_limit_unit_1 = lunit,
         result_detection_limit_type_2 = if (is.na(mdl)) NA_character_ else MDL,
         result_detection_limit_value_2 = mdl,
         result_detection_limit_unit_2 = if (is.na(mdl)) NA_character_ else lunit,
         lab_name = lab, analytical_method = method)
}
run <- function(rows, project_labs = "SWWTP", in_situ = c("120.1")) {
  exp <- bind_rows(rows)
  assess_detection_limits(select(exp, -lab_name, -analytical_method),
                          select(exp, dat_row, lab_name, analytical_method),
                          in_situ, project_labs, LOQ, MDL, uom)
}

test_that("a clean set of rows gives no problems", {
  v <- run(list(row("a1"), row("a2", value = NA, qual = "U", cond = "Not Detected"),
                row("a3", value = 3, qual = "J", cond = "Present Below Quantification Limit")))
  expect_equal(nrow(v), 0)
})

test_that("a limit in the wrong unit is attributed to the external lab", {
  v <- run(list(row("a1", value = 0.2, loq = 50, lunit = "mg/L", unit = "mg/L", lab = "SGS")))
  expect_true("Detected result is at or above LOQ" %in% v$check)
    expect_match(v$source[v$check == "Detected result is at or above LOQ"], "External lab (SGS)", fixed = TRUE)
})

test_that("limits on project-entered labs are attributed to the project", {
  v <- run(list(row("a1", value = 0.2, loq = 50, lab = "SWWTP")))
    expect_match(v$source[v$check == "Detected result is at or above LOQ"], "Project (limits entered", fixed = TRUE)
})

test_that("limit unit differing from the result unit is flagged", {
  v <- run(list(row("a1", unit = "mg/L", lunit = "ug/L")))
  expect_true("Limit unit equals result unit" %in% v$check)
})

test_that("U and J pairing is checked", {
  v <- run(list(row("a1", value = NA, qual = "U", cond = NA_character_),
                row("a2", value = 3, qual = "=", cond = "Present Below Quantification Limit")))
  expect_true(all(c("U qualifier pairs with Not Detected",
                    "J qualifier pairs with Present Below Quantification Limit") %in% v$check))
})

test_that("a non-detect carrying a value is a pipeline problem", {
  v <- run(list(row("a1", value = 0, qual = "U", cond = "Not Detected")))
  expect_equal(v$source[v$check == "Non-detect has a blank value"], "Pipeline (format_wqx.R)")
})

test_that("J results outside the MDL to LOQ range are flagged", {
  v <- run(list(row("a1", value = 6, qual = "J", cond = "Present Below Quantification Limit"),
                row("a2", value = 0.5, qual = "J", cond = "Present Below Quantification Limit")))
  expect_equal(sum(v$check == "J result lies between MDL and LOQ"), 2)
})

test_that("missing LOQ is an error and missing MDL a warning", {
  v <- run(list(row("a1", loq = NA), row("a2", mdl = NA)))
  expect_equal(v$severity[v$check == "LOQ value and unit present"], "error")
  expect_equal(v$severity[v$check == "MDL present"], "warning")
})

test_that("limit type names and qualifier codes are checked against the WQX lists", {
  v <- run(list(row("a1", t1 = "Limit of Quantitation"), row("a2", qual = "not-a-code")))
  expect_true(all(c("Limit type in WQX list", "Qualifier in WQX list") %in% v$check))
})

test_that("meter rows are exempt from limit checks", {
  v <- run(list(row("a1", loq = NA, mdl = NA, t1 = NA_character_, lunit = NA_character_,
                    lab = "YSI ProQuatro", method = "120.1")))
  expect_equal(nrow(v), 0)
})

test_that("LOQs a hundredfold apart for one characteristic and date are flagged", {
  v <- run(list(row("a1", loq = 5, value = 100), row("a2", loq = 5, value = 100),
                row("a3", loq = 500, value = 1000)))
  expect_true("LOQ values on one scale" %in% v$check)
})

test_that("lab_nondetect_values counts values delivered for non-detects", {
  d <- tibble(lab_name = c("SGS", "SGS", "SWWTP"), resultflag = "U", result = c(0, 0, NA))
  r <- lab_nondetect_values(d)
  expect_equal(r$rows, 2)
})
