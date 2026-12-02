library(testthat)
library(here)
source(here("functions", "check_methods.R"))

ref <- data.frame(
  analyte = c("Lead", "Phos", "Benzene", "Calcium"),
  sample_fraction = c("Dissolved", NA, NA, "Unfiltered"),
  qapp_method = c("EPA 200.8", "SM 4500-P-B,E", "EPA 602 or EPA 624", "EPA 200.7"),
  accepted_methods = c("EPA 200.8|200.8", "SM 4500-P-B,E|4500-P-B,E", "EPA 602|EPA 624", "EPA 200.7|200.7"),
  stringsAsFactors = FALSE
)

mk <- function(analyte, frac, method, raw = method, lab = "LabA") {
  data.frame(analyte = analyte, result_sample_fraction = frac, analytical_method = method,
             analytical_method_raw = raw, lab_name = lab, stringsAsFactors = FALSE)
}

test_that("normalize_method ignores case and punctuation", {
  expect_equal(normalize_method("sm 4500-p-b,e"), normalize_method("SM4500P-B,E"))
  expect_false(normalize_method("200.7") == normalize_method("200.8"))
})

test_that("check_methods labels match, difference and unlisted parameters", {
  dat <- rbind(
    mk("Lead", "Dissolved", "200.8", raw = "EP200.8"),
    mk("Lead", "Dissolved", "200.8", raw = "EP200.8"),
    mk("Phos", "Total", "sm 4500p-b,e"),
    mk("Benzene", "Volatile", "SW8260D"),
    mk("Calcium", "Unfiltered", "200.8"),
    mk("Mercury", "Dissolved", "245.1")
  )
  out <- check_methods(dat, ref)
  st <- setNames(out$status, paste(out$analyte, out$analytical_method))
  expect_equal(unname(st["Lead 200.8"]), "matches QAPP")
  expect_equal(unname(st["Phos sm 4500p-b,e"]), "matches QAPP")
  expect_equal(unname(st["Benzene SW8260D"]), "differs from QAPP")
  expect_equal(unname(st["Calcium 200.8"]), "differs from QAPP")
  expect_equal(unname(st["Mercury 245.1"]), "not in QAPP table")
  expect_equal(out$results[out$analyte == "Lead"], 2)
  # Differences sort first
  expect_equal(out$status[1], "differs from QAPP")
  expect_equal(out$qapp_method[out$analyte == "Benzene"], "EPA 602 or EPA 624")
  expect_true(is.na(out$qapp_method[out$analyte == "Mercury"]))
})

test_that("a reference fraction restricts the match; a blank fraction matches any", {
  dat <- rbind(mk("Lead", "Unfiltered", "200.8"), mk("Phos", "Whatever", "4500-P-B,E"))
  out <- check_methods(dat, ref)
  expect_equal(out$status[out$analyte == "Lead"], "not in QAPP table")
  expect_equal(out$status[out$analyte == "Phos"], "matches QAPP")
})

test_that("qapp_without_results lists reference parameters absent from dat", {
  dat <- rbind(mk("Lead", "Dissolved", "200.8"), mk("Calcium", "Dissolved", "200.7"))
  out <- qapp_without_results(dat, ref)
  expect_setequal(out$analyte, c("Phos", "Benzene", "Calcium"))
})

test_that("read_qapp_methods reads the shipped table with its required columns", {
  shipped <- read_qapp_methods()
  expect_true(all(c("analyte", "sample_fraction", "qapp_method", "accepted_methods") %in% names(shipped)))
  expect_false(anyNA(shipped$accepted_methods))
  expect_false(anyNA(shipped$analyte))
})
