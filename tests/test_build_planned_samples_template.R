library(testthat)
source(here::here("functions", "build_planned_samples_template.R"))

# Sites come from the shipped reference table, so the test follows its contents
sites <- read.csv(here::here("reference/baseline_sites.csv"), check.names = FALSE, stringsAsFactors = FALSE)
sites$id <- sub("^KENAI_WQX-", "", sites$MonitoringLocationIdentifier)
sites$rm <- as.numeric(sites$river_mile)
sites <- sites[order(sites$rm), ]
pick <- sites[seq_len(4), ]

build <- function(trip_yaml, out = tempfile(fileext = ".xlsx"), overwrite = FALSE) {
  cfg <- tempfile(fileext = ".yml")
  writeLines(trip_yaml, cfg)
  build_planned_samples_template(groups_path = tempfile(fileext = ".csv"), out_path = out,
                                 config_path = cfg, overwrite = overwrite)
}
trip_rows <- function(res) res$qc_samples[res$qc_samples$sample_type == "Trip Blank", ]
btex_add_rm <- function(res) res$analyte_rules$add_rm[res$analyte_rules$analyte == "Benzene"]

test_that("trip blank rows and BTEX sites are pre-filled from config", {
  yaml <- c("sgs:", "  trip_blank_sites:",
            sprintf('    "cooler A": [%s, %s]', pick$id[2], pick$id[1]),
            sprintf('    "cooler B": [%s, %s]', pick$id[3], pick$id[4]))
  res <- build(yaml)
  tb <- trip_rows(res)
  expect_equal(nrow(tb), 2)
  expect_true(all(tb$season == "summer"))
  # Miles sorted within a cooler, joined with semicolons, no trailing zeros
  expect_equal(tb$river_mile, c(paste(pick$rm[1:2], collapse = ";"), paste(pick$rm[3:4], collapse = ";")))
  expect_equal(btex_add_rm(res), paste(pick$rm[c(1, 2, 3, 4)], collapse = ";"))
  expect_true(all(is.na(tb$confirm)))
})

test_that("an empty trip_blank_sites falls back to two blank rows and the default sites", {
  res <- build(c("sgs:", "  trip_blank_sites: ~"))
  tb <- trip_rows(res)
  expect_equal(nrow(tb), 2)
  expect_true(all(is.na(tb$river_mile)))
  expect_equal(btex_add_rm(res), "1.5;6.5;40;43")
})

test_that("a site ID missing from baseline_sites.csv stops the build", {
  expect_error(build(c("sgs:", "  trip_blank_sites:", '    "cooler A": [99999999]')),
               "not in baseline_sites.csv")
})

test_that("an existing workbook is not overwritten unless asked", {
  out <- tempfile(fileext = ".xlsx")
  yaml <- c("sgs:", "  trip_blank_sites: ~")
  build(yaml, out)
  expect_error(build(yaml, out), "overwrite = TRUE")
  expect_no_error(build(yaml, out, overwrite = TRUE))
})
