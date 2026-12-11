# Structure checks for reference/wqx_station_snapshot.csv (the committed station list that
# generate_cdx_export.R writes to station.csv). Run: testthat::test_file(here::here("tests/test_station_snapshot.R"))
library(testthat)

snap <- read.csv(here::here("reference/wqx_station_snapshot.csv"), colClasses = "character")
sites <- read.csv(here::here("reference/baseline_sites.csv"), colClasses = "character")

test_that("snapshot has the columns the import configuration needs, with no blanks", {
  need <- c("MonitoringLocationIdentifier", "MonitoringLocationName", "MonitoringLocationTypeName",
            "MonitoringLocationDescriptionText", "HUCEightDigitCode", "LatitudeMeasure",
            "LongitudeMeasure", "HorizontalCollectionMethodName",
            "HorizontalCoordinateReferenceSystemDatumName", "StateCode", "CountyCode")
  expect_setequal(names(snap), need)
  expect_false(anyNA(snap))
  expect_false(any(snap == ""))
})

test_that("snapshot IDs are bare and match the baseline sites exactly", {
  expect_false(any(startsWith(snap$MonitoringLocationIdentifier, "KENAI_WQX")))
  expect_setequal(snap$MonitoringLocationIdentifier, sub("^KENAI_WQX-", "", sites$MonitoringLocationIdentifier))
  expect_false(anyDuplicated(snap$MonitoringLocationIdentifier) > 0)
})
