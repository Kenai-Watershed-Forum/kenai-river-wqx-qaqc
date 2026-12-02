library(testthat)
library(here)
source(here("functions", "ingest_ysi.R"))

make_ysi <- function(dir, value, corrected = NULL, parameter = "Specific Conductivity") {
  df <- data.frame(
    `Site Arrival Date` = as.Date("2030-05-01"), `Site Depart Date` = as.Date("2030-05-01"),
    `Site Name` = "Alpha", `Meter Model` = "M", `Collection Time (HH:MM)` = 10 / 24,
    `Replicate Observation` = c(1, 2), Parameter = parameter, Value = value,
    Unit = "uS/cm", check.names = FALSE
  )
  if (!is.null(corrected)) df[["Corrected Value"]] <- corrected
  writexl::write_xlsx(df, file.path(dir, "ysi.xlsx"))
}

test_config <- function() list(
  sampling = list(spring_date = "2030-05-01", summer_date = "2030-07-01"),
  files = list(ysi = list(both = list(path = "ysi.xlsx"))),
  ysi = list(ph_min = 0, ph_max = 14, do_max = 20)
)

site_lookup <- function(dir) {
  p <- file.path(dir, "sites.csv")
  ref <- utils::read.csv(here("reference/ysi_site_names.csv"), colClasses = "character")
  utils::write.csv(transform(ref[1, ], ysi_site_name = "Alpha"), p, row.names = FALSE)
  p
}

skip_if_not_installed("writexl")

test_that("Corrected Value replaces Value, and the column is optional", {
  d <- withr::local_tempdir()
  sites <- site_lookup(d)

  make_ysi(d, c(0.04, 0.06), corrected = c(40, NA))
  res <- ingest_ysi(test_config(), data_dir = d, site_names_path = sites)
  expect_equal(res$dat$result, mean(c(40, 0.06)))
  expect_equal(nrow(res$corrected), 1)
  expect_equal(res$corrected$value_corrected, 40)
  expect_equal(res$corrected$excel_row, 2)

  make_ysi(d, c(40, 60))
  res <- ingest_ysi(test_config(), data_dir = d, site_names_path = sites)
  expect_equal(res$dat$result, 50)
  expect_equal(nrow(res$corrected), 0)
})

test_that("non-numeric Corrected Value and plain Conductivity stop", {
  d <- withr::local_tempdir()
  sites <- site_lookup(d)
  make_ysi(d, c(40, 60), corrected = c("O.5", NA))
  expect_error(ingest_ysi(test_config(), data_dir = d, site_names_path = sites), "Corrected Value")
  make_ysi(d, c(40, 60), parameter = "Conductivity")
  expect_error(ingest_ysi(test_config(), data_dir = d, site_names_path = sites),
               "different measurements")
})
