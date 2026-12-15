library(testthat)
source(here::here("functions", "check_config.R"))

make_fixture <- function() {
  dir <- tempfile("data_"); dir.create(dir)
  for (f in c("a.xlsx", "b.xlsx", "c.xls", "d.xls", "e.xlsx", "f.xls", "g.xlsx")) file.create(file.path(dir, f))
  config <- list(
    year = 2030,
    sites = list(verified_date = format(Sys.Date() - 10)),
    wqx = list(domain_download_date = format(Sys.Date() - 10)),
    sampling = list(spring_date = "2030-04-30", summer_date = "2030-07-23"),
    files = list(
      sgs = list(spring = list(path = "a.xlsx", sheet = "S"), summer = list(path = "b.xlsx", sheet = "S")),
      fc  = list(spring = list(path = "c.xls"), summer = list(path = "d.xls")),
      tss = list(spring = list(path = "e.xlsx", sheet = "S", run_date = "2030-05-01", run_time = "13:58"),
                 summer = list(path = "f.xls", sheet = "S", run_date = "2030-07-25", run_time = "14:00")),
      ysi = list(both = list(path = "g.xlsx"))
    )
  )
  list(config = config, dir = dir)
}

test_that("a complete config passes", {
  x <- make_fixture()
  expect_true(check_config(x$config, x$dir))
})

test_that("template leftovers warn but do not stop the run", {
  x <- make_fixture()
  x$config$example_output <- TRUE
  expect_warning(expect_true(check_config(x$config, x$dir)), "example_output is TRUE")
  x$config$example_output <- FALSE
  x$config$prelim_report <- list(github_repo = "kenai-river-wqx-qaqc")
  expect_warning(check_config(x$config, x$dir), "still the template repository")
  x$config$prelim_report$github_repo <- "kenai-river-wqx-2030"
  expect_no_warning(check_config(x$config, x$dir))
})

test_that("blank year, dates and paths are all reported at once", {
  x <- make_fixture()
  x$config$year <- NULL
  x$config$sampling$spring_date <- ""
  x$config$files$sgs$spring$path <- ""
  expect_error(check_config(x$config, x$dir), "year is blank.*spring_date is blank.*sgs\\$spring\\$path is blank")
})

test_that("a missing file, wrong-year date and blank TSS run time are errors", {
  x <- make_fixture()
  x$config$files$fc$summer$path <- "nope.xls"
  x$config$sampling$summer_date <- "2029-07-23"
  x$config$files$tss$spring$run_time <- NULL
  expect_error(check_config(x$config, x$dir), "not found")
  expect_error(check_config(x$config, x$dir), "not in year 2030")
  expect_error(check_config(x$config, x$dir), "run_time is blank")
})

test_that("a missing lab entry and reversed seasons are errors", {
  x <- make_fixture()
  x$config$files$ysi <- NULL
  x$config$sampling$spring_date <- "2030-08-01"
  expect_error(check_config(x$config, x$dir), "files\\$ysi\\$both is missing")
  expect_error(check_config(x$config, x$dir), "before summer_date")
})

test_that("the shipped blank config.yml fails until it is filled in", {
  blank_cfg <- yaml::read_yaml(here::here("config.yml"))
  expect_error(check_config(blank_cfg), "config.yml is not ready")
  expect_error(check_config(blank_cfg), "year is blank")
  expect_error(check_config(blank_cfg), "spring_date is blank")
  expect_error(check_config(blank_cfg), "files\\$sgs\\$spring\\$path is blank")
  expect_error(check_config(blank_cfg), "files\\$ysi\\$both\\$path is blank")
  expect_false(isTRUE(blank_cfg$example_output))
  gr <- blank_cfg$prelim_report$github_repo
  expect_true(is.null(gr) || !nzchar(gr))
})

test_that("the example_2025 config passes against its own data folder", {
  ex <- yaml::read_yaml(here::here("example_2025", "config.yml"))
  expect_warning(
    expect_true(check_config(ex, here::here("example_2025", "data", ex$year), today = as.Date("2026-12-15"))),
    "example_output is TRUE"
  )
})

test_that("blank or old reference dates warn but do not stop the run", {
  x <- make_fixture()
  x$config$sites$verified_date <- NULL
  expect_warning(expect_true(check_config(x$config, x$dir)), "sites\\$verified_date is blank")
  x <- make_fixture()
  x$config$wqx$domain_download_date <- format(Sys.Date() - 181)
  expect_warning(check_config(x$config, x$dir), "wqx\\$domain_download_date .* more than 180 days old")
  x$config$wqx$domain_download_date <- format(Sys.Date() - 180)
  expect_no_warning(check_config(x$config, x$dir))
  expect_warning(check_config(x$config, x$dir, today = Sys.Date() + 400), "more than 180 days old")
})
