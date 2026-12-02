library(testthat)
library(here)
source(here("functions", "check_sampling_plan.R"))

SPRING <- "2030-05-01"; SUMMER <- "2030-07-10"

sites <- data.frame(monitoring_location_id = c("S1", "S2", "S3"), river_mile = c(1, 2, 3),
                    stringsAsFactors = FALSE)

mk <- function(site, date, cond = NA) {
  data.frame(monitoring_location_id = site, collect_date = as.Date(date),
             sample_condition = cond, stringsAsFactors = FALSE)
}

dat <- rbind(
  mk("S1", SPRING), mk("S1", SPRING), mk("S2", SPRING),
  mk("S3", "2030-05-02"),
  mk("S1", SUMMER), mk("S2", SUMMER),
  mk("S9", SUMMER),
  mk("S3", SUMMER, "Field Duplicate")
)

test_that("season_of_date picks the nearest event", {
  expect_equal(season_of_date(c("2030-05-20", "2030-06-30"), SPRING, SUMMER), c("spring", "summer"))
})

test_that("check_sampling_dates counts sites per date and flags dates off the plan", {
  out <- check_sampling_dates(dat, SPRING, SUMMER)
  sp <- out[out$season == "spring", ]
  expect_equal(sp$sites, c(2, 1))
  expect_equal(sp$matches_plan, c(TRUE, FALSE))
  expect_equal(out$planned_date[out$season == "summer"][1], as.Date(SUMMER))
  # Field QC rows never count as a sampling date
  expect_equal(sum(out$results[out$season == "summer"]), 3)
})

test_that("check_site_coverage lists planned-not-sampled and sampled-not-planned sites", {
  out <- check_site_coverage(dat, sites, SPRING, SUMMER)
  dv <- out$deviations
  expect_equal(dv$monitoring_location_id[dv$status == "planned, not sampled" & dv$season == "summer"], "S3")
  expect_equal(dv$monitoring_location_id[dv$status == "sampled, not on plan"], "S9")
  expect_equal(nrow(dv[dv$season == "spring", ]), 0)
  s <- out$summary
  expect_equal(s$planned_sites, c(3, 3))
  expect_equal(s$not_sampled, c(0, 1))
  expect_equal(s$not_on_plan, c(0, 1))
})

test_that("a clean year gives empty deviations", {
  clean <- rbind(mk(c("S1", "S2", "S3"), SPRING), mk(c("S1", "S2", "S3"), SUMMER))
  out <- check_site_coverage(clean, sites, SPRING, SUMMER)
  expect_equal(nrow(out$deviations), 0)
  expect_true(all(check_sampling_dates(clean, SPRING, SUMMER)$matches_plan))
})
