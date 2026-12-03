library(testthat)
library(dplyr)
source(here::here("functions", "check_lab_completeness.R"))

# Invented plan comparison: two analytes in two groups, two sites, one season
cmp <- tibble::tribble(
  ~season, ~sample_type, ~monitoring_location_id, ~analyte, ~sample_fraction, ~analyte_group, ~planned, ~received,
  "spring", "Primary", "1", "Alpha", NA,          "Group A", 1L, 1L,
  "spring", "Primary", "2", "Alpha", NA,          "Group A", 1L, 0L,
  "spring", "Primary", "1", "Beta",  "Dissolved", "Group B", 1L, 1L,
  "spring", "Primary", "2", "Beta",  "Dissolved", "Group B", 1L, 1L,
  "spring", "Primary", "1", "Gamma", NA,          "Group C", 1L, 0L,
  "spring", "Primary", "2", "Gamma", NA,          "Group C", 1L, 0L,
  "spring", "Primary", "1", "Delta", NA,          "Group C", 1L, 0L
)
d <- tibble::tribble(
  ~lab_name, ~analyte, ~result_sample_fraction, ~monitoring_location_id, ~sample, ~sample_condition,
  "Lab1", "Alpha", "Total",     "1", "RM 5-Site One", NA,
  "Lab2", "Beta",  "Dissolved", "1", "RM 5-Site One", NA,
  "Lab2", "Beta",  "Dissolved", "2", "RM 9-Site Two", "Field Duplicate",
  "Lab3", "Delta", "Total",     "2", "RM1.5&6.5 trip blank", NA
)

test_that("lab_completeness assigns labs and statuses", {
  out <- lab_completeness(cmp, d)
  expect_equal(out$status[out$source == "Lab1"], "partial")
  expect_equal(out$status[out$source == "Lab2"], "complete")
  # Gamma has no results; its lab comes from Delta in the same group
  expect_true(all(out$status[out$analyte_group == "Group C"] == "none received"))
  expect_false("(no lab identified)" %in% out$source)
})

test_that("lab_completeness falls back when no lab can be identified", {
  out <- lab_completeness(cmp, d[d$lab_name != "Lab3", ])
  expect_true("(no lab identified)" %in% out$source)
})

test_that("lab_partial_sites lists only partly reported site-events", {
  out <- lab_partial_sites(cmp, d)
  expect_equal(nrow(out), 0)
  cmp2 <- bind_rows(cmp, mutate(cmp[1, ], analyte = "Alpha2", received = 0L))
  out2 <- lab_partial_sites(cmp2, bind_rows(d, tibble::tibble(
    lab_name = "Lab1", analyte = "Alpha2", result_sample_fraction = "Total",
    monitoring_location_id = "2", sample = "x", sample_condition = NA_character_)))
  expect_equal(out2$monitoring_location_id, "1")
  expect_match(out2$missing_analytes, "Alpha2")
})

test_that("label_river_miles parses single and paired river miles", {
  expect_equal(label_river_miles("RM 1.5 -Kenai City Dock")[[1]], 1.5)
  expect_equal(label_river_miles("RM1.5&6.5 trip blank")[[1]], c(1.5, 6.5))
  expect_true(is.na(label_river_miles("10000002")[[1]]))
})

test_that("audit_site_labels flags a river mile that disagrees with the mapped site", {
  ref <- data.frame(MonitoringLocationIdentifier = c("KENAI_WQX-1", "KENAI_WQX-2"),
                    location_name = c("One", "Two"), river_mile = c("5", "9"))
  out <- audit_site_labels(d, ref)
  expect_equal(nrow(out), 4)
  expect_true(out$label_rm_agrees[out$sample == "RM 9-Site Two"])
  # Label names RM 5 but is mapped to site 2 (river mile 9)
  d_bad <- d
  d_bad$monitoring_location_id[1] <- "2"
  out_bad <- audit_site_labels(d_bad, ref)
  expect_false(out_bad$label_rm_agrees[out_bad$sample == "RM 5-Site One" &
                                         out_bad$monitoring_location_id == "2"])
  # Paired label naming neither river mile of the mapped site
  expect_false(out$label_rm_agrees[out$sample == "RM1.5&6.5 trip blank"])
  # Label with no river mile
  d_id <- mutate(d[1, ], sample = "1")
  expect_true(is.na(audit_site_labels(d_id, ref)$label_rm_agrees))
  expect_equal(out$mapped_site_name[out$sample == "RM 9-Site Two"], "Two")
})

test_that("field instruments are labelled apart from laboratories", {
  d2 <- bind_rows(d, tibble::tibble(lab_name = "Meter1", analyte = "Epsilon", result_sample_fraction = "Total",
    monitoring_location_id = "1", sample = "RM 5-Site One", sample_condition = NA_character_, epa_analysis_id = "M-1"),
    mutate(d[1, ], epa_analysis_id = "L-1"))
  cmp2 <- bind_rows(cmp, tibble::tibble(season = "spring", sample_type = "Primary", monitoring_location_id = "1",
    analyte = "Epsilon", sample_fraction = NA_character_, analyte_group = "Field", planned = 1L, received = 1L))
  out <- lab_completeness(cmp2, d2, in_situ_methods = "M-1")
  expect_equal(unique(out$source_type[out$source == "Meter1"]), "Field instrument")
  expect_equal(unique(out$source_type[out$source == "Lab1"]), "Laboratory")
  expect_equal(names(out)[1:2], c("source_type", "source"))
  aud <- audit_site_labels(d2, data.frame(MonitoringLocationIdentifier = "KENAI_WQX-1", location_name = "One", river_mile = "5"), "M-1")
  expect_equal(unique(aud$source_type[aud$source == "Meter1"]), "Field instrument")
})
