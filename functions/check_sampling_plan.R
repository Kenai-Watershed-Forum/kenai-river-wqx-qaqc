# Q2: deviations from the sampling plan that Q23 (missing results) and Q3 (QC samples) do not show:
# the dates samples were collected and the sites that were sampled. Informational only.

# Sampling event nearest to a collection date
season_of_date <- function(d, spring_date, summer_date) {
  d <- as.Date(d); spring_date <- as.Date(spring_date); summer_date <- as.Date(summer_date)
  ifelse(abs(as.numeric(d - spring_date)) <= abs(as.numeric(d - summer_date)), "spring", "summer")
}

# Primary results only (field QC samples are assessed in Q3)
primary_only <- function(dat) dat[is.na(dat$sample_condition), , drop = FALSE]

# Collection dates found in dat, by season, against the planned date
check_sampling_dates <- function(dat, spring_date, summer_date) {
  p <- primary_only(dat)
  p$season <- season_of_date(p$collect_date, spring_date, summer_date)
  planned_date <- c(spring = as.Date(spring_date), summer = as.Date(summer_date))
  p |>
    dplyr::summarise(sites = dplyr::n_distinct(monitoring_location_id), results = dplyr::n(),
                     .by = c(season, collect_date)) |>
    dplyr::mutate(
      planned_date = as.Date(unname(planned_date[season])),
      matches_plan = as.Date(collect_date) == planned_date
    ) |>
    dplyr::arrange(season, collect_date)
}

# Plan sites against the sites with a primary result in each season.
# sites: plan site list with monitoring_location_id and river_mile.
check_site_coverage <- function(dat, sites, spring_date, summer_date) {
  sites <- dplyr::transmute(sites, monitoring_location_id = as.character(monitoring_location_id), river_mile)
  p <- primary_only(dat)
  p$season <- season_of_date(p$collect_date, spring_date, summer_date)
  p$monitoring_location_id <- as.character(p$monitoring_location_id)
  sampled <- dplyr::distinct(p, season, monitoring_location_id)

  grid <- tidyr::expand_grid(season = c("spring", "summer"), sites) |>
    dplyr::left_join(dplyr::mutate(sampled, sampled = TRUE), by = c("season", "monitoring_location_id")) |>
    dplyr::mutate(sampled = dplyr::coalesce(sampled, FALSE))

  extra <- sampled |>
    dplyr::anti_join(sites, by = "monitoring_location_id") |>
    dplyr::mutate(river_mile = NA_real_)

  deviations <- dplyr::bind_rows(
    grid |> dplyr::filter(!sampled) |> dplyr::mutate(status = "planned, not sampled"),
    extra |> dplyr::mutate(status = "sampled, not on plan")
  ) |>
    dplyr::select(season, status, monitoring_location_id, river_mile) |>
    dplyr::arrange(season, status, river_mile)

  summary <- dplyr::bind_rows(
    grid |> dplyr::summarise(planned_sites = dplyr::n(), sampled_planned = sum(sampled), .by = season),
    tibble::tibble(season = character(), planned_sites = integer(), sampled_planned = integer())
  ) |>
    dplyr::mutate(
      not_sampled = planned_sites - sampled_planned,
      not_on_plan = unname(vapply(season, function(s) sum(extra$season == s), numeric(1)))
    ) |>
    dplyr::arrange(season)

  list(summary = summary, deviations = deviations)
}
