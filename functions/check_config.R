# check_config.R
#
# Pre-flight check of config.yml for a new project-year repo. Stops with one message
# listing every problem, so a fresh copy of the template fails with a clear error
# instead of an obscure ingest failure.
#
# Arguments
#   config    list read from config.yml
#   data_dir  folder holding the year's raw lab files (default data/<year>)
#
# Checks
#   1. year is a four-digit number
#   2. spring_date and summer_date parse as dates, fall in `year`, spring before summer
#   3. every lab file entry (sgs, fc, tss: spring and summer; ysi: both) has a non-blank
#      path to a file that exists under data_dir, and a non-blank sheet where a sheet is used
#   4. tss run_date parses as a date and run_time is non-blank (both required by ingest_tss)
#
#   Warnings (not errors): example_output is TRUE; prelim_report$github_repo is still the
#   template repository's name; sites$verified_date or wqx$domain_download_date is blank
#   or older than `max_reference_age_days` (default 180) relative to `today`.
#
# Returns TRUE invisibly when all checks pass.

template_repo_name <- "kenai-river-wqx-qaqc"

check_config <- function(config, data_dir = here::here("data", config$year),
                         today = Sys.Date(), max_reference_age_days = 180) {
  problems <- character()
  add <- function(...) problems <<- c(problems, paste0(...))
  blank <- function(x) is.null(x) || length(x) != 1 || is.na(x) || !nzchar(trimws(as.character(x)))
  as_date <- function(x) if (blank(x)) as.Date(NA) else suppressWarnings(as.Date(as.character(x), format = "%Y-%m-%d"))

  yr <- suppressWarnings(as.integer(config$year))
  if (blank(config$year) || is.na(yr) || yr < 1900 || yr > 2200) {
    add("year is blank or not a four-digit year")
    yr <- NA_integer_
  }

  dates <- list(spring_date = as_date(config$sampling$spring_date),
                summer_date = as_date(config$sampling$summer_date))
  for (nm in names(dates)) {
    d <- dates[[nm]]
    if (is.na(d)) {
      add("sampling$", nm, " is blank or not a YYYY-MM-DD date")
    } else if (!is.na(yr) && as.integer(format(d, "%Y")) != yr) {
      add("sampling$", nm, " (", d, ") is not in year ", yr)
    }
  }
  if (!anyNA(dates) && dates$spring_date >= dates$summer_date) {
    add("sampling$spring_date must be before summer_date")
  }

  entries <- list(sgs = c("spring", "summer"), fc = c("spring", "summer"),
                  tss = c("spring", "summer"), ysi = "both")
  needs_sheet <- c(sgs = TRUE, fc = FALSE, tss = TRUE, ysi = FALSE)
  for (lab in names(entries)) {
    for (s in entries[[lab]]) {
      spec <- config$files[[lab]][[s]]
      id <- paste0("files$", lab, "$", s)
      if (is.null(spec)) { add(id, " is missing"); next }
      if (blank(spec$path)) {
        add(id, "$path is blank")
      } else if (!file.exists(file.path(data_dir, spec$path))) {
        add(id, "$path not found in ", data_dir, ": ", spec$path)
      }
      if (needs_sheet[[lab]] && blank(spec$sheet)) add(id, "$sheet is blank")
      if (lab == "tss") {
        if (is.na(as_date(spec$run_date))) add(id, "$run_date is blank or not a YYYY-MM-DD date")
        if (blank(spec$run_time)) add(id, "$run_time is blank")
      }
    }
  }

  if (length(problems)) {
    stop("config.yml is not ready:\n  - ", paste(problems, collapse = "\n  - "), call. = FALSE)
  }

  # Template leftovers: warn only, the run can continue
  if (isTRUE(config$example_output)) {
    warning("config.yml: example_output is TRUE, so the report shows the demonstration-data notice. ",
            "Set it to FALSE for a real year.", call. = FALSE)
  }
  if (identical(trimws(as.character(config$prelim_report$github_repo)), template_repo_name)) {
    warning("config.yml: prelim_report$github_repo is still the template repository (", template_repo_name,
            "). Set it to this year's repository name.", call. = FALSE)
  }

  # Reference data dates: warn when blank, unreadable or older than max_reference_age_days
  ref_dates <- list(
    list(id = "sites$verified_date", value = config$sites$verified_date,
         todo = "Re-compare reference/baseline_sites.csv and reference/wqx_station_snapshot.csv with the WQP station list"),
    list(id = "wqx$domain_download_date", value = config$wqx$domain_download_date,
         todo = "Re-download the lists in reference/wqx_domains/ from EPA")
  )
  for (r in ref_dates) {
    d <- as_date(r$value)
    if (is.na(d)) {
      warning("config.yml: ", r$id, " is blank or not a YYYY-MM-DD date. ", r$todo,
              " and set the date.", call. = FALSE)
    } else if (as.numeric(today - d) > max_reference_age_days) {
      warning("config.yml: ", r$id, " (", d, ") is more than ", max_reference_age_days,
              " days old. ", r$todo, " and update the date.", call. = FALSE)
    }
  }
  invisible(TRUE)
}
