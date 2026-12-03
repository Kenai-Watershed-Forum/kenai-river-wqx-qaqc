# Q4: do the laboratory reports provide results for all sites and parameters?
# Informational only. Missing results by analyte are listed in Q23; this file adds the
# per-source view and an audit of how lab sample labels were mapped to sites.
#
# `lab_name` in dat holds the laboratory for lab results and the instrument (meter model) for
# field-meter results. The output tables rename it `source` and add `source_type`
# ("Laboratory" or "Field instrument"); a method listed in in_situ_methods marks a field
# instrument (reference/wqx_templates/in_situ_methods.csv, column analytical_method).

# Laboratory or field instrument, from the methods each lab_name reported
source_type_of <- function(source, dat, in_situ_methods = character()) {
  instruments <- if ("epa_analysis_id" %in% names(dat)) {
    unique(dat$lab_name[dat$epa_analysis_id %in% in_situ_methods])
  } else character()
  vapply(source, function(s) {
    parts <- strsplit(s, " + ", fixed = TRUE)[[1]]
    if (identical(s, "(no lab identified)")) "Not identified"
    else if (all(parts %in% instruments)) "Field instrument"
    else if (any(parts %in% instruments)) "Mixed"
    else "Laboratory"
  }, "", USE.NAMES = FALSE)
}

label_source <- function(df, dat, in_situ_methods) {
  df |>
    dplyr::mutate(source_type = source_type_of(lab_name, dat, in_situ_methods)) |>
    dplyr::rename(source = lab_name) |>
    dplyr::relocate(source_type, source)
}

# Laboratory that reports each planned analyte: the lab of the analyte's results, or
# failing that the lab of other results in the same analyte group
lab_by_analyte <- function(planned_cmp, dat) {
  # Same rule as compare_planned_to_dat(): fraction only separates analytes the plan splits
  frac_analytes <- unique(planned_cmp$analyte[!is.na(planned_cmp$sample_fraction)])
  by_analyte <- dat |>
    dplyr::mutate(frac_key = dplyr::if_else(analyte %in% frac_analytes,
                                            dplyr::coalesce(result_sample_fraction, ""), "")) |>
    dplyr::summarise(lab_name = paste(sort(unique(lab_name)), collapse = " + "),
                     .by = c(analyte, frac_key))
  out <- planned_cmp |>
    dplyr::mutate(frac_key = dplyr::coalesce(sample_fraction, "")) |>
    dplyr::left_join(by_analyte, by = c("analyte", "frac_key")) |>
    dplyr::select(-frac_key)
  by_group <- out |>
    dplyr::filter(!is.na(lab_name), !is.na(analyte_group)) |>
    dplyr::summarise(group_lab = paste(sort(unique(lab_name)), collapse = " + "),
                     .by = analyte_group)
  out |>
    dplyr::left_join(by_group, by = "analyte_group") |>
    dplyr::mutate(lab_name = dplyr::coalesce(lab_name, group_lab, "(no lab identified)")) |>
    dplyr::select(-group_lab)
}

# Planned and received results per source (laboratory or field instrument), season, analyte group and sample type
lab_completeness <- function(planned_cmp, dat, in_situ_methods = character()) {
  lab_by_analyte(planned_cmp, dat) |>
    dplyr::filter(planned > 0) |>
    dplyr::summarise(planned = sum(planned), received = sum(pmin(received, planned)),
                     .by = c(lab_name, season, analyte_group, sample_type)) |>
    dplyr::mutate(
      pct_received = round(100 * received / planned, 1),
      status = dplyr::case_when(received >= planned ~ "complete",
                                received == 0       ~ "none received",
                                TRUE                ~ "partial")
    ) |>
    dplyr::arrange(lab_name, season, analyte_group, sample_type) |>
    label_source(dat, in_situ_methods)
}

# Site-events where a laboratory reported some planned analytes but not all of them
lab_partial_sites <- function(planned_cmp, dat, in_situ_methods = character()) {
  lab_by_analyte(planned_cmp, dat) |>
    dplyr::filter(planned > 0) |>
    dplyr::summarise(
      planned = sum(planned), received = sum(pmin(received, planned)),
      missing_analytes = paste(sort(unique(paste0(analyte,
        ifelse(is.na(sample_fraction), "", paste0(" (", sample_fraction, ")")))[received < planned])),
        collapse = "; "),
      .by = c(lab_name, season, monitoring_location_id, sample_type)
    ) |>
    dplyr::filter(received > 0, received < planned) |>
    dplyr::arrange(lab_name, season, monitoring_location_id, sample_type) |>
    label_source(dat, in_situ_methods)
}

# River miles named in a lab sample label ("RM 1.5-..." or "RM1.5&6.5 ..."); NA when none
label_river_miles <- function(label) {
  m <- regmatches(label, regexec("^RM\\s*([0-9]+\\.?[0-9]*(?:\\s*&\\s*[0-9]+\\.?[0-9]*)*)", label))
  lapply(m, function(x) {
    if (length(x) < 2) return(NA_real_)
    as.numeric(strsplit(gsub("\\s", "", x[2]), "&", fixed = TRUE)[[1]])
  })
}

# One row per laboratory sample label and the site it was mapped to.
# sites_ref: baseline site table (reference/baseline_sites.csv) with
# MonitoringLocationIdentifier, location_name and river_mile.
# label_rm_agrees compares a river mile in the label with the mapped site's river mile;
# NA when the label names no river mile.
audit_site_labels <- function(dat, sites_ref, in_situ_methods = character()) {
  ids  <- sub("^KENAI_WQX-", "", sites_ref$MonitoringLocationIdentifier)
  idx  <- match(dat$monitoring_location_id, ids)
  dat$mapped_site_name <- sites_ref$location_name[idx]
  dat$mapped_rm <- suppressWarnings(as.numeric(sites_ref$river_mile[idx]))
  dat |>
    dplyr::summarise(results = dplyr::n(),
                     sample_conditions = paste(sort(unique(stats::na.omit(sample_condition))),
                                               collapse = "; "),
                     .by = c(lab_name, sample, monitoring_location_id, mapped_site_name, mapped_rm)) |>
    dplyr::mutate(
      label_rm_agrees = purrr::map2_lgl(label_river_miles(sample), mapped_rm, function(l, m) {
        if (all(is.na(l)) || is.na(m)) NA else any(abs(l - m) < 1e-6)
      })
    ) |>
    dplyr::select(-mapped_rm) |>
    dplyr::arrange(lab_name, monitoring_location_id, sample) |>
    label_source(dat, in_situ_methods)
}
