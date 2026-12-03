# Tables for QA/QC Q8: does each delivered laboratory file carry reporting limits and units?
# Built only from `dat`. In-situ meter results (methods in `in_situ_methods`) are left out.
# Labs in `project_limit_labs` (config.yml qc: project_entered_limit_labs) do not deliver
# limits; the project enters them, so they are labelled "Project-entered" and not flagged.

lab_limit_summary <- function(dat, in_situ_methods = character(), project_limit_labs = character()) {
  if ("epa_analysis_id" %in% names(dat)) {
    dat <- dat[!(dat$epa_analysis_id %in% in_situ_methods), , drop = FALSE]
  }
  pct <- function(n, total) round(100 * n / total, 1)
  vals <- function(x) paste(sort(unique(x[!is.na(x)])), collapse = "; ")
  dat |>
    dplyr::group_by(lab_name, analytical_method) |>
    dplyr::summarise(
      n_results = dplyr::n(),
      pct_with_loq = pct(sum(!is.na(loq)), dplyr::n()),
      pct_with_lod = pct(sum(!is.na(lod)), dplyr::n()),
      pct_with_dl = pct(sum(!is.na(dl)), dplyr::n()),
      pct_with_units = pct(sum(!is.na(units) & nzchar(units)), dplyr::n()),
      loq_values = vals(loq),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      limit_source = ifelse(lab_name %in% project_limit_labs, "Project-entered", "Laboratory file"),
      .after = analytical_method
    ) |>
    dplyr::arrange(lab_name, analytical_method)
}

# Results from laboratory-file sources with no reporting limit (loq) or no unit
lab_missing_limits <- function(dat, in_situ_methods = character(), project_limit_labs = character()) {
  if ("epa_analysis_id" %in% names(dat)) {
    dat <- dat[!(dat$epa_analysis_id %in% in_situ_methods), , drop = FALSE]
  }
  dat |>
    dplyr::filter(!(lab_name %in% project_limit_labs)) |>
    dplyr::mutate(
      missing = dplyr::case_when(
        is.na(loq) & (is.na(units) | !nzchar(units)) ~ "reporting limit and unit",
        is.na(loq) ~ "reporting limit",
        is.na(units) | !nzchar(units) ~ "unit"
      )
    ) |>
    dplyr::filter(!is.na(missing)) |>
    dplyr::select(dat_row, lab_name, analytical_method, analyte, sample, collect_date, missing) |>
    dplyr::arrange(lab_name, collect_date, sample, analyte)
}
