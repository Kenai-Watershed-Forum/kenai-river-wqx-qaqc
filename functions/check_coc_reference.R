# Tables for QA/QC Q6: what the laboratory reports say, to compare by eye against the
# scanned chain of custody (CoC). Built only from `dat`; nothing here reads the CoC.
# In-situ meter results (methods in `in_situ_methods`) are left out: they have no CoC.

coc_drop_in_situ <- function(dat, in_situ_methods = character()) {
  if ("epa_analysis_id" %in% names(dat)) {
    dat <- dat[!(dat$epa_analysis_id %in% in_situ_methods), , drop = FALSE]
  }
  dat
}

# One row per laboratory, collection date and method as the lab wrote it
coc_methods_table <- function(dat, in_situ_methods = character()) {
  coc_drop_in_situ(dat, in_situ_methods) |>
    dplyr::group_by(lab_name, collect_date, analytical_method_raw, analytical_method) |>
    dplyr::summarise(
      n_samples = dplyr::n_distinct(lab_sample),
      analytes = paste(sort(unique(analyte)), collapse = "; "),
      .groups = "drop"
    ) |>
    dplyr::arrange(lab_name, collect_date, analytical_method_raw)
}

# One row per laboratory sample (blanks and duplicates included)
coc_samples_table <- function(dat, in_situ_methods = character()) {
  coc_drop_in_situ(dat, in_situ_methods) |>
    dplyr::group_by(lab_name, lab_sample, sample, monitoring_location_id,
                    sample_type, collect_date, collect_time, rec_date) |>
    dplyr::summarise(
      n_analytes = dplyr::n_distinct(analyte),
      analytes = paste(sort(unique(analyte)), collapse = "; "),
      .groups = "drop"
    ) |>
    dplyr::arrange(lab_name, collect_date, collect_time, sample, lab_sample)
}

# Q7: sample counts per laboratory, collection date and sample type, plus a Total row per
# laboratory and date. A sample is a distinct lab sample ID; `n_site_labels` counts distinct
# site labels as the lab wrote them, for CoCs that count per site visit instead of per bottle.
coc_counts_table <- function(dat, in_situ_methods = character()) {
  d <- coc_drop_in_situ(dat, in_situ_methods)
  count_by <- function(df, ...) {
    df |>
      dplyr::group_by(lab_name, collect_date, ...) |>
      dplyr::summarise(
        n_lab_samples = dplyr::n_distinct(lab_sample),
        n_site_labels = dplyr::n_distinct(sample),
        .groups = "drop"
      )
  }
  by_type <- count_by(d, sample_type)
  totals <- count_by(d) |> dplyr::mutate(sample_type = "Total")
  dplyr::bind_rows(by_type, totals) |>
    dplyr::mutate(is_total = sample_type == "Total") |>
    dplyr::arrange(lab_name, collect_date, is_total, sample_type) |>
    dplyr::select(-is_total)
}
