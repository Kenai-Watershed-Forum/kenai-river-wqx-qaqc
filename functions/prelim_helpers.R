# Helpers for prelim_report.qmd. Nothing here is year-specific.

# Flextable with the report's standard look
fmt_table <- function(df, col_widths = NULL, fontsize = 9) {
  ft <- flextable::flextable(df) |>
    flextable::theme_vanilla() |>
    flextable::border_outer(border = officer::fp_border(color = "black", width = 1.5)) |>
    flextable::border_inner_h(border = officer::fp_border(color = "black", width = 0.5)) |>
    flextable::border_inner_v(border = officer::fp_border(color = "black", width = 0.5)) |>
    flextable::bold(part = "header") |>
    flextable::fontsize(size = fontsize, part = "all") |>
    flextable::padding(padding = 3, part = "all") |>
    flextable::align(align = "left", part = "all")
  if (!is.null(col_widths)) {
    ft <- flextable::width(ft, j = seq_along(col_widths), width = col_widths)
  } else {
    ft <- flextable::autofit(ft)
  }
  # Keep rows together so tables do not split across pages in docx
  if (nrow(df) > 1) {
    ft <- flextable::keep_with_next(ft, i = seq_len(nrow(df) - 1), value = TRUE)
  }
  ft
}

# One centered OpenXML paragraph (docx cover page). `size` is in half-points.
docx_par <- function(text = "", size = 22, bold = FALSE, italic = FALSE,
                     color = NULL, before = 0, after = 0) {
  esc <- function(x) {
    x <- gsub("&", "&amp;", x, fixed = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    gsub(">", "&gt;", x, fixed = TRUE)
  }
  run <- if (nzchar(text)) {
    paste0(
      "<w:r><w:rPr>", if (bold) "<w:b/>", if (italic) "<w:i/>",
      "<w:sz w:val=\"", size, "\"/><w:szCs w:val=\"", size, "\"/>",
      if (!is.null(color)) paste0("<w:color w:val=\"", color, "\"/>"),
      "</w:rPr><w:t xml:space=\"preserve\">", esc(text), "</w:t></w:r>"
    )
  } else ""
  paste0(
    "<w:p><w:pPr><w:jc w:val=\"center\"/><w:spacing w:before=\"", before,
    "\" w:after=\"", after, "\"/></w:pPr>", run, "</w:p>"
  )
}

# Wrap OpenXML in a raw block for `output: asis` chunks
docx_raw <- function(...) {
  cat("```{=openxml}\n", paste(c(...), collapse = "\n"), "\n```\n", sep = "")
}

# Season of each date: the configured sampling date it is closest to
assign_season <- function(dates, spring_date, summer_date) {
  dates <- as.Date(dates)
  d_spring <- abs(as.numeric(dates - as.Date(spring_date)))
  d_summer <- abs(as.numeric(dates - as.Date(summer_date)))
  ifelse(is.na(dates), NA_character_, ifelse(d_spring <= d_summer, "Spring", "Summer"))
}

# Join assessed_results characteristic names to analyte groups (reference/analyte_groups.csv
# via the project-analyte to WQX-name map). Fraction is used only where the group table gives one.
add_analyte_group <- function(df, groups, name_map) {
  g <- groups |>
    merge(name_map[, c("analyte", "wqx_characteristic_name")], by = "analyte", all.x = TRUE)
  g$fraction_key <- ifelse(nzchar(g$sample_fraction), g$sample_fraction, NA_character_)
  g <- g[!is.na(g$wqx_characteristic_name) & nzchar(g$wqx_characteristic_name), ]
  with_fraction <- g[!is.na(g$fraction_key), c("wqx_characteristic_name", "fraction_key", "analyte_group")]
  any_fraction <- g[is.na(g$fraction_key), c("wqx_characteristic_name", "analyte_group")]
  any_fraction <- any_fraction[!duplicated(any_fraction$wqx_characteristic_name), ]
  key <- paste(df$characteristic_name, df$result_sample_fraction)
  idx_f <- match(key, paste(with_fraction$wqx_characteristic_name, with_fraction$fraction_key))
  idx_a <- match(df$characteristic_name, any_fraction$wqx_characteristic_name)
  grp <- with_fraction$analyte_group[idx_f]
  grp[is.na(grp)] <- any_fraction$analyte_group[idx_a][is.na(grp)]
  grp[is.na(grp)] <- "Other"
  grp
}


# Display order of analyte groups in report tables
group_order <- c("Dissolved metals", "Total metals", "Nutrients", "Hydrocarbons (BTEX)",
                 "Fecal coliform", "TSS", "Field parameters", "Turbidity", "Other")

fmt_num <- function(x) {
  vapply(x, function(v) {
    if (is.na(v)) NA_character_ else format(signif(v, 3), scientific = FALSE, trim = TRUE, big.mark = ",")
  }, character(1), USE.NAMES = FALSE)
}

# One-season results summary from Accepted primary results (assessed_results columns).
# Non-detects (qualifier "U") have no value; their limit is the Method Detection Level when given
# (detection limit 2), else the first limit.
results_summary <- function(df) {
  df |>
    dplyr::mutate(
      detected = !(result_qualifier %in% "U"),
      limit = dplyr::coalesce(result_detection_limit_value_2, result_detection_limit_value_1)
    ) |>
    dplyr::group_by(analyte_group, characteristic_name, result_sample_fraction, result_unit) |>
    dplyr::summarise(
      n_sites  = dplyr::n_distinct(monitoring_location_id),
      n        = dplyr::n(),
      n_detect = sum(detected),
      min_val  = if (any(detected)) min(result_value[detected], na.rm = TRUE) else NA_real_,
      max_val  = if (any(detected)) max(result_value[detected], na.rm = TRUE) else NA_real_,
      lim_min  = if (all(is.na(limit))) NA_real_ else min(limit, na.rm = TRUE),
      lim_max  = if (all(is.na(limit))) NA_real_ else max(limit, na.rm = TRUE),
      .groups  = "drop"
    ) |>
    dplyr::mutate(
      lim_txt = dplyr::case_when(
        is.na(lim_min) ~ "",
        lim_min == lim_max ~ paste0(" (MDL: ", fmt_num(lim_min), ")"),
        TRUE ~ paste0(" (MDL: ", fmt_num(lim_min), " - ", fmt_num(lim_max), ")")
      ),
      range = dplyr::case_when(
        n_detect == 0 ~ paste0("Non-detect", lim_txt),
        min_val == max_val & n_detect == n ~ fmt_num(min_val),
        n_detect == n ~ paste0(fmt_num(min_val), " - ", fmt_num(max_val)),
        min_val == max_val ~ paste0(fmt_num(min_val), " (", n_detect, "/", n, " detected)"),
        TRUE ~ paste0(fmt_num(min_val), " - ", fmt_num(max_val), " (", n_detect, "/", n, " detected)")
      ),
      analyte_group = factor(analyte_group, levels = group_order)
    ) |>
    dplyr::arrange(analyte_group, characteristic_name, result_sample_fraction) |>
    dplyr::transmute(
      `Parameter group` = as.character(analyte_group),
      Parameter = characteristic_name,
      Fraction = result_sample_fraction,
      Unit = result_unit,
      `n sites` = n_sites,
      `Result range` = range
    )
}


# ---- Threshold comparison ---------------------------------------------------

# Convert a concentration between mass-per-volume units (mg/L, ug/L); NA when not convertible
convert_conc <- function(x, from, to) {
  # factors to ug/L
  to_ug <- c("mg/l" = 1000, "ug/l" = 1)
  x * unname(to_ug[tolower(from)]) / unname(to_ug[tolower(to)])
}

# Display name of a site from reference/baseline_sites.csv (bare location IDs)
site_label <- function(ids, sites_ref) {
  key <- sub("^KENAI_WQX-", "", sites_ref$MonitoringLocationIdentifier)
  out <- sites_ref$location_name[match(as.character(ids), key)]
  dplyr::coalesce(out, as.character(ids))
}

# Hardness (mg/L as CaCO3) per site and date from Unfiltered calcium and magnesium (ug/L):
# 2.497 x Ca + 4.118 x Mg (mg/L). Needs both results at a site-event.
hardness_by_event <- function(df) {
  df |>
    dplyr::filter(characteristic_name %in% c("Calcium", "Magnesium"),
                  result_sample_fraction %in% c("Unfiltered", "Total"),
                  !(result_qualifier %in% "U"), !is.na(result_value)) |>
    dplyr::mutate(mgl = convert_conc(result_value, result_unit, "mg/L")) |>
    dplyr::summarise(mgl = mean(mgl), .by = c(monitoring_location_id, activity_start_date, characteristic_name)) |>
    tidyr::pivot_wider(names_from = characteristic_name, values_from = mgl) |>
    dplyr::filter(!is.na(Calcium), !is.na(Magnesium)) |>
    dplyr::mutate(hardness = 2.497 * Calcium + 4.118 * Magnesium) |>
    dplyr::select(monitoring_location_id, activity_start_date, hardness)
}

# Compare Accepted results with reference/threshold_criteria.csv. Hardness-based criteria:
# exp(m_c * ln(H) + b_c) * (cf_a - cf_b * ln(H)), result in ug/L. Returns one row per result with a
# criterion (`evaluated` is FALSE when a hardness-based criterion lacks a hardness value).
# Non-detects are never counted as exceedances.
compare_thresholds <- function(df, criteria, hardness, hardness_max = Inf) {
  # ADEC: the hardness used in the equations may not exceed hardness_max (400 mg/L as CaCO3)
  hardness$hardness <- pmin(hardness$hardness, hardness_max)
  df |>
    dplyr::inner_join(criteria, by = c("characteristic_name", "result_sample_fraction")) |>
    dplyr::left_join(hardness, by = c("monitoring_location_id", "activity_start_date")) |>
    dplyr::mutate(
      thr_native = dplyr::if_else(
        basis == "hardness",
        exp(m_c * log(hardness) + b_c) * (cf_a - cf_b * log(hardness)),
        value
      ),
      # hardness-based values are in ug/L
      thr_unit = dplyr::if_else(basis == "hardness", "ug/L", unit),
      threshold = convert_conc(thr_native, thr_unit, result_unit),
      detected = !(result_qualifier %in% "U") & !is.na(result_value),
      evaluated = !is.na(threshold),
      exceeds = evaluated & detected & result_value > threshold,
      ratio = result_value / threshold
    )
}

# Rename assessed_results columns to the WQX titles that assess_rpd() expects
rpd_input <- function(df) {
  titles <- c("Monitoring Location ID", "Activity Start Date", "Characteristic Name",
              "Result Sample Fraction", "Result Analytical Method ID", "Result Unit",
              "Result Value", "Result Detection Limit Value 1", "Result Detection Condition",
              "Activity Type")
  snake <- tolower(gsub(" ", "_", titles))
  out <- df[, snake]
  names(out) <- titles
  out
}
