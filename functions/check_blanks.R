# check_blanks.R
#
# Q42: detections in trip blanks and field blanks, the primary results they may affect, and the
# manual decisions the project must record for them. Nothing is rejected automatically.
#
# assess_blanks(export_dat, blank_multiple)
#   export_dat      intermediate export with snake_case names (as in apply_qaqc_flags.R), with
#                   activity_type, activity_id, monitoring_location_id, activity_start_date,
#                   characteristic_name, result_sample_fraction, result_value, result_unit,
#                   result_detection_condition, result_detection_limit_value_1 and
#                   result_detection_limit_unit_1
#   blank_multiple  config qc$blank_multiple; used only to show whether a primary result is below
#                   that multiple of the blank (information, it decides nothing)
# A blank result is a detection when its detection condition is anything but "Not Detected"
# (a J-flagged "Present Below Quantification Limit" counts). Related primary results are the
# "Field Msr/Obs" results with the same collection date, Characteristic and sample fraction at
# any site (a trip blank travels with the whole trip, and a field blank can affect any site that
# day). Returns one row per blank detection and related primary; a detection with no related
# primary has one row with NA primary columns. needs_decision is TRUE for every related primary that is itself detected.
#
# check_blank_decisions(pairs, manual_flags)
#   Stops unless every related primary that is detected has a Y or N row in the flag decisions file with the same
#   date and characteristic_name, a result_sample_fraction that is blank or equal, and a
#   monitoring_location_id equal to the primary's or blank (blank = all sites).

blank_types <- c(
  "Trip blank"  = "Quality Control Sample-Trip Blank",
  "Field blank" = "Quality Control Sample-Field Blank"
)

assess_blanks <- function(export_dat, blank_multiple,
                          primary_type = "Field Msr/Obs") {
  need <- c("activity_type", "activity_id", "monitoring_location_id", "activity_start_date",
            "characteristic_name", "result_sample_fraction", "result_value", "result_unit",
            "result_detection_condition", "result_detection_limit_value_1",
            "result_detection_limit_unit_1")
  miss <- setdiff(need, names(export_dat))
  if (length(miss) > 0) {
    stop("assess_blanks: export_dat is missing column(s): ", paste(miss, collapse = ", "),
         call. = FALSE)
  }
  stopifnot(is.numeric(blank_multiple), length(blank_multiple) == 1, blank_multiple > 0)

  d <- export_dat
  d$activity_start_date <- as.Date(d$activity_start_date)
  d$frac <- ifelse(is.na(d$result_sample_fraction), "", d$result_sample_fraction)
  d$link <- paste(d$activity_start_date, d$characteristic_name, d$frac, sep = "|")

  detected <- is.na(d$result_detection_condition) | d$result_detection_condition != "Not Detected"
  blanks <- d[d$activity_type %in% blank_types & detected, , drop = FALSE]
  blanks$blank_type <- names(blank_types)[match(blanks$activity_type, blank_types)]
  prim <- d[d$activity_type %in% primary_type, , drop = FALSE]

  rows <- lapply(seq_len(nrow(blanks)), function(i) {
    b <- blanks[i, ]
    p <- prim[prim$link == b$link, , drop = FALSE]
    if (nrow(p) == 0) p <- prim[NA_integer_, , drop = FALSE][1, , drop = FALSE]
    data.frame(
      blank_type = b$blank_type,
      blank_activity_id = b$activity_id,
      blank_location = b$monitoring_location_id,
      activity_start_date = b$activity_start_date,
      characteristic_name = b$characteristic_name,
      result_sample_fraction = b$result_sample_fraction,
      blank_value = b$result_value,
      blank_unit = b$result_unit,
      blank_condition = b$result_detection_condition,
      blank_limit = b$result_detection_limit_value_1,
      primary_location = p$monitoring_location_id,
      primary_activity_id = p$activity_id,
      primary_value = p$result_value,
      primary_unit = p$result_unit,
      primary_condition = p$result_detection_condition,
      stringsAsFactors = FALSE
    )
  })
  out <- if (length(rows)) do.call(rbind, rows) else data.frame(
    blank_type = character(), blank_activity_id = character(), blank_location = character(),
    activity_start_date = as.Date(character()), characteristic_name = character(),
    result_sample_fraction = character(), blank_value = numeric(), blank_unit = character(),
    blank_condition = character(), blank_limit = numeric(), primary_location = character(),
    primary_activity_id = character(), primary_value = numeric(), primary_unit = character(),
    primary_condition = character(),
    stringsAsFactors = FALSE)

  out$ratio <- ifelse(!is.na(out$primary_value) & !is.na(out$blank_value) & out$blank_value > 0,
                      out$primary_value / out$blank_value, NA_real_)
  out$below_multiple <- ifelse(is.na(out$ratio), NA, out$ratio < blank_multiple)
  # A primary that is itself a non-detect is listed but needs no decision
  out$needs_decision <- !is.na(out$primary_activity_id) &
    !(out$primary_condition %in% "Not Detected")
  rownames(out) <- NULL
  out[order(out$blank_type, out$activity_start_date, out$characteristic_name,
            out$result_sample_fraction, out$primary_location), , drop = FALSE]
}

# Decisions for every related primary (rows with a Y or N flag only)
blank_decision_status <- function(pairs, manual_flags) {
  need <- pairs[pairs$needs_decision %in% TRUE, , drop = FALSE]
  decided <- rep(FALSE, nrow(need))
  if (!is.null(manual_flags) && nrow(manual_flags) > 0 && nrow(need) > 0) {
    mf <- manual_flags[toupper(trimws(manual_flags$flag)) %in% c("Y", "N"), , drop = FALSE]
    blankify <- function(x) { x[!is.na(x) & trimws(x) == ""] <- NA_character_; x }
    frac <- blankify(if ("result_sample_fraction" %in% names(mf)) mf$result_sample_fraction else
      rep(NA_character_, nrow(mf)))
    loc <- blankify(as.character(mf$monitoring_location_id))
    mdate <- as.character(as.Date(mf$activity_start_date))
    for (i in seq_len(nrow(need))) {
      pf <- if (is.na(need$result_sample_fraction[i])) "" else need$result_sample_fraction[i]
      decided[i] <- any(
        mdate == as.character(as.Date(need$activity_start_date[i])) &
          mf$characteristic_name == need$characteristic_name[i] &
          (is.na(frac) | frac == pf) &
          (is.na(loc) | loc == need$primary_location[i]))
    }
  }
  need$decided <- decided
  need
}

check_blank_decisions <- function(pairs, manual_flags, stop_on_missing = TRUE) {
  status <- blank_decision_status(pairs, manual_flags)
  undecided <- status[!status$decided, , drop = FALSE]
  if (nrow(undecided) > 0 && stop_on_missing) {
    # One line per primary result, naming every blank detection that relates to it
    frac <- ifelse(is.na(undecided$result_sample_fraction), "no fraction",
                   undecided$result_sample_fraction)
    pk <- paste(undecided$primary_activity_id, undecided$characteristic_name, frac, sep = "|")
    lines <- vapply(unique(pk), function(k) {
      u <- undecided[pk == k, , drop = FALSE]
      blanks <- paste0(tolower(u$blank_type), " ",
                       ifelse(is.na(u$blank_value), "(no value)", format(u$blank_value)), " ",
                       ifelse(is.na(u$blank_unit), "", u$blank_unit), collapse = ", ")
      sprintf("  %s, %s, %s (%s): result %s %s; %s", u$primary_location[1],
              format(u$activity_start_date[1], "%m/%d/%Y"), u$characteristic_name[1],
              frac[pk == k][1],
              ifelse(is.na(u$primary_value[1]), "(no value)", format(u$primary_value[1])),
              ifelse(is.na(u$primary_unit[1]), "", u$primary_unit[1]), blanks)
    }, character(1))
    stop("Q42: a trip or field blank has a detection and no decision is recorded for the ",
         "related primary result(s):\n", paste(lines, collapse = "\n"),
         "\nAdd a row for each to the flag decisions file (columns activity_start_date ",
         "[M/D/YYYY], characteristic_name, monitoring_location_id, result_sample_fraction, ",
         "flag, notes). Leave monitoring_location_id blank to cover every site. flag = Y rejects ",
         "the result; flag = N accepts it; explain in notes.", call. = FALSE)
  }
  invisible(undecided)
}
