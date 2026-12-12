# Q1: compare the analytical methods in dat with the methods the QAPP names.
# Informational: nothing here stops the run. The reference table is
# reference/qapp_methods.csv (one row per QAPP parameter; edit it when a new QAPP is approved).

read_qapp_methods <- function(path = here::here("reference/qapp_methods.csv")) {
  ref <- utils::read.csv(path, stringsAsFactors = FALSE, na.strings = "")
  need <- c("analyte", "sample_fraction", "qapp_method", "accepted_methods")
  miss <- setdiff(need, names(ref))
  if (length(miss)) stop("qapp_methods: missing column(s): ", paste(miss, collapse = ", "))
  ref
}

# Case and punctuation are ignored so "SM21 4500-P-B,E" and "SM21 4500P-B,E" match
normalize_method <- function(x) gsub("[^A-Z0-9+]", "", toupper(x))

# Reference rows that apply to one result: same analyte, and the same fraction unless the
# reference fraction is blank (any fraction)
qapp_rows_for <- function(ref, analyte, fraction) {
  ref[ref$analyte %in% analyte &
        (is.na(ref$sample_fraction) | ref$sample_fraction %in% fraction), , drop = FALSE]
}

check_methods <- function(dat, ref) {
  combos <- dat |>
    dplyr::summarise(
      results = dplyr::n(),
      analytical_method_raw = paste(sort(unique(stats::na.omit(analytical_method_raw))), collapse = "; "),
      .by = c(analyte, result_sample_fraction, analytical_method, lab_name)
    )

  status <- character(nrow(combos)); qapp <- character(nrow(combos))
  for (i in seq_len(nrow(combos))) {
    rows <- qapp_rows_for(ref, combos$analyte[i], combos$result_sample_fraction[i])
    if (!nrow(rows)) {
      status[i] <- "not in QAPP table"; qapp[i] <- NA_character_
    } else {
      ok <- normalize_method(unlist(strsplit(rows$accepted_methods, "|", fixed = TRUE)))
      status[i] <- if (normalize_method(combos$analytical_method[i]) %in% ok)
        "matches QAPP" else "differs from QAPP"
      qapp[i] <- paste(unique(rows$qapp_method), collapse = "; ")
    }
  }

  combos |>
    dplyr::mutate(qapp_method = qapp, status = status) |>
    dplyr::relocate(analytical_method_raw, .after = analytical_method) |>
    dplyr::arrange(factor(status, c("differs from QAPP", "not in QAPP table", "matches QAPP")),
                   analyte, result_sample_fraction)
}

# QAPP parameters with no result in dat (informational; completeness is assessed in Q23)
qapp_without_results <- function(dat, ref) {
  has <- vapply(seq_len(nrow(ref)), function(i) {
    d <- dat[dat$analyte %in% ref$analyte[i], , drop = FALSE]
    nrow(d) > 0 && (is.na(ref$sample_fraction[i]) || any(d$result_sample_fraction %in% ref$sample_fraction[i]))
  }, logical(1))
  keep <- intersect(c("analyte", "sample_fraction", "qapp_method", "qapp_table"), names(ref))
  ref[!has, keep, drop = FALSE]
}
