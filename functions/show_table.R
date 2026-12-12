# Table display for qaqc.qmd.
#
# register_table_printing() makes every data frame or tibble that a chunk leaves
# visible render as a table, so chunks need no edits. Each table is also written to
# output/qaqc/tables/<id>.csv. Tables in a chunk labelled qNN-name are numbered in document order per
# question (Table 6.1, 6.2, ...) and saved as qNN.k-name.csv; the caption reads "Table 6.1 data: <path>".
#   HTML: the full table in a scroll box with a pinned header row (plain HTML table).
#   docx (and other non-HTML formats): a flextable; tables above max_rows or max_cols are
#   replaced by a note that points to the HTML report and the CSV.
# The CSV location is shown under every table; with a github_url (see resolve_github_url) it
# becomes a link.

csv_rel_dir <- "output/qaqc/tables"

# HTML tables are built directly (not through flextable) so the header row can be pinned: a scroll
# box with a sticky header. border-collapse is "separate" because sticky cells lose collapsed borders.
scroll_css <- paste0(
  "<style>",
  ".kwf-scroll{max-height:480px;overflow:auto;margin:0 0 0.5em 0;border:1px solid #ccc;}",
  "table.kwf-table{border-collapse:separate;border-spacing:0;font-size:0.8em;width:auto;margin:0;}",
  "table.kwf-table caption{caption-side:top;padding:0.3em 0.5em;}",
  "table.kwf-table thead th{position:sticky;top:0;z-index:3;background:#f2f2f2;text-align:left;",
  "padding:4px 8px;border-bottom:2px solid #888;white-space:nowrap;}",
  "table.kwf-table tbody td{padding:3px 8px;border-bottom:1px solid #e3e3e3;vertical-align:top;}",
  "table.kwf-table .num{text-align:right;}",
  ".kwf-empty{border:1px dashed #aaa;color:#666;font-size:0.85em;font-style:italic;padding:0.5em 0.8em;margin:0 0 0.8em 0;}",
  "</style>"
)

html_table <- function(df, caption = NULL, caption_html = NULL) {
  disp <- prep_table_display(df)
  is_num <- vapply(df, is.numeric, logical(1))
  esc <- function(v) ifelse(is.na(v), "", htmltools::htmlEscape(v))
  th <- paste0("<th", ifelse(is_num, " class=\"num\"", ""), ">", esc(names(disp)), "</th>", collapse = "")
  cells <- Map(function(col, num) paste0("<td", if (num) " class=\"num\"" else "", ">", esc(col), "</td>"),
               disp, is_num)
  rows <- paste0("<tr>", do.call(paste0, unname(cells)), "</tr>", collapse = "\n")
  cap <- if (!is.null(caption_html)) {
    paste0("<caption>", caption_html, "</caption>")
  } else if (is.null(caption)) {
    ""
  } else {
    paste0("<caption>", htmltools::htmlEscape(caption), "</caption>")
  }
  paste0("<div class=\"kwf-scroll\"><table class=\"kwf-table\">", cap, "<thead><tr>", th,
         "</tr></thead>\n<tbody>\n", rows, "\n</tbody></table></div>")
}

# Everything becomes character so flextable cannot round or re-format values
prep_table_display <- function(df) {
  df <- as.data.frame(df)
  fmt_num <- function(v) {
    ifelse(is.na(v), NA_character_,
           vapply(v, format, "", digits = 6, scientific = FALSE, trim = TRUE))
  }
  df[] <- lapply(df, function(x) {
    if (is.list(x)) {
      vapply(x, function(v) paste(format(v), collapse = ", "), "")
    } else if (is.numeric(x)) {
      fmt_num(x)
    } else {
      as.character(x)
    }
  })
  df
}

# Data frame as written to CSV: list columns collapsed, otherwise values untouched
prep_table_csv <- function(df) {
  df <- as.data.frame(df)
  df[] <- lapply(df, function(x) {
    if (is.list(x)) vapply(x, function(v) paste(format(v), collapse = ", "), "") else x
  })
  df
}

# Repo URL for table links: github_url if set; else github_org + repo name from the git origin
# remote (read from .git/config), else the project folder name. "" gives plain paths.
resolve_github_url <- function(github_url = "", github_org = "", root = here::here()) {
  if (!is.null(github_url) && !is.na(github_url) && nzchar(github_url)) return(github_url)
  if (is.null(github_org) || is.na(github_org) || !nzchar(github_org)) return("")
  repo <- NA_character_
  git_config <- file.path(root, ".git", "config")
  if (file.exists(git_config)) {
    lines <- trimws(readLines(git_config, warn = FALSE))
    in_origin <- FALSE
    for (ln in lines) {
      if (startsWith(ln, "[")) in_origin <- grepl("^\\[remote \"origin\"\\]$", ln)
      else if (in_origin && grepl("^url\\s*=", ln)) {
        url <- trimws(sub("^url\\s*=", "", ln))
        repo <- sub("\\.git$", "", basename(sub("[:/]+$", "", url)))
        break
      }
    }
  }
  if (is.na(repo) || !nzchar(repo)) repo <- basename(normalizePath(root, winslash = "/"))
  paste0(sub("/+$", "", github_org), "/", repo)
}

csv_reference <- function(id, github_url = "") {
  rel <- file.path(csv_rel_dir, paste0(id, ".csv"))
  if (is.null(github_url) || is.na(github_url) || !nzchar(github_url)) {
    return(paste0("`", rel, "`"))
  }
  paste0("[`", rel, "`](", sub("/+$", "", github_url), "/blob/HEAD/", rel, ")")
}

# HTML version of csv_reference() for use inside a caption
csv_reference_html <- function(id, github_url = "") {
  rel <- file.path(csv_rel_dir, paste0(id, ".csv"))
  if (is.null(github_url) || is.na(github_url) || !nzchar(github_url)) {
    return(paste0("<code>", rel, "</code>"))
  }
  paste0("<a href=\"", sub("/+$", "", github_url), "/blob/HEAD/", rel, "\"><code>", rel, "</code></a>")
}

# Placeholder for a table that is empty in this run. It must read as "a table would print here",
# not as a comment on the table above. Empty tables get no number and no CSV.
empty_table_box <- function(what = NULL, format = NULL, message = NULL) {
  if (is.null(format)) format <- if (knitr::is_html_output()) "html" else "docx"
  if (is.null(message)) {
    message <- if (!is.null(what) && nzchar(what)) {
      paste0("No ", what, " in this run, so no table is printed here.")
    } else {
      "Nothing to list in this run, so no table is printed here."
    }
  }
  note <- " (An empty table gets no table number or CSV file.)"
  if (format == "html") {
    return(knitr::asis_output(paste0(
      "\n\n```{=html}\n", scroll_css, "\n<div class=\"kwf-empty\">",
      htmltools::htmlEscape(paste0(message, note)), "</div>\n```\n\n")))
  }
  knitr::asis_output(paste0("\n\n*[No table: ", message, note, "]*\n\n"))
}

# table_label (e.g. "6.1") turns the CSV reference into the numbered caption "Table 6.1 data: <path>"
show_table <- function(df, id = "table", caption = NULL, max_rows = 40, max_cols = 10,
                       github_url = "", table_dir = here::here(csv_rel_dir),
                       format = NULL, empty_message = "No rows.", table_label = NULL) {
  if (is.null(format)) format <- if (knitr::is_html_output()) "html" else "docx"
  n_row <- nrow(df)
  n_col <- ncol(df)

  dir.create(table_dir, recursive = TRUE, showWarnings = FALSE)
  readr::write_csv(prep_table_csv(df), file.path(table_dir, paste0(id, ".csv")))
  csv_ref <- csv_reference(id, github_url)
  numbered <- !is.null(table_label)
  cap_prefix <- if (numbered) paste0("Table ", table_label, " data: ") else NULL
  if (numbered) caption <- paste0(cap_prefix, file.path(csv_rel_dir, paste0(id, ".csv")))

  if (n_row == 0) {
    return(empty_table_box(format = format,
                           message = if (identical(empty_message, "No rows.")) NULL else empty_message))
  }

  if (format != "html" && (n_row > max_rows || n_col > max_cols)) {
    return(knitr::asis_output(paste0(
      "\n\n*Table not shown (", n_row, " rows by ", n_col, " columns, too large for this format). ",
      "See the HTML version of this report, or the CSV file ", csv_ref, ".*\n\n"
    )))
  }

  if (format == "html") {
    cap_html <- if (numbered) paste0(cap_prefix, csv_reference_html(id, github_url)) else NULL
    ref_line <- if (numbered) "" else paste0("*Table data: ", csv_ref, "*\n\n")
    return(knitr::asis_output(paste0(
      "\n\n```{=html}\n", scroll_css, "\n", html_table(df, caption, caption_html = cap_html), "\n```\n\n",
      ref_line
    )))
  }

  numeric_cols <- names(df)[vapply(df, is.numeric, logical(1))]
  ft <- flextable::flextable(prep_table_display(df))
  ft <- flextable::fontsize(ft, size = if (n_col > 8) 8 else if (n_col > 6) 9 else 10, part = "all")
  if (length(numeric_cols)) ft <- flextable::align(ft, j = numeric_cols, align = "right", part = "all")
  ft <- flextable::autofit(ft)
  ft <- flextable::fit_to_width(ft, max_width = 6.5)
  if (!is.null(caption)) ft <- flextable::set_caption(ft, caption)

  res <- knitr::knit_print(ft)
  knitr::asis_output(
    paste0(as.character(res), if (numbered) "\n\n" else paste0("\n\n*Table data: ", csv_ref, "*\n\n")),
    meta = attr(res, "knit_meta")
  )
}

register_table_printing <- function(max_rows = 40, max_cols = 10, github_url = "",
                                    table_dir = here::here(csv_rel_dir)) {
  counts <- new.env()
  method <- function(x, ...) {
    label <- knitr::opts_current$get("label")
    if (is.null(label)) label <- "table"
    # Empty tables get no number, caption or CSV, so the numbering has no gaps
    if (nrow(x) == 0) return(empty_table_box(what = knitr::opts_current$get("empty_what")))
    if (grepl("^q[0-9]+(-.*)?$", label)) {
      # Numbered per question in document order: Table 6.1, 6.2, ...
      q <- as.integer(regmatches(label, regexpr("[0-9]+", label)))
      key <- paste0("q", q)
      k <- (if (is.null(counts[[key]])) 0 else counts[[key]]) + 1
      counts[[key]] <- k
      suffix <- sub("^q[0-9]+", "", label)
      id <- paste0(sprintf("q%02d.%d", q, k), suffix)
      return(show_table(x, id = id, max_rows = max_rows, max_cols = max_cols,
                        github_url = github_url, table_dir = table_dir,
                        table_label = paste0(q, ".", k)))
    }
    n <- if (is.null(counts[[label]])) 0 else counts[[label]]
    counts[[label]] <- n + 1
    id <- if (n == 0) label else paste0(label, "-", n + 1)
    show_table(x, id = id, max_rows = max_rows, max_cols = max_cols,
               github_url = github_url, table_dir = table_dir)
  }
  registerS3method("knit_print", "data.frame", method, envir = asNamespace("knitr"))
  invisible(NULL)
}
