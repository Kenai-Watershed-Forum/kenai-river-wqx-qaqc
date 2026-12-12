library(testthat)
source(here::here("functions", "show_table.R"))

tmp_dir <- file.path(here::here("output", "qaqc", "tables_test"))
on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

test_that("prep_table_display keeps values as written and formats numbers as text", {
  df <- tibble::tibble(a = c(0.31, 1234.5678912, NA), n = c(1L, 2L, 3L), s = c("x", NA, "z"))
  out <- prep_table_display(df)
  expect_true(all(vapply(out, is.character, logical(1))))
  expect_equal(out$a, c("0.31", "1234.57", NA))
  expect_equal(out$n, c("1", "2", "3"))
})

test_that("list columns are collapsed in display and CSV prep", {
  df <- tibble::tibble(a = 1:2, l = list(c("x", "y"), "z"))
  expect_equal(prep_table_display(df)$l, c("x, y", "z"))
  expect_equal(prep_table_csv(df)$l, c("x, y", "z"))
})

test_that("csv_reference gives a path, or a link when a repo url is set", {
  expect_equal(csv_reference("q01"), "`output/qaqc/tables/q01.csv`")
  expect_match(csv_reference("q01", "https://github.com/org/repo/"),
               "^\\[`output/qaqc/tables/q01.csv`\\]\\(https://github.com/org/repo/blob/HEAD/output/qaqc/tables/q01.csv\\)$")
})

test_that("every table writes a CSV, including empty and oversized ones", {
  small <- tibble::tibble(a = 1:3, b = c("x", "y", "z"))
  show_table(small, id = "small", table_dir = tmp_dir, format = "docx")
  expect_true(file.exists(file.path(tmp_dir, "small.csv")))
  expect_equal(nrow(readr::read_csv(file.path(tmp_dir, "small.csv"), show_col_types = FALSE)), 3)

  show_table(small[0, ], id = "empty", table_dir = tmp_dir, format = "html")
  expect_true(file.exists(file.path(tmp_dir, "empty.csv")))
})

test_that("empty tables show the message", {
  out <- show_table(tibble::tibble(a = integer()), id = "e", table_dir = tmp_dir,
                    format = "html", empty_message = "Nothing to report.")
  expect_match(as.character(out), "Nothing to report.", fixed = TRUE)
})

test_that("empty tables render a placeholder that names what is missing, in html and docx", {
  html <- as.character(empty_table_box(what = "failed checks", format = "html"))
  expect_match(html, "kwf-empty", fixed = TRUE)
  expect_match(html, "No failed checks in this run", fixed = TRUE)
  docx <- as.character(empty_table_box(what = "failed checks", format = "docx"))
  expect_match(docx, "[No table: No failed checks", fixed = TRUE)
  expect_false(grepl("kwf-empty", docx, fixed = TRUE))
  expect_match(as.character(empty_table_box(format = "docx")), "Nothing to list", fixed = TRUE)
})

test_that("docx replaces tables above the row or column limit with a note", {
  long <- tibble::tibble(a = 1:50)
  out <- show_table(long, id = "long", table_dir = tmp_dir, format = "docx", max_rows = 40,
                    github_url = "https://github.com/org/repo")
  expect_match(as.character(out), "Table not shown (50 rows by 1 columns", fixed = TRUE)
  expect_match(as.character(out), "HTML version", fixed = TRUE)
  expect_match(as.character(out), "github.com/org/repo/blob/HEAD", fixed = TRUE)

  wide <- as.data.frame(matrix(1, nrow = 2, ncol = 12))
  out <- show_table(wide, id = "wide", table_dir = tmp_dir, format = "docx", max_cols = 10)
  expect_match(as.character(out), "Table not shown", fixed = TRUE)
})

test_that("html shows the full table, however large, with the CSV reference", {
  long <- tibble::tibble(a = 1:100, b = rnorm(100))
  out <- show_table(long, id = "long_html", table_dir = tmp_dir, format = "html")
  txt <- as.character(out)
  expect_false(grepl("Table not shown", txt, fixed = TRUE))
  expect_match(txt, "Table data:", fixed = TRUE)
  expect_match(txt, "output/qaqc/tables/long_html.csv", fixed = TRUE)
})

test_that("html tables have a pinned header, escaped text and right-aligned numbers", {
  df <- tibble::tibble(name = c("a<b", NA), n = c(1.5, 2))
  txt <- as.character(show_table(df, id = "h", table_dir = tmp_dir, format = "html"))
  expect_match(txt, "<thead><tr><th>name</th><th class=\"num\">n</th></tr></thead>", fixed = TRUE)
  expect_match(txt, "a&lt;b", fixed = TRUE)
  expect_match(txt, "position:sticky", fixed = TRUE)
  expect_match(txt, "<td class=\"num\">1.5</td>", fixed = TRUE)
})

test_that("numbered tables get a Table N.k caption and qNN.k file name", {
  tmp_dir <- file.path(tempdir(), "numbered_tables")
  txt <- as.character(show_table(tibble::tibble(a = 1), id = "q06.2-samples", table_dir = tmp_dir,
                                 format = "html", table_label = "6.2"))
  expect_match(txt, "Table 6.2 data: <code>output/qaqc/tables/q06.2-samples.csv</code>", fixed = TRUE)
  expect_true(file.exists(file.path(tmp_dir, "q06.2-samples.csv")))
})
