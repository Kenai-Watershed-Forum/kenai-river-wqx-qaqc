# Post-render step (run from the project root by _quarto.yml). Docx only.
# Quarto wraps every captioned table in a one-row outer table, and Word may split that row across
# pages. Marking the wrapper row cantSplit keeps each captioned table on one page when it fits.
files <- list.files(c("output/report", "output/report_docx"), pattern = "[.]docx$", full.names = TRUE)
files <- files[!grepl("^~[$]", basename(files))]
for (f in files) {
  tmp <- tempfile(); dir.create(tmp)
  zip::unzip(f, exdir = tmp)
  doc <- file.path(tmp, "word", "document.xml")
  x <- paste(readLines(doc, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  # Wrapper rows are the ones whose first cell opens with a tbl- bookmark (the cross-reference label)
  pat <- "<w:tr><w:tc><w:tcPr />(\\s*<w:bookmarkStart w:id=\"[0-9]+\" w:name=\"tbl-)"
  n <- lengths(regmatches(x, gregexpr(pat, x)))
  x <- gsub(pat, "<w:tr><w:trPr><w:cantSplit /></w:trPr><w:tc><w:tcPr />\\1", x)
  con <- file(doc, "wb"); writeBin(charToRaw(enc2utf8(x)), con); close(con)
  old <- setwd(tmp); on.exit(setwd(old), add = TRUE)
  unlink(f)
  zip::zip(normalizePath(file.path(old, f), mustWork = FALSE), list.files(all.files = TRUE, recursive = TRUE), mode = "mirror")
  setwd(old)
  message("docx post-process: ", n, " captioned tables set to stay on one page in ", basename(f))
}

# Make the Word summary downloadable from the HTML book (linked from the header icon). Only possible when
# the HTML book exists; render HTML first, docx last, since an HTML render clears output/report/.
if (dir.exists("output/report") && dir.exists("output/report_docx")) {
  d <- list.files("output/report_docx", pattern = "[.]docx$", full.names = TRUE)
  if (length(d)) {
    file.copy(d, "output/report", overwrite = TRUE)
    message("docx post-process: copied ", length(d), " docx into output/report/ for the HTML download link")
  }
}
