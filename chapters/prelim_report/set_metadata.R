# Pre-render step (run from the project root by _quarto.yml): puts the report year in the page title of
# the prelim chapter (_metadata.yml) and in the book title (_quarto.yml).
cfg <- yaml::read_yaml("config.yml")
year <- cfg$year
if (is.null(year) || !nzchar(as.character(year))) stop("config.yml: year is blank")
meta <- list(pagetitle = paste0("Kenai River Baseline Water Quality Monitoring: ", year,
                                " Preliminary Field Season Summary"))
writeLines(yaml::as.yaml(meta), file.path("chapters", "prelim_report", "_metadata.yml"))

# Quarto reads the book title from _quarto.yml, which cannot take a computed value, so the line is
# rewritten in place (a no-op when the year is unchanged).
q <- readLines("_quarto.yml")
i <- grep("^  title: \"Kenai River Baseline Water Quality Project Data QA/QC", q)
if (length(i) != 1) stop("_quarto.yml: expected one book title line")
# While config.yml example_output is true the book is the template itself, so its title says so;
# a year repo (example_output: false) gets the year instead
title_suffix <- if (isTRUE(cfg$example_output)) "Example Template" else as.character(year)
q[i] <- paste0("  title: \"Kenai River Baseline Water Quality Project Data QA/QC ", title_suffix, "\"")
con <- file("_quarto.yml", "wb"); writeLines(q, con, sep = "\n"); close(con)

# Word download link in the HTML book header: the docx file name is the slugged book title
j <- grep("^        href: Kenai-River-Baseline-Water-Quality-Project-Data-QA-QC-", q)
if (length(j) != 1) stop("_quarto.yml: expected one Word download href line")
q[j] <- paste0("        href: Kenai-River-Baseline-Water-Quality-Project-Data-QA-QC-", gsub("[^A-Za-z0-9]+", "-", title_suffix), ".docx")
con <- file("_quarto.yml", "wb"); writeLines(q, con, sep = "\n"); close(con)
