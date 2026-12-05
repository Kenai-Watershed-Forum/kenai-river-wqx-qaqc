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
q[i] <- paste0("  title: \"Kenai River Baseline Water Quality Project Data QA/QC ", year, "\"")
con <- file("_quarto.yml", "wb"); writeLines(q, con, sep = "\n"); close(con)
