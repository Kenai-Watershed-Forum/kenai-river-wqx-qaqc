# Pre-render step (run from the project root by _quarto.yml): puts the report year in the page
# title and in the standalone docx file name. Writes chapters/prelim_report/_metadata.yml.
cfg <- yaml::read_yaml("config.yml")
year <- cfg$year
if (is.null(year) || !nzchar(as.character(year))) stop("config.yml: year is blank")
meta <- list(
  pagetitle = paste0("Kenai River Baseline Water Quality Monitoring: ", year,
                     " Preliminary Field Season Summary"),
  format = list(docx = list(`output-file` = paste0(year, "_preliminary_report")))
)
writeLines(yaml::as.yaml(meta), file.path("chapters", "prelim_report", "_metadata.yml"))
