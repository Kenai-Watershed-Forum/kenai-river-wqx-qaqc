# render_example.R
#
# Renders the book (HTML, then docx) from the 2025 example in example_2025/, then puts the
# blank template files back. Use it to check the template still works end to end and to
# build the site that is published for the template repository.
#
# Usage (from the project root, in an R session):
#   source("render_example.R")
#   render_example()                 # render only
#   render_example(publish = TRUE)   # then: quarto publish gh-pages --no-render
#
# What it swaps in (all restored afterwards, even if the render fails):
#   config.yml             <- example_2025/config.yml
#   year_files/            <- example_2025/year_files/
#   data/<year>/           files from example_2025/data/<year>/ that are not already there
#                          (added files are deleted again afterwards; existing files are untouched)
#   _quarto.yml            restored too, because the pre-render step writes the year into its title
#
# Do not commit while it runs. If R is killed mid-run, the originals are in
# .render_example_backup/ (git-ignored); run render_example_restore() to put them back.
# The script refuses to start while that folder exists, and refuses when the root config.yml
# already has a year (a real project repo, not the blank template) unless force = TRUE.

render_example <- function(publish = FALSE, force = FALSE) {
  root    <- normalizePath(here::here(), winslash = "/")
  ex_dir  <- file.path(root, "example_2025")
  backup  <- file.path(root, ".render_example_backup")
  if (!dir.exists(ex_dir)) stop("example_2025/ not found in ", root, call. = FALSE)
  if (dir.exists(backup)) {
    stop(".render_example_backup/ exists: a previous run did not finish. ",
         "Run render_example_restore() first.", call. = FALSE)
  }

  root_cfg <- yaml::read_yaml(file.path(root, "config.yml"))
  if (!force && !is.null(root_cfg$year) && !is.na(root_cfg$year)) {
    stop("config.yml already has year = ", root_cfg$year, ". This script is for the blank template; ",
         "use force = TRUE to override.", call. = FALSE)
  }

  ex_cfg  <- yaml::read_yaml(file.path(ex_dir, "config.yml"))
  year    <- ex_cfg$year
  ex_data <- file.path(ex_dir, "data", year)
  data_yr <- file.path(root, "data", year)

  # Back up everything that gets replaced
  dir.create(backup)
  file.copy(file.path(root, "config.yml"), file.path(backup, "config.yml"))
  file.copy(file.path(root, "_quarto.yml"), file.path(backup, "_quarto.yml"))
  if (dir.exists(file.path(root, "year_files"))) {
    file.rename(file.path(root, "year_files"), file.path(backup, "year_files"))
  }
  ex_files  <- list.files(ex_data, recursive = TRUE, all.files = TRUE)
  added     <- ex_files[!file.exists(file.path(data_yr, ex_files))]
  data_made <- !dir.exists(data_yr)
  writeLines(c(added, if (data_made) "<<data dir created>>"), file.path(backup, "added_data_files.txt"))

  on.exit(render_example_restore(root), add = TRUE)

  # Swap in the example
  file.copy(file.path(ex_dir, "config.yml"), file.path(root, "config.yml"), overwrite = TRUE)
  file.copy(file.path(ex_dir, "year_files"), root, recursive = TRUE)
  for (f in added) {
    dir.create(dirname(file.path(data_yr, f)), recursive = TRUE, showWarnings = FALSE)
    file.copy(file.path(ex_data, f), file.path(data_yr, f))
  }

  # HTML first: the docx post-processing copies the docx into output/report/, and an HTML
  # render clears that folder.
  run_quarto <- function(args) {
    message("quarto ", paste(args, collapse = " "))
    status <- system2("quarto", args)
    if (!identical(status, 0L)) stop("quarto ", paste(args, collapse = " "), " failed (status ", status, ")", call. = FALSE)
  }
  old_wd <- setwd(root); on.exit(setwd(old_wd), add = TRUE)
  run_quarto(c("render", "--to", "html"))
  run_quarto(c("render", "--profile", "docx", "--to", "docx"))

  if (publish) run_quarto(c("publish", "gh-pages", "--no-render"))

  message("Rendered the ", year, " example. Blank template files are being restored.")
  invisible(TRUE)
}

render_example_restore <- function(root = normalizePath(here::here(), winslash = "/")) {
  backup <- file.path(root, ".render_example_backup")
  if (!dir.exists(backup)) {
    message("Nothing to restore.")
    return(invisible(FALSE))
  }
  file.copy(file.path(backup, "config.yml"), file.path(root, "config.yml"), overwrite = TRUE)
  file.copy(file.path(backup, "_quarto.yml"), file.path(root, "_quarto.yml"), overwrite = TRUE)

  unlink(file.path(root, "year_files"), recursive = TRUE)
  if (dir.exists(file.path(backup, "year_files"))) {
    file.rename(file.path(backup, "year_files"), file.path(root, "year_files"))
  }

  listed <- readLines(file.path(backup, "added_data_files.txt"), warn = FALSE)
  year <- yaml::read_yaml(file.path(root, "example_2025", "config.yml"))$year
  data_yr <- file.path(root, "data", year)
  files <- setdiff(listed, "<<data dir created>>")
  unlink(file.path(data_yr, files))
  if ("<<data dir created>>" %in% listed) unlink(data_yr, recursive = TRUE)
  # Remove folders left empty by the deleted files
  if (dir.exists(data_yr)) {
    dirs <- list.dirs(data_yr, recursive = TRUE)
    for (d in rev(dirs)) if (!length(list.files(d, all.files = TRUE, no.. = TRUE))) unlink(d, recursive = TRUE)
  }

  unlink(backup, recursive = TRUE)
  message("Blank template files restored.")
  invisible(TRUE)
}
