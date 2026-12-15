# kenai-river-wqx-qaqc

A single-year template for the Kenai River Baseline Water Quality Monitoring program (Kenai Watershed Forum, KWF). It takes one project year's raw lab files through ingestion, QA/QC (42 questions), WQX formatting and CDX export, and produces a preliminary report. The finished, multi-year book is a separate repo, [kenai-river-wqx](https://github.com/Kenai-Watershed-Forum/kenai-river-wqx), which reads from EPA's Water Quality Portal (WQP).

Data flow: this repo submits to EPA WQX through CDX, EPA publishes to WQP, and the multi-year report repo reads WQP.

## How the template is used

This repo is a blank template. Each project year gets its **own new GitHub repo** made from it, holding only that year's raw lab files. Nothing year-specific lives in the code: year settings are in `config.yml`, `year_files/` and `reference/`. The root `config.yml` is blank on purpose; a fresh copy stops with a list of what to fill in.

`example_2025/` holds a complete, filled-in 2025 example (config, year files, and the raw lab spreadsheets it references). It is for checking that the pipeline works and for seeing what filled-in files look like; do not copy it into a real year's repo.

## Layout

| Path | Contents |
|------------------------------------|------------------------------------|
| `config.yml` | Year settings: year, sampling dates, lab file paths (relative to `data/<year>/`), report details, CDX project metadata. Blank in the template; comments show the exact format of each field. |
| `data/<year>/` | The year's raw lab files. Tracked in git. `data/wqx_downloads/` is an optional, gitignored folder for WQP downloads (the CDX export does not need it). |
| `year_files/` | Year-specific inputs: `planned_samples.xlsx`, `sampled_locations.csv`, `unit_scale_reviewed.csv`, the flag decisions file, and `images/fieldwork.jpeg`. Blank templates in the template repo. |
| `functions/` | Shared code (ingest, QA/QC checks, WQX formatting, CDX export). |
| `reference/` | Shared reference data: `dat_contract.md`, WQX templates and domain lists, `baseline_sites.csv`, the WQX station snapshot, thresholds. |
| `chapters/` | Book chapters: `qaqc.qmd` (the pipeline and QA/QC report), `cdx_upload.qmd`, `prelim_report/`. |
| `output/` | Outputs, all tracked in git: `cdx/` (upload files), `qaqc/` (assessed results and saved tables), `intermediate/`, `report/` (HTML book), `report_docx/` (Word summary). In the template these hold the 2025 example results; clear them in a new year's repo (checklist step 2). |
| `example_2025/` | The filled-in 2025 example described above. |
| `tests/` | testthat files. |
| `AGENTS.md`, `other/agent_context/` | Project memory for the AI assistant (conventions, topic notes, lessons-learned workflow). Keep them in a year repo; the assistant tells template and year repos apart by whether `config.yml` has a `year`. |

## New-year checklist

1.  **Create the year's repo.** On GitHub, open this template repo and choose "Use this template", then "Create a new repository" (for example `kenai-river-wqx-qaqc-2030`). Clone it.
2.  **Clear the example outputs and add the raw lab files.** The new repo starts with the template's example results. Delete the contents of `output/cdx/`, `output/qaqc/`, `output/intermediate/`, `output/report/` and `output/report_docx/` (the render recreates the folders), so no example file can be mistaken for the year's results or uploaded to WQX. You may also delete `example_2025/` (nothing reads it except `render_example.R`). Then put the labs' files in `data/<year>/` (spring and summer folders, plus the YSI workbook) and commit them; they stay tracked in git.
3.  **Fill in `config.yml`.** Set `year`, both `sampling` dates, every path under `files:` (lab file names and sheet names change between deliveries, so check each one), and `prelim_report: github_repo` (the new repo's name). Copy the TSS run date and time from the lab sheet header, and fecal coliform and TSS receipt dates and times from the chain of custody. Each blank field has a `#` comment above it showing the exact format. Leave `example_output: false`. Confirm the `cdx:` project details against WQX Web.
    - **Refresh the reference data** if `check_config()` warns that `sites$verified_date` or `wqx$domain_download_date` is blank or more than 180 days old (the warning never stops the run). For the WQX lists, re-download each file in `reference/wqx_domains/` from `https://cdx.epa.gov/wqx/download/DomainValues/<Name>.CSV` (see the README there), then set `wqx: domain_download_date`. For the sites, compare `reference/baseline_sites.csv` and `reference/wqx_station_snapshot.csv` with the WQP station list for the organization, then set `sites: verified_date`. Render afterwards and look for new failures in Q28 and Q33 to Q41.
4.  **Prepare `year_files/`.**
    - `planned_samples.xlsx`: fill in the cells marked for confirmation (`needs_confirm` on `analyte_rules`, `confirm` on `qc_samples`); the sheet README explains each one.
    - `sampled_locations.csv`: add a row only for a place the crews sampled that differs from a registered location (a header-only file means none).
    - Flag decisions: when a QA/QC question asks for decisions, copy `year_files/_TEMPLATE_data_flag_decisions.csv` to `year_files/{year}_data_flag_decisions.csv` and add rows.
    - `images/fieldwork.jpeg`: this year's fieldwork photo, with a caption in `config.yml` (optional; a missing image is skipped).
5.  **Start the lessons file.** Copy `other/agent_context/lessons_learned/_TEMPLATE_lessons_learned.md` to `other/agent_context/lessons_learned/{year}_lessons_learned.md` and add an entry whenever you work around a template problem, make a decision the template did not anticipate, or get a surprise from WQX or CDX.
6.  **Render and work through the questions.** The HTML book and the Word summary are built separately, from the project root (HTML first, because the docx step copies the Word file into `output/report/` and an HTML render clears that folder):
    - HTML book: `quarto render --to html`
    - Word summary for collaborators (cover, contents, preliminary report only; `--profile docx` is required): `quarto render --profile docx --to docx`
    - `check_config()` runs first and stops with every missing or invalid `config.yml` item. Fix intake problems in the working copy of the code rather than working around them downstream; the pipeline also stops on contract violations (see `reference/dat_contract.md`).
    - A bare `quarto render` builds both formats with the HTML chapter list, so its docx is the full book, not the summary. Chapter lists live in `_quarto-html.yml` and `_quarto-docx.yml`.
    - In Word, accept the prompt to update fields so the table of contents fills in.
    - Add `--cache-refresh` to re-run cached chunks.
7.  **Review the outputs** in `output/report/` and `output/report_docx/`, answer each manual QA/QC prompt in `chapters/qaqc.qmd`, then upload `output/cdx/` following `chapters/cdx_upload.qmd`.
8.  **Publish the website** (see below).
9.  **Finish the year.** After the CDX upload is verified on WQP:
    - Complete the year summary and open questions in `{year}_lessons_learned.md` and commit it.
    - Open the main template repo (not the year repo), copy the lessons file to `other/agent_context/lessons_learned/received/`, and follow `other/agent_context/lessons_learned/README.md` to apply it to the template.
    - Once the year's data are uploaded to CDX with status "Final", fill out ADEC's Integrated Report form, required alongside the WQX submission (2028 cycle: https://form.jotform.com/263226891906162, deadline 11:59 p.m. February 5, 2027; the form may change each cycle, so confirm the current one with ADEC). No data file is sent to ADEC directly.

## Checking the template itself

The root template is blank, so it does not render on its own. To confirm the template still works end to end, and to build the example site, run from an R session at the project root:

``` r
source("render_example.R")
render_example()                 # copies example_2025 in, renders HTML then docx, restores the blank files
render_example(publish = TRUE)   # also publishes the result (see below)
```

`render_example()` swaps `config.yml`, `year_files/` and the example's raw lab files into place, renders, and restores the blank template even if the render fails. Do not commit while it runs. If R is killed mid-run, the originals are in `.render_example_backup/` (gitignored); run `render_example_restore()`. It refuses to run when `config.yml` already has a year, unless `force = TRUE`. Run the tests with `testthat::test_dir("tests")`.

## Publishing the website

The site is NOT updated by `git push`. The book renders to `output/report/`, but GitHub Pages can only serve the repo root or `/docs`, and there is no GitHub Actions workflow. The site is published from a separate `gh-pages` branch, updated by hand each time:

1.  Render HTML, then docx (step 6), so `output/report/` holds the current book and the Word file. In the template repo, use `render_example()`.
2.  From the project root, run `quarto publish gh-pages --no-render`. This pushes the existing `output/report/` to the `gh-pages` branch and needs your GitHub credentials. Without `--no-render` it re-renders the whole project.
3.  Wait a minute or two, then reload the site.

One-time setup, per repo (the template and each new year repo): run the command above once (Quarto creates the `gh-pages` branch), then in GitHub go to Settings, Pages, Source "Deploy from a branch", branch `gh-pages`, folder `/ (root)`, Save. Pushing `main` is still needed to share code and data; it just does not change the website.
