# kenai-river-wqx-qaqc

QA/QC, WQX/CDX export, and preliminary report for the Kenai River Baseline Water Quality Monitoring program (Kenai Watershed Forum). The finished, multi-year book lives in [kenai-river-wqx](https://github.com/Kenai-Watershed-Forum/kenai-river-wqx) and reads from EPA's Water Quality Portal.

This repo holds **one working year at a time**: that year's raw lab files, configuration, outputs and report, plus the shared code and reference data. A finished year is archived as a GitHub Release ("year bundle") and removed from the working tree.

Migration status: the pipeline is being moved from per-year QMDs (`project_year/`) to a single `qaqc.qmd` driven by `config.yml`. Until that is finished, the working year's pipeline is `project_year/{year}.qmd`. Plan and phases: see the report repo's `.posit/assistant/plans/` (not tracked in git).

## Layout

| Path | Contents |
|----|----|
| `config.yml` | Working-year settings: year, sample dates, lab file paths (relative to `data/<year>/`). Edit per year. |
| `data/` | Raw lab files, one folder per year (`data/<year>/`), plus `data/legacy/`. The working year's raw lab files are tracked in git. `data/wqx_downloads/` is an optional, gitignored local folder for WQP downloads (the CDX export does not need it). |
| `functions/` | Shared code, including `fetch_raw_data.R` and `archive_year.R`. |
| `reference/` | Shared reference data (`dat_contract.md`, `wqx_templates/`). |
| `year_files/` | Files specific to the working year (flag decisions, AWQMS template, trip blank crews). Bundled at archive time. |
| `output/` | Working-year outputs: `cdx/` (upload files), `qaqc/` (assessed results, Q28 table), `intermediate/`, `report/`; committed while the year is in progress. |
| `project_year/` | Legacy per-year QMDs, read-only once the year is archived. |

## New-year checklist

1.  Confirm the previous year is archived (see below), or that you intend to work two years side by side (not supported; archive first).
2.  Place the labs' files in `data/<year>/` (spring and summer folders, YSI workbook). Commit them; they are tracked in git.
3.  Edit `config.yml`: `year`, `sampling` dates, and every path under `files:`. Lab file names and sheet names change between deliveries, so check each one.
4.  Create `year_files/` inputs: `{year}_data_flag_decisions.csv` (only needed when the QA/QC questions ask for decisions) and `planned_samples.xlsx` (trip blank coolers and their river miles go on its `qc_samples` sheet). The WQX column template is year-independent and lives in `reference/wqx_templates/wqx_column_template.xlsx`.
5.  Run the pipeline. Fix intake problems in the working copy of the code; do not work around them downstream.
6.  Check `reference/dat_contract.md` invariants. The pipeline stops on a units-case mismatch (`mg/L`).
7.  Render the report and review outputs in `output/report/` (HTML) and `output/report_docx/` (Word). The HTML book and the Word summary are built separately, from the project root:
    - HTML book (all chapters, default profile): `quarto render --to html`
    - Word summary for collaborators (cover, contents, preliminary report only; `--profile docx` is required): `quarto render --profile docx --to docx`
    - The two formats write to separate folders, so rendering one does not clear the other. Add `--cache-refresh` to either command to re-run cached chunks.
    - A bare `quarto render` builds both formats with the HTML chapter list, so its docx is the full book, not the summary.
    - Chapter lists live in `_quarto-html.yml` and `_quarto-docx.yml`, not in `_quarto.yml`. Edit a list in the matching file.
    - In Word, accept the prompt to update fields so the table of contents fills in.
    - Publish the website (see "Publishing the website" below). Pushing to GitHub does not update the site.
8.  Keep a lessons file: copy `other/agent_context/lessons_learned/_TEMPLATE_lessons_learned.md` to `other/agent_context/lessons_learned/{year}_lessons_learned.md`, add entries as problems come up, and finish it after the CDX upload is verified. The main template repo applies it to the template; see `other/agent_context/lessons_learned/README.md`.

## Publishing the website

The site (https://kenai-watershed-forum.github.io/kenai-river-wqx-qaqc/) is NOT updated by `git push`. The book renders to `output/report/`, but GitHub Pages can only serve the repo root or `/docs`, and there is no GitHub Actions workflow. The site is published from a separate `gh-pages` branch, and you update it by hand each time:

1.  Render HTML, then docx (step 7), so `output/report/` holds the current book and the Word file.
2.  From the project root, run `quarto publish gh-pages --no-render`. This pushes the existing `output/report/` to the `gh-pages` branch. It needs your GitHub credentials. Without `--no-render` it re-renders the whole project.
3.  Wait a minute or two, then reload the site.

One-time setup (done once per repo, including each new year repo made from this template): run the command above once (Quarto creates the `gh-pages` branch), then in GitHub go to Settings, Pages, Source "Deploy from a branch", branch `gh-pages`, folder `/ (root)`, Save. The old setting (`main`, `/docs`) only serves the stale `docs/` folder, which can be deleted.

Pushing `main` is still needed to share code and data; it just does not change the website.

## Archive checklist

Run from the working copy that still holds the year.

1.  Confirm `config.yml` has `year: {year}` and that `output/` is final and committed.

2.  Build the bundle:

    ``` r
    source("functions/archive_year.R")
    archive_year(2025)
    ```

    This writes `archive_staging/raw-data-{year}.zip` (gitignored) and `data/{year}.sha256`. It deletes nothing.

3.  Upload: GitHub, Releases, Draft a new release. Tag `raw-data-{year}`, attach the zip, publish. The repo is public, so everything the labs sent is publicly downloadable.

4.  Promotion review: diff the year's edited code (`project_year/{year}.qmd` or `qaqc.qmd`, `functions/`) against the template and decide which fixes belong in the shared code. Do this before step 5 deletes the year's files. Ask the assistant to draft the diff; you decide what is copied back.

5.  Verify and clear the working year:

    ``` r
    remove_archived_year(2025)
    ```

    This downloads the published asset, checks it against `data/{year}.sha256`, and only then deletes the year's raw files, `year_files/`, and `output/` (after asking for confirmation).

6.  Commit: `data/{year}.sha256`, any promoted code changes, and the removal of the year's working files.

7.  Once the year's data are uploaded to CDX with status "Final", fill out ADEC's Integrated Report form (2028 cycle: https://form.jotform.com/263226891906162; future cycles may use a different form, so confirm the current one with ADEC). ADEC's 2028 Call for Data requires both the WQX submission and this form; deadline 11:59 p.m. February 5, 2027. No data file is sent to ADEC directly.

8.  Update both repos' `AGENTS.md` and, if the year's data are now on WQP, run `functions/refresh_wqp_data.R` in the report repo.

## Restoring an archived year

``` r
source("functions/fetch_raw_data.R")
fetch_raw_data(2025)                 # raw lab files into data/
fetch_raw_data(2025, what = "all")   # also config, code, outputs and report into archive_restore/2025/
```

`fetch_raw_data()` downloads `raw-data-{year}.zip` from the release, verifies it against the committed `data/{year}.sha256`, and refuses to unpack on a mismatch. It stops if `data/` already holds files.

## Bundle contents

| In zip | Contents |
|----|----|
| `raw/` | Everything that was in `data/`, as delivered |
| `year/` | `config.yml`, the pipeline QMD(s) that exist, `year_files/`, `output/` including the rendered report |
| `MANIFEST.csv` | Path, size and SHA-256 of every bundled file |

Requires the `digest`, `zip` and `yaml` packages.
