# Pending tasks and next steps (active only)

Rewritten 2026-12-05 to keep session start cheap (was 47 KB). History and per-question design now live elsewhere; do not read them unless needed:
- `topics/qaqc_question_notes.md`: per-question (Q1-Q42) build notes, functions, decisions. Grep the Q number.
- `archive/pending_tasks_full_2026-12-05.md`: the complete old file (never read unless asked).
- `topics/pending_tasks_done.md`: older finished items.

## Status (2026-12-05)

- Phase A, B done. Phase C: Q1-Q42 all written; NOT yet rendered end to end: Q1-Q16, Q22 meters, Q42 (2025 decisions are in `year_files/2025_data_flag_decisions.csv`). Q6-Q9 and Q16 need a full render (`q06_in_situ`, `q04_sites_ref`). Check in the render: Q6 samples table, Q9 grid, sticky table header, docx tables, Q4 source columns.
- Phase D: `chapters/prelim_report/prelim_report.qmd` renders to HTML and docx (details below). Legacy `project_year/` and `output/legacy_project_year/` are already archived.
- Phase E (to do last): blank the template. Set `example_output: false`, blank `prelim_report: github_repo`, delete `year_files/2025_q42_decision_draft.csv`, blank `year_files/` and `config.yml` (see checklist), remove 2025 data and outputs, keep a trimmed example folder, rewrite `README.md` (stale) as a copy-the-template checklist, the working year's `data/<year>/` raw files stay TRACKED in git (user decision 2026-12-11; do NOT add `data/*` to `.gitignore`; only `data/wqx_downloads/` is ignored); the other years' folders, `data/legacy/` and the 2025 fixture are removed or archived in Phase E, unpublish Pages and delete `docs/`, `index.qmd` content as needed.

## Next actions

0. DONE 2026-12-10: docx is a standalone summary (`--profile docx`), doubled headings and nonsense sidebar titles fixed, tables kept on one page (`reference/docx_postprocess.R`, post-render), TOC to level 2, References heading; user confirmed the docx looks ok.
0b. DONE 2026-12-10: full `quarto render --to html` ran clean (no errors, warnings or stray messages), so `qaqc.qmd` Q1-Q42 and Part E render end to end. Source changes are committed.
1. User checks the HTML visually (sidebar, search, Q cross-links). A commit is due (leave regenerated `output/` CSVs out).
2. User renders `qaqc.qmd`; fix errors.
3. DONE 2026-12-10: usability statement now lists holding-time and manual-flag rejections; Preface report title and URL come from `config.yml` (`prelim_report.comprehensive_report_title`, `_url`); `chapters/cdx_upload.qmd` made year-agnostic (2021 section removed). Acronyms table stays static (decision). Still open: `github_repo` is a placeholder; decide at Phase E whether `other/documents/cdx_upload_history/2026-10-20_doubled_station_cleanup/` stays.
4. Open questions: trial WQX import (blank non-detect value with unit, `Practical Quantitation Limit`, mixed-case units, `Limit of Quantitation` vs `Lower Quantitation Limit`, free-form `QCF` qualifier, blank Top/Bottom depth); older years' YSI Parameter name (`Specific Conductivity` vs `Conductivity`); Method Speciation (`as P`, `as N`) blank; Sample Collection Method ID blank; xylene total >= isomers check; `Hach` as `lab_name` for turbidity.
5. Waiting on the user: historical 2014-2024 scan (read-only gap table by year: labs and layouts, site-label spellings, method codes and units, non-numeric text, contract gaps; user arranges `data/<year>/` and says when ready; prompt for it); CDX lessons step 3 remainder; 2014-2018 PDF reconcile Decision 2 (`topics/pdf_extraction.md`); ask SGS about LLQC limits, LOD 0.75 x LOQ vs 1/2, blank criterion.
6. DONE 2026-12-11 (not yet rendered): the CDX step no longer needs `data/wqx_downloads/`. `project.csv` is built from `config.yml` `cdx:`; `station.csv` from the committed `reference/wqx_station_snapshot.csv` (22 KBL stations pulled from the WQP Station API; test `tests/test_station_snapshot.R`). `generate_cdx_export.R` now always runs in `qaqc.qmd`, so the old STALE `output/cdx/` files are replaced on the next render; verify them, then they are valid for upload (still check the trial-import open questions in item 4). Q30/Q31 WQP-project cross-checks stay optional (NA without a download). `year_files/sampled_locations.csv` exists only on the other computer: git pull, add, commit, push there; check `git status --ignored` for other unsynced `year_files/` files. Helper to compare `baseline_sites.csv` with the WQP station list is still to write.
7. Report-repo tasks (tracked in `kenai-river-wqx`): outdated note in appendix_a, re-run 2021 with this template, 2021 WQP verification, trend rollout, characteristic name audit, CALM counts, `review_needed` in `master_reg_limits.xlsx`. The report repo keeps its own ingest/format copies (`functions/appendix_a_scripts/`); relation to `functions/` undecided.
8. Where we interpolate from the QAPP, say so in the report text and add a row to `topics/qapp_revision_notes.md`.

## Year-agnostic audit (2026-12-11)

Done: Q16 DECISION PENDING line made generic (no 2025 site or values); column template renamed and moved (`qaqc.qmd` `wqx_template_file`); Q18 `q18-decisions` chunk builds an empty decisions table when the file is missing; `trip_blank_crews_2025.csv` deleted (no code read it); `build_planned_samples_template(config_path = )` pre-fills trip blank rows (one per cooler, river miles from `baseline_sites.csv`) and BTEX `add_rm`, falls back to two blank rows and `1.5;6.5;40;43` when the config entry is empty, stops on unknown IDs; `check_config()` warnings and tests; `cdx_upload.qmd` `here::here("config.yml")`; `_quarto-html.yml` lists `references.qmd` last; docx output moved to `output/report_docx/` (`_quarto-docx.yml`, `docx_postprocess.R` scans both folders). Remaining for Phase E: `check_config()` still does not catch stale 2025 values in `sgs$trip_blank_sites` (kept as a default; ingest stops on an unmapped label), `sampled_locations.csv` 2025 entry, 2025 flag-decisions file (Q19/Q20 stop on missing decisions, Q18 and `apply_qaqc_flags` tolerate a missing file), `planned_samples.xlsx` answers, `sites$verified_date` and `wqx$domain_download_date` go stale (no check). README `archive_year(2025)`/`fetch_raw_data(2025)` examples are stale.

## Phase E config blanking (from 2026-11-25)

`check_config(config, data_dir)` runs in the `qaqc.qmd` setup chunk and stops listing every problem (blank year, dates, lab file paths, sheets, TSS run date/time). At Phase E move the 2025 file to `example_2025/config.yml` and make the root `config.yml` a blank commented template (`year: ~`, empty paths/sheets/dates/TSS fields; keep `qc`, `tss` limits, `ysi`, `completeness`, `cdx`, `sgs` defaults; review site-specific `sgs$trip_blank_sites`). A fresh copy must fail `check_config()` until filled; extend the test to confirm. Also blank `year_files/sampled_locations.csv`, `planned_samples.xlsx` answers (shipped-workbook test blanks its own cells), `unit_scale_reviewed.csv`, flag decisions.

## Lessons-learned loop (built 2026-12-05)

Done: `qaqc.qmd` Part E chunk `lessons-learned-check` (callout only, never stops the run; warns when `{year}_lessons_learned.md` is missing, has no `### L####-nn` entries or still has `{placeholder}` text), close-out steps text, `lessons_learned/received/` and `applied/` with `.gitkeep`, AGENTS.md rule for year repos. Not yet rendered. Phase E: create `{year}_lessons_learned.md` from the template when `year` is set; keep the AGENTS.md rule in the blank template; check the README step 8 wording.

## Docx front matter rebuilt (2026-12-05, user decisions)

Order: cover (logo, title, contact block), photo page (centered, caption), TOC, Preface. Built in `index.qmd` (chunks `fm-*`, docx only); Quarto's own title block and TOC are off (`toc: false`); the TOC is a raw Word field (empty until Word updates fields). `reference/docx-frontmatter.lua` (replaces `docx-pagebreak-preface.lua`) drops the title block and moves the hoisted Preface heading below the TOC. `reference/reference.docx` (pandoc default plus centered `CaptionedFigure` and `ImageCaption`, and a `CoverImage` style) is the docx `reference-doc` in `_quarto.yml`; all figures in the docx are now centered. `prelim_report.qmd` docx chunk now only emits a page break and the level-1 heading "Kenai River Baseline Water Quality Monitoring: <year> Field Season Summary" (so the TOC at depth 1 lists the prelim chapter). Verified by reading the XML, not in Word. HTML not re-rendered after this change.

## Dev tips

- Purl: `knitr::purl("qaqc.qmd", output = here("qaqc_run_tmp.R"), documentation = 1)` (gitignored name), source lines before a chunk label, delete afterwards.
- Key decisions: `dat` has 26 columns (`reference/dat_contract.md`); field blanks use `Quality Control Sample-Field Blank`, suffix `FB`; `lab_qc_dat` never flows to the export; `prelim_report.qmd` reads only `output/qaqc/assessed_results.csv`, `config.yml` and reference data; activity types stay `Field Msr/Obs` and `Quality Control Field Replicate Msr/Obs`.

## Phase D: preliminary report and root cleanup (2026-12-04, not yet rendered)

- `chapters/prelim_report/prelim_report.qmd` is a chapter of the book (part "Preliminary report" in `_quarto.yml`), not a standalone project. It reads only `output/qaqc/assessed_results.csv`, `config.yml` and reference tables. The setup chunk finds the project root by walking up to `config.yml` and redefines `here()` (`here::here()` failed there). Pre-render `chapters/prelim_report/set_metadata.R` writes the generated, git-ignored `_metadata.yml` (page title with the year; docx `output-file` `{year}_preliminary_report`). Docx summary: `quarto render --profile docx --to docx` (verified 2026-12-10: cover, TOC, Preface note, prelim chapter only; render HTML first, docx last). Chapter lists live in `_quarto-html.yml` and `_quarto-docx.yml`; a bare `quarto render` builds the docx with the full HTML list. Instructions also in README step 7 and a comment block in `_quarto.yml`.
- Sections: Executive Summary (generated), Data usability statement (include of `reference/usability_statement.md` via `../../reference/`, plus Rejected-by-check and qualifier tables), Acronyms (static), Overview, Study Area, Sampling Events, Parameters, Preliminary Results (Accepted only), Threshold Comparison, Field QC (blanks, trip blanks, duplicates), Next Steps, Appendix: Project Collaborators.
- Helpers: `functions/prelim_helpers.R`. Criteria: `reference/threshold_criteria.csv` (hand-transcribed from `master_reg_limits.xlsx`; hardness cap `thresholds.hardness_max_mg_l` 400 in `config.yml`, ADEC Criteria Manual). Config block `prelim_report:` holds contact, images, AI disclosure, resources, collaborators. Images: `reference/images/` and `year_files/images/fieldwork.jpeg` (copies; originals in `other/documents/images/`).
- To do: `usability_statement.md` lists three rejection checks but the data also have "Manual flag" rejections (the table shows them); add to the text. Acronyms table is static. Relative paths in the chapter (filter `../../reference/pagebreak-h2.lua`, bib) unverified after the move. Verify docx cover XML, table widths, `@tbl-dup-fails` cross-ref.
- Root cleanup 2026-12-04: chapters moved into `chapters/` (`index.qmd` stays at root). `project_year/` now in `other/agent_context/archive/project_year_legacy/`; stale root items (old prelim html/docx, `summary.qmd`, `cover.png`, `site_libs/`, caches, `output/legacy_project_year/`) in `archive/root_cleanup_2026-12-04/` (safe to delete). `docs/` stays until Phase E. Chapter HTML now builds under `output/report/chapters/`. `README.md` still stale.

## 2026-12-05 render session (prelim report and book docx)

Decisions (user): no separate Quarto project for the prelim report; the docx is the whole book; `qaqc.qmd` content is HTML-only in docx (option 2); the book title carries the year; one TOC at level 1 (Quarto's, title block and TOC on page 1, Preface starts page 2).
- Rendering `prelim_report.qmd --to docx` builds the whole book docx (`output/report/Kenai-River-Baseline-Water-Quality-Project-Data-QA-QC-<year>.docx`). `output-file` in `_metadata.yml` never applied; removed from `set_metadata.R`.
- `set_metadata.R` (pre-render) writes the prelim `_metadata.yml` pagetitle and rewrites the `title:` line of `_quarto.yml` with the config year (one `_quarto.yml` diff per year; picked up in the same render).
- Citations: the project bibliography overrides a chapter-level one, so `_quarto.yml` lists `references.bib` and `chapters/prelim_report/references.bib`; `mccard2007` and `guerronorejuela2016` copied from the report repo bib. `@appendix_a` in `cdx_upload.qmd` replaced by plain text.
- Images: Quarto resolves paths against the document folder, so absolute paths fail in docx on Windows; use `here_rel()`.
- `qaqc.qmd`: a `docx-note` chunk (docx only) points to `https://github.com/<github_org>/<github_repo>` and the lowercase-org `github.io` Pages URL (`config.yml` `prelim_report: github_org, github_repo`; blank repo gives a plain sentence). Everything after the title is wrapped in `::: {.content-visible when-format="html"}` and the pipeline chunks still execute in docx (chosen: fresh `assessed_results.csv`, slower render).
- Example-output notice: `config.yml` `example_output: true` shows a warning callout at the top of the Preface (`index.qmd`, both formats) plus a one-line note on the docx prelim cover. Phase E: set it to `false` in the blank template and blank `github_repo`. `freeze: true` removed from `index.qmd`.
- Preface page break in docx via `reference/docx-pagebreak-preface.lua` (filter in `index.qmd`); a raw break in the heading text leaked into HTML, and the `pagebreak` shortcode landed after the heading.
- Installed `flextable` on this machine (was missing).
- Open: docx cover, table widths and `@tbl-dup-fails` unchecked visually; HTML sidebar, search and Q cross-links not tested in a browser; `usability_statement.md` still omits "Manual flag" rejections; the Preface text still says "2000 - 2025" (report repo title); `github_repo` is the placeholder `kenai-river-wqx-qaqc`; Word asks to update fields on first open (TOC field is empty until updated). A commit is due (leave regenerated `output/` out).

## Phase E leftovers (moved from AGENTS.md 2026-12-12)

Delete the stray `output/report_docx/*2025.docx`; decide whether `output/report_docx/` is git-ignored; remove the dangling comment above `register_table_printing()` in the qaqc setup chunk; `index.qmd` Preface no longer holds the example callout (it is the first chunk of `qaqc.qmd`).

## GitHub Pages publishing (2026-12-15)

Cause of the stale site: Pages was set to `main` `/docs` (last written 2026-04-22), but `_quarto.yml` renders to `output/report`. No `.github/workflows`. Chosen fix: `quarto publish gh-pages --no-render` after the HTML then docx render, and Pages source switched to branch `gh-pages` `/ (root)`. A push to `main` never updates the site. Documented in README ("Publishing the website"). User status: setup steps given, not yet confirmed done. Open: delete stale `docs/` (52 tracked files) after the switch; `output/report` is tracked in git (52 files), so decide whether to untrack it; add the publish step to Phase E (new year repos need the one-time Pages setting).

## Review notes (2026-12-12)

User is reviewing `qaqc.qmd` question by question: Q1-Q4 and Q9 edited (not rendered). Table numbering (`show_table.R`) applies to chunks labelled `qNN-name`; `cdx-file-summary` stays unnumbered (offer "Table E.1"). The Word acronym table and `chapters/acronyms.qmd` both read `reference/acronyms.csv`; open: whether to rewrite LOD/MDL wording to QAPP terms (then add a `qapp_revision_notes.md` row). Open: token use, AGENTS.md is about 10.9 KB vs the 9 KB target; trim Style Preferences if wanted.
