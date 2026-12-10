# Kenai River WQX QAQC: Project Memory (core)

Core memory loads every session; keep it near 9 KB. Details live in `other/agent_context/topics/` (read on demand, see "Topic index"). Put new detail, test-fixture counts and validation narratives in a topic file, never here. Finished work goes to `topics/qaqc_question_notes.md` or `archive/`; do not read `archive/` unless asked.

## Next steps (updated 2026-12-10)

Phases A, B, C done (`chapters/qaqc.qmd` Q1-Q42 and Part E render clean end to end, 2026-12-10); D (`chapters/prelim_report/prelim_report.qmd`, HTML and docx, docx confirmed in Word) in review; E blanks the template and is NEXT. Render from `executeCode` via `system2("quarto", ...)`: `--to html` (default profile, full book) and `--profile docx --to docx` (standalone summary: cover, TOC to level 2, prelim report, References; chapter lists in `_quarto-html.yml` and `_quarto-docx.yml`; also in README step 7 and atop `_quarto.yml`). Render the wanted format LAST (each render clears the other's output). `reference/docx_postprocess.R` (project `post-render`) keeps captioned docx tables on one page; docx front matter is built in `index.qmd` with `reference/docx-frontmatter.lua` and `reference/reference.docx`. Done 2026-12-10: `config.yml` keys ordered by first use in the report; usability statement now covers holding-time and manual-flag rejections; Preface link to the long-term report reads `prelim_report.comprehensive_report_title` and `_url` from `config.yml`; `chapters/cdx_upload.qmd` made year-agnostic (2021 section removed, QAPP file name from `cdx.qapp_filename`, `year` from config). Acronyms table stays static by decision. NEXT: commit (leave regenerated `output/` CSVs out; changed since last commit: `config.yml`, `index.qmd`, `reference/usability_statement.md`, `chapters/cdx_upload.qmd`; re-render HTML to check the Preface link and cdx chapter first), then Phase E design starting with the blank `config.yml` (checklist in `topics/pending_tasks.md`; decide whether `other/documents/cdx_upload_history/2026-10-20_doubled_station_cleanup/` stays in the template). CDX outputs are STALE (step skipped here): do not upload. Read `topics/pending_tasks.md` first. Where we interpolate from the QAPP, say so in the report text and add a row to `topics/qapp_revision_notes.md`.

## Repo Relationship and Purpose

Two repos form the Kenai River Baseline Water Quality Monitoring pipeline (Kenai Watershed Forum, KWF):

- **`kenai-river-wqx-qaqc`** (this repo): a **single-year template**. It takes one project year's raw lab files through ingestion, QA/QC, WQX formatting and CDX export, and produces a draft (preliminary) report. It repeats the process that `appendix_a` documents in the report repo.
- **`kenai-river-wqx`** (report repo, https://github.com/Kenai-Watershed-Forum/kenai-river-wqx, active and standalone): a Quarto book on long-term trends, reading EPA's Water Quality Portal (WQP). Its `chapters/appendix_a.qmd` is the canonical text for the 42 QA/QC questions.

Flow: this repo submits to EPA WQX via CDX, EPA publishes to WQP, the report repo reads WQP. ADEC accesses the data from WQP (`topics/adec_and_docs.md`). `other/agent_context/session_log.md` is auto-synced from the report repo; edit it only from there. Design record: `other/agent_context/plans/2026-10-28-qaqc-repo-as-parameterized-template.md` (its archive/fetch content is out of date).

## Working Model

**This repo is being built into a blank, robust template that works for any year.** For each year the user copies the template into a **new GitHub repo** and puts only that year's raw lab files in `data/<year>/`. 2025 is the test fixture.

- Function code contains nothing year-specific. Year-specific values live only in `config.yml`, `year_files/` and reference tables.
- At the end (Phase E), 2025 data and outputs are removed, the repo becomes a GitHub template, and a trimmed example folder stays. Legacy `project_year/`, `output/legacy_project_year/` and the other years under `data/` are removed; `README.md` is rewritten as a copy-the-template checklist.
- Phases: A contract/layout (largely done), B ingest (done), C `qaqc.qmd` (in progress), D `chapters/prelim_report/prelim_report.qmd` (draft written; reads only `output/qaqc/assessed_results.csv`, `config.yml`, reference data), E blank the template. Detail in `topics/pending_tasks.md`.

## ID rule

Never include the `KENAI_WQX-` prefix in any ID column (WQX Web prepends it; WQP downloads already include it). Upload files use bare IDs: Location ID `10000002`; Activity ID `{site_code}-{date}-{abbrev}[-DUP/-Blank]`. `format_wqx.R` builds the IDs once; `check_cdx_ids()` stops the export on any violation. Detail: `topics/lookups_and_ids.md`.

## Current Layout

```
kenai-river-wqx-qaqc/
├── config.yml        # Year settings (dates, lab files, FC/TSS run/receipt, qc, wqx, cdx, completeness)
├── data/             # Raw lab files: data/<year>/ (2025 fixture plus 2014-2024), wqx_downloads/, legacy/
├── functions/        # ingest_*.R, format_wqx.R, apply_qaqc_flags.R, generate_cdx_export.R, check_*.R (incl. check_methods, check_sampling_plan, check_blanks), planned_samples.R, plausible_ranges.R, pdf_extract/
├── reference/        # dat_contract.md, wqx_templates/, wqx_domains/, baseline_sites.csv, plausible_ranges.csv, qapp_methods.csv, master_reg_limits.xlsx
├── year_files/       # Working-year inputs: flag decisions, planned_samples.xlsx, sampled_locations.csv, AWQMS file
├── output/           # Working-year outputs: cdx/ (upload files), qaqc/ (assessed_results, lab_qc_assessed, q28 table), intermediate/, report/ (book; chapter HTML under report/chapters/)
├── index.qmd         # Book home page (kept at the root: Quarto books need it there)
├── chapters/         # Book chapters: qaqc.qmd (pipeline and QA/QC report), cdx_upload.qmd, intro.qmd, references.qmd, prelim_report/ (preliminary report chapter, its own bib and set_metadata.R pre-render)
├── other/            # agent_context/ (topics/, plans/, archive/), documents/, misc/ (stale, do not edit), (input/ removed 2026-12-03)
├── tests/            # testthat files
└── README.md         # STALE
```

Governance PDFs stay in the report repo; text versions are in `other/documents/md/`. WQX Web import walkthrough: `cdx_upload.qmd`; working config `other/documents/EPA_WQX_templates/cdx_import_config_results_activities_20261028.cfg`.

## Topic index (read on demand)

| File | Read when |
|----|----|
| `topics/pending_tasks.md` | Start of every session and after a compact: active status, open questions, Phase E checklist |
| `topics/qaqc_question_notes.md` | Editing a specific Q (grep its number): functions, decisions, build history |
| `topics/pending_tasks_done.md` | History of a finished item |
| `topics/ingest_and_contract.md` | Ingest functions, `check_dat_contract`, `format_wqx.R`, `apply_qaqc_flags.R`, units rules, CDX lessons plan |
| `topics/pdf_extraction.md` | PDF extraction, 2014-2018 reconcile and its open decisions |
| `topics/lookups_and_ids.md` | Lookup sheets, the 22 location IDs, ID guard history |
| `topics/adec_and_docs.md` | ADEC/Integrated Report context, README checklist plan, book and docs |
| `topics/known_issues.md` | Known issues, QA/QC question numbering and wording |
| `topics/qapp_revision_notes.md` | Porting any QAPP-based question; every QAPP interpolation gets a row |
| `archive/legacy_2025qmd.md` | Only when reading the old inline `2025.qmd` or `2023.qmd` |

## Style Preferences

- Git: never commit or push; the user does it manually. Remind the user when a commit is due (after finished Qs or cleanups).
- Token use: suggest the `explore` subagent for broad file or data discovery, and `/compact` or a fresh session after each finished Q. Do not read `archive/` or `session_log*.md` unless asked.
- Never record or code row counts, site counts or other 2025 values as expectations; label 2025 numbers as test-fixture results. Checks test structure and rules.
- Year-agnostic everywhere, including report prose, MANUAL lines, suggestions and design examples: never write findings, values, sites or fixes from the 2025 (or 2021) data into `qaqc.qmd` text or proposals. MANUAL lines are generic prompts. Use invented examples when illustrating a design.
- Sandbox: `quarto render` and some bash commands can fail with "Operation not permitted"; do not set `dangerouslyDisableSandbox` (auto mode blocks it). Use the edit tools, run R from `executeCode`, or ask the user to render.
- Do not propose extra next steps when the user says they are about to run `/savememory` or `/compact`.
- Approval of a design is the go-ahead to write it. Before implementing code, explain what it does and why, and wait for confirmation. Present decisions one at a time.
- Work through the QA/QC questions in numeric order, none skipped, including manual ones (MANUAL prompt). Everything stays year-agnostic.
- No em-dashes; use a colon, comma, semicolon or parentheses. Minimal AI-writing tropes. Do not interpret trends in text. No conversation-title markup in `/compact` summaries.
- All ingest scripts emit `mg/L` (WQX capitalization). Pipes: base `|>` only; no magrittr.
- Line endings: all text files are LF (`.gitattributes`, `.editorconfig`). If an edit fails on a multi-line match, check for CRs (`git ls-files --eol`).
- testthat or readxl from the R session: `reporter = "silent"` and `as.data.frame(results)`.
- After each `qaqc.qmd` edit, check `head -5 qaqc.qmd`. The `edit` tool has misplaced multi-line insertions at the top of the file twice (YAML broken); to replace a stub chunk, rewrite by line index from R (`readLines`, splice, `writeLines(sep = "\n")` on a `wb` connection) and verify chunk fences pair, labels are unique and each chunk parses. Never `strsplit` lines (an empty line vanishes; this once dropped every blank line), and compare against `git show HEAD:qaqc.qmd` after a bulk edit. The user renders (`quarto render qaqc.qmd`); bash cannot. Back up to the scratch dir before any bulk deletion.
- `test_file()` can leave `tests/_problems/` or `testthat-problems.rds` after a failure; delete them with `unlink()` from R.
- Corrections to hand-entered data go in a separate `<name>_corrected.xlsx` beside the original (changes shaded, logged on a `corrections_log` sheet); never modify the original.
- Lessons learned: each year repo keeps `other/agent_context/lessons_learned/{year}_lessons_learned.md`; when the user points to one, follow `lessons_learned/README.md` to triage and apply it to the template. In a year repo: when a workaround, unanticipated decision or WQX/CDX surprise comes up, offer to add an entry to that file (create it from `_TEMPLATE_lessons_learned.md` if missing). When the CDX upload is verified or the user says the year is done, remind them to finish the file, commit it, and apply it in the main template repo (`qaqc.qmd` Part E checks the file). Never remind about this in the template repo itself.
