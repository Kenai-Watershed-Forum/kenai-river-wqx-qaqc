# Kenai River WQX QAQC: Project Memory (core)

Core memory loads every session; keep it near 9 KB. Details live in `other/agent_context/topics/` (read on demand, see "Topic index"). Put new detail, test-fixture counts and validation narratives in a topic file, never here. Finished work goes to `topics/qaqc_question_notes.md` or `archive/`; do not read `archive/` unless asked.

## Phase E progress (2026-12-15, supersedes the "Next steps" text below where it conflicts)

DONE: `example_2025/` (config, year_files, referenced lab spreadsheets, README); root `config.yml` blank with format-example comments (tests in `tests/test_check_config.R`); root `year_files/` blank (`_TEMPLATE_data_flag_decisions.csv` header-only, regenerated `planned_samples.xlsx`); `data/2014-2024`, `data/legacy`, `docs/` and root `data/2025` removed (recoverable from git commit `6ea0ae3`); `render_example.R` (`render_example()` swaps example_2025 in, renders HTML then docx, restores blanks; verified byte-identical outputs with no root data); README rewritten as a copy-the-template checklist; lessons-learned step handled (year repos create `{year}_lessons_learned.md` per README step 5; the `lessons-learned-check` chunk and this file's rule stay). REMAINING: untrack `output/report` (52 tracked files) or decide to keep, remove the 2025 `output/` files from the blank template state (decide: example outputs stay for the published site), mark the repo as a GitHub template, test a fresh copy, `sites$verified_date`/`wqx$domain_download_date` staleness, first Pages publish via `render_example(publish = TRUE)`, README `Next steps` cleanup in `topics/pending_tasks.md`.

## Next steps (updated 2026-12-11)

Phases A-C done (`chapters/qaqc.qmd` Q1-Q42); D (`chapters/prelim_report/prelim_report.qmd`) in review; E (blank the template) is NEXT. Render from `executeCode` via `system2("quarto", ...)`: `--to html` (to `output/report/`) then `--profile docx --to docx` (to `output/report_docx/`; HTML first, because `docx_postprocess.R` copies the docx into `output/report/` for the sidebar Word icon and an HTML render clears that folder). Render details: `topics/pending_tasks.md`, README step 7.

2026-12-11/12 work is UNCOMMITTED and not re-rendered clean: Word icon, CDX step without WQP downloads, example callout now the first chunk of `qaqc.qmd`, logo via `margin-header` in `_quarto.yml`, new `chapters/acronyms.qmd` (HTML only, after `intro.qmd`; list shared with the docx in `reference/acronyms.csv`), numbered table captions (`functions/show_table.R`: Table N.k, files `qNN.k-name.csv`; empty tables print only "No rows.", no number or CSV), Q1/Q2/Q4/Q9 text edits (Q9 stage table folded in `<details>`). NEXT: re-render HTML then docx, fix any export-step error, check the new table captions, regenerated `output/cdx/` and `output/qaqc/tables/`, commit (leave `output/` out; add `reference/wqx_station_snapshot.csv`, `reference/acronyms.csv`, `tests/test_station_snapshot.R`, `reference/wqx_templates/wqx_column_template.xlsx`, `other/documents/images/KWF_logo_resized.png`, `chapters/acronyms.qmd`), then continue the Q5+ review the user started (Q1-Q4, Q9 done), then Phase E starting with the blank `config.yml`. Read `topics/pending_tasks.md` first (Phase E leftovers and QAPP-interpolation rule are there).

## Repo Relationship and Purpose

Two repos form the Kenai River Baseline Water Quality Monitoring pipeline (Kenai Watershed Forum, KWF):

- **`kenai-river-wqx-qaqc`** (this repo): a **single-year template**. It takes one project year's raw lab files through ingestion, QA/QC, WQX formatting and CDX export, and produces a draft (preliminary) report. It repeats the process that `appendix_a` documents in the report repo.
- **`kenai-river-wqx`** (report repo, https://github.com/Kenai-Watershed-Forum/kenai-river-wqx, active and standalone): a Quarto book on long-term trends, reading EPA's Water Quality Portal (WQP). Its `chapters/appendix_a.qmd` is the canonical text for the 42 QA/QC questions.

Flow: this repo submits to EPA WQX via CDX, EPA publishes to WQP, the report repo reads WQP. ADEC accesses the data from WQP (`topics/adec_and_docs.md`); once a year is uploaded as "Final", also fill out ADEC's Integrated Report online form, required alongside the WQX submission (2028 cycle: https://form.jotform.com/263226891906162, deadline 2027-02-05; form may change per cycle). `other/agent_context/session_log.md` is auto-synced from the report repo; edit it only from there. Design record: `other/agent_context/plans/2026-10-28-qaqc-repo-as-parameterized-template.md` (its archive/fetch content is out of date).

## Working Model

**This repo is being built into a blank, robust template that works for any year.** For each year the user copies the template into a **new GitHub repo** and puts only that year's raw lab files in `data/<year>/`, which stay TRACKED in git (user decision: never add `data/*` to `.gitignore`; only `data/wqx_downloads/`, an optional WQP cache, is ignored). 2025 is the test fixture.

- Function code contains nothing year-specific. Year-specific values live only in `config.yml`, `year_files/` and reference tables.
- At the end (Phase E), 2025 data and outputs are removed, the repo becomes a GitHub template, and a trimmed example folder stays. Legacy `project_year/`, `output/legacy_project_year/`, `data/legacy/` and the other years under `data/` are removed or archived; `README.md` is rewritten as a copy-the-template checklist.
- Phases: A contract/layout (largely done), B ingest (done), C `qaqc.qmd` (in progress), D `chapters/prelim_report/prelim_report.qmd` (draft written; reads only `output/qaqc/assessed_results.csv`, `config.yml`, reference data), E blank the template. Detail in `topics/pending_tasks.md`.

## ID rule

Never include the `KENAI_WQX-` prefix in any ID column (WQX Web prepends it; WQP downloads already include it). Upload files use bare IDs: Location ID `10000002`; Activity ID `{site_code}-{date}-{abbrev}[-DUP/-Blank]`. `format_wqx.R` builds the IDs once; `check_cdx_ids()` stops the export on any violation. Detail: `topics/lookups_and_ids.md`.

## Current Layout

```
kenai-river-wqx-qaqc/
├── config.yml        # Year settings (dates, lab files, FC/TSS run/receipt, qc, wqx, cdx, completeness)
├── data/             # Raw lab files: data/<year>/ (2025 fixture plus 2014-2024), wqx_downloads/, legacy/
├── functions/        # ingest_*.R, format_wqx.R, apply_qaqc_flags.R, generate_cdx_export.R, check_*.R (incl. check_methods, check_sampling_plan, check_blanks), planned_samples.R, plausible_ranges.R, pdf_extract/
├── reference/        # dat_contract.md, wqx_templates/ (incl. wqx_column_template.xlsx), wqx_domains/, baseline_sites.csv, wqx_station_snapshot.csv (committed WQX station list used for `station.csv`), plausible_ranges.csv, qapp_methods.csv, master_reg_limits.xlsx
├── year_files/       # Working-year inputs: flag decisions, planned_samples.xlsx, sampled_locations.csv
├── output/           # Working-year outputs: cdx/ (upload files), qaqc/ (assessed_results, lab_qc_assessed, q28 table), intermediate/, report/ (HTML book), report_docx/ (Word summary)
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
- Tool quirk: Python or R patch scripts written through `bash` lose doubled backslashes (`\d` becomes `\d`); use the `edit` tool for regex text or `[0-9]` classes.
- Sandbox: `quarto render` and some bash commands can fail with "Operation not permitted"; do not set `dangerouslyDisableSandbox` (auto mode blocks it). Use the edit tools, run R from `executeCode`, or ask the user to render.
- Do not propose extra next steps when the user says they are about to run `/savememory` or `/compact`.
- Approval of a design is the go-ahead to write it. Before implementing code, explain what it does and why, and wait for confirmation. Present decisions one at a time.
- Work through the QA/QC questions in numeric order, none skipped, including manual ones (MANUAL prompt). Everything stays year-agnostic.
- No em-dashes; use a colon, comma, semicolon or parentheses. Minimal AI-writing tropes. Do not interpret trends in text. No conversation-title markup in `/compact` summaries.
- All ingest scripts emit `mg/L` (WQX capitalization). Pipes: base `|>` only; no magrittr.
- Line endings: all text files are LF (`.gitattributes`, `.editorconfig`). If an edit fails on a multi-line match, check for CRs (`git ls-files --eol`).
- testthat or readxl from the R session: `reporter = "silent"` and `as.data.frame(results)`.
- After each `chapters/qaqc.qmd` edit, check its first 5 lines: the `edit` tool has misplaced multi-line insertions at the top (YAML broken). For bulk or stub-chunk replacement, splice by line index from R (`readLines`, `writeLines(sep = "\n")`), never `strsplit` (drops blank lines), then verify fences pair, labels are unique, chunks parse, and diff against `git show HEAD:chapters/qaqc.qmd`. Back up to the scratch dir before any bulk deletion.
- `test_file()` can leave `tests/_problems/` or `testthat-problems.rds` after a failure; delete them with `unlink()` from R.
- Corrections to hand-entered data go in a separate `<name>_corrected.xlsx` beside the original (changes shaded, logged on a `corrections_log` sheet); never modify the original.
- Lessons learned: each year repo keeps `other/agent_context/lessons_learned/{year}_lessons_learned.md`; when the user points to one, follow `lessons_learned/README.md` to triage and apply it to the template. In a year repo, offer to add an entry for any workaround, unanticipated decision or WQX/CDX surprise (create from `_TEMPLATE_lessons_learned.md` if missing); when the CDX upload is verified or the year is done, remind the user to finish, commit and apply it in the template repo. Never remind about this in the template repo itself.
