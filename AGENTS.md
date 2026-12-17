# Kenai River WQX QAQC: Project Memory (core)

Core memory loads every session; keep it near 9 KB. Details live in `other/agent_context/topics/` (read on demand, see "Topic index"). Put new detail, test-fixture counts and validation narratives in a topic file, never here. Finished work goes to `topics/qaqc_question_notes.md`. Older material (plans, session logs, AGENTS.md snapshots, 2023 files, past CDX upload records) lives only on git branch `archive/pre-cleanup-2026-12`; do not read it unless asked.

## Which repo am I in?

- **Template repo** (`kenai-river-wqx-qaqc`): root `config.yml` has `year: ~` (blank on purpose). Work here improves the template; test with `render_example()`.
- **Year repo** (created from the template with "Use this template"): `year:` is set and `data/<year>/` holds raw lab files. Work here runs one year. Follow the README "New-year checklist". Fix intake problems in the code and log workarounds in `other/agent_context/lessons_learned/{year}_lessons_learned.md`.

A year repo starts with the template's example outputs (`output/`, 2025 example) and `example_2025/`; the README checklist says to delete the stale outputs before the first render, so never treat them as the year's results.

## Purpose and flow

Kenai Watershed Forum (KWF) Baseline Water Quality Monitoring. This repo is a **single-year template**: one year's raw lab files go through ingestion, 42 QA/QC questions (`chapters/qaqc.qmd`, Q1-Q42), WQX formatting, CDX export (`output/cdx/`) and a preliminary report (`chapters/prelim_report/`). The standalone report repo `kenai-river-wqx` (https://github.com/Kenai-Watershed-Forum/kenai-river-wqx) holds multi-year trends and reads EPA's Water Quality Portal (WQP); its `chapters/appendix_a.qmd` is the canonical text of the 42 questions.

Flow: this repo submits to EPA WQX via CDX, EPA publishes to WQP, the report repo reads WQP; ADEC reads WQP (`topics/adec_and_docs.md`). After a year is uploaded as "Final", also fill out ADEC's Integrated Report form (README step 9). EPA submission records (Import Logs, upload files) are kept only in each year repo, not in the template.

## Layout

```
config.yml        Year settings; blank in the template (comments show each field's format); check_config() validates it
data/<year>/      Raw lab files, TRACKED in git (never add data/* to .gitignore; only data/wqx_downloads/, an optional WQP cache, is ignored)
year_files/       Year inputs: planned_samples.xlsx, sampled_locations.csv, unit_scale_reviewed.csv, _TEMPLATE_data_flag_decisions.csv, images/
functions/        ingest_*.R, format_wqx.R, apply_qaqc_flags.R, generate_cdx_export.R, check_*.R, show_table.R, prelim_helpers.R, pdf_extract/
reference/        dat_contract.md, wqx_templates/, wqx_domains/, baseline_sites.csv, wqx_station_snapshot.csv, thresholds, acronyms.csv, docx helpers, qapp_and_sops/ (QAPP v3 PDF, SOPs, DL/LOD/LOQ guidance)
chapters/         qaqc.qmd (pipeline + report), cdx_upload.qmd, intro.qmd, acronyms.qmd, references.qmd, prelim_report/
output/           cdx/ (upload files), qaqc/ (assessed_results.csv, tables/), intermediate/, report/ (HTML), report_docx/ (Word); all TRACKED
example_2025/     Filled-in example (config, year_files, 7 lab spreadsheets); README says how to recover the full 2025 set (commit 6ea0ae3)
render_example.R  render_example(publish = FALSE, force = FALSE) swaps the example in, renders HTML then docx, restores the blanks
tests/            testthat (run `testthat::test_dir("tests")`)
other/            agent_context/ (topics/, lessons_learned/), documents/ (md/, images/, wqx_documents/)
```

Render from `executeCode` with `system2("quarto", ...)`: `--to html` first, then `--profile docx --to docx` (the docx step copies the Word file into `output/report/`; an HTML render clears that folder). Details: README step 6. Pages: `quarto publish gh-pages --no-render` (README "Publishing the website"); a push never updates the site. Governance PDFs stay in the report repo; text versions are in `other/documents/md/`. WQX Web import walkthrough: `cdx_upload.qmd`.

## ID rule

Never include the `KENAI_WQX-` prefix in any ID column (WQX Web prepends it; WQP downloads already include it). Upload files use bare IDs: Location ID `10000002`; Activity ID `{site_code}-{date}-{abbrev}[-DUP/-Blank]`. `format_wqx.R` builds the IDs once; `check_cdx_ids()` stops the export on any violation. Detail: `topics/lookups_and_ids.md`.

## Topic index (read on demand)

| File | Read when |
|----|----|
| `topics/pending_tasks.md` | Start of a template-repo session and after a compact: open items |
| `topics/qaqc_question_notes.md` | Editing a specific Q (grep its number): functions, decisions, build history |
| `topics/ingest_and_contract.md` | Ingest functions, `check_dat_contract`, `format_wqx.R`, `apply_qaqc_flags.R`, units rules |
| `topics/lookups_and_ids.md` | Lookup sheets, the 22 location IDs, ID guard history |
| `topics/known_issues.md` | Known issues, Q numbering and wording |
| `topics/qapp_revision_notes.md` | Porting any QAPP-based question; every QAPP interpolation gets a row |
| `topics/adec_and_docs.md` | ADEC/Integrated Report context, book and docs |
| `topics/pdf_extraction.md` | PDF extraction, 2014-2018 reconcile |
| `lessons_learned/README.md` | User points to a `{year}_lessons_learned.md` to apply to the template |

## Style Preferences

- Git: never commit or push; the user does it. Remind the user when a commit is due (finished Qs or cleanups; leave regenerated `output/` out unless asked).
- Token use: suggest the `explore` subagent for broad discovery and `/compact` or a fresh session after each finished Q.
- Year-agnostic everywhere (code, report prose, MANUAL lines, suggestions, design examples): never write findings, values, sites, row counts or fixes from the 2025 example data into `qaqc.qmd` text, proposals or tests as expectations; label 2025 numbers as example results. Use invented examples (2030 values). Checks test structure and rules.
- Approval of a design is the go-ahead to write it. Before implementing code, explain what it does and why, and wait for confirmation. Present decisions one at a time. Work through the QA/QC questions in numeric order, including manual ones.
- No em-dashes; use a colon, comma, semicolon or parentheses. Minimal AI-writing tropes. Do not interpret trends in text.
- All ingest scripts emit `mg/L`. Pipes: base `|>` only; no magrittr. Corrections to hand-entered data go in a separate `<name>_corrected.xlsx` beside the original (changes shaded, logged on a `corrections_log` sheet); never modify the original.
- Line endings: all text files LF (`.gitattributes`, `.editorconfig`). If a multi-line `edit` fails, check for CRs (`git ls-files --eol`).
- Tool quirks: Python or R patch scripts written through `bash` lose doubled backslashes (use `edit` for regex text or `[0-9]` classes). `quarto render` and some bash commands fail with "Operation not permitted"; do not set `dangerouslyDisableSandbox`; run R from `executeCode`, use the edit tools, or ask the user to render. `test_file()` can leave `tests/_problems/` or `testthat-problems.rds`; `unlink()` them. In testthat or readxl from the R session use `reporter = "silent"` and `as.data.frame(results)`.
- After each `chapters/qaqc.qmd` edit, check its first 5 lines (the `edit` tool has misplaced multi-line insertions at the top, breaking the YAML). For bulk replacement, splice by line index from R (`readLines`, `writeLines(sep = "\n")`), never `strsplit`; verify fences pair, labels are unique, chunks parse; diff against `git show HEAD:chapters/qaqc.qmd`; back up to the scratch dir first.
- QAPP interpolations: say so in the report text and add a row to `topics/qapp_revision_notes.md`.
- Lessons learned (year repos only; never remind in the template repo): offer to add an entry for any workaround, unanticipated decision or WQX/CDX surprise (create from `_TEMPLATE_lessons_learned.md` if missing); when the CDX upload is verified or the year is done, remind the user to finish, commit and apply it in the template repo.
