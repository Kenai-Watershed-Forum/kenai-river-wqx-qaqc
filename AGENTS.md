# Kenai River WQX QAQC: Project Memory (core)

Core memory loads every session; keep it short (target 11 KB, now about 10 KB). Details live in `other/agent_context/topics/` (read the relevant file on demand, see "Topic index"). Put new detail in a topic file, not here; put test-fixture counts and validation narratives in topic files or the session log. Pre-trim copy: `other/agent_context/archive/AGENTS_2026-12-02_pre-trim.md`.

## Next steps (updated 2026-12-04)

Phase D draft is written (2026-12-04): `chapters/prelim_report/prelim_report.qmd` is a book chapter; chapters moved to `chapters/`; legacy `project_year/` archived under `other/agent_context/archive/`. NEXT: the user runs a full `quarto render` and we fix path or layout errors (an include path was already fixed; the filter path and docx cover are unverified). Details: `topics/pending_tasks.md` section "Phase D". Items 1 and 4 below are partly superseded: `project_year/` and `output/legacy_project_year/` are already archived, not pending removal.

Read `topics/pending_tasks.md` first (section "Status snapshot moved from AGENTS.md" has the full status, decisions and open items).

1. Phase C (`qaqc.qmd`): all questions Q1-Q42 are now written and no `eval: false` chunks remain (Q10-Q16 on 2026-12-04: Q10-Q15 manual prompts, Q16 scripted from `export_dat` in-situ rows; Q21 now lab-only and robust to zero rejections; Q22 has a field meter model table `q22-meters`). NOT yet rendered end to end: Q1-Q16, Q22 meters and Q42 (2025 flag decisions are in `year_files/2025_data_flag_decisions.csv`, so the Q42 gate should pass). NEXT: the user renders `qaqc.qmd` (Q6-Q9 and Q16 need a full render: they use `q06_in_situ` from Q6, a character vector of method IDs, and `q04_sites_ref` from Q4) and we fix errors; then remove `project_year/` and `output/legacy_project_year/` (draft complete), then Phase D. Check in the render: Q6 samples table, Q9 grid, sticky table header, docx tables, Q4 source columns. Q5, Q10-Q15 are manual only (scans or records not in the data; instrument IDs are not recorded consistently). Q6-Q9 are partially scripted (`functions/check_coc_reference.R`, `check_lab_supporting_info.R`, `check_site_times.R`). Q17 needs no meter model (hold time and preservation only). Lab documents are in `reference/lab_docs/` and linked in Q8. A commit is due (leave regenerated `output/` CSVs out).
2. Open: trial WQX import to confirm blank non-detect values with units, `Practical Quantitation Limit`, and mixed-case units; older years' YSI Parameter name (`Specific Conductivity` vs `Conductivity`) to be assessed in the historical scan. `year_files/sampled_locations.csv` exists only on the other computer (add, commit, push it there). The CDX step is skipped here (`data/wqx_downloads/` is empty), so `results_activities.csv`, `project.csv`, `station.csv` and the intermediate CSVs are STALE: do not upload.
3. Waiting on the user: historical 2014-2024 data scan (prompt for it), CDX lessons step 3 remainder, 2014-2018 PDF reconcile Decision 2 (`topics/pdf_extraction.md`), WQX trial import questions.
4. Where we interpolate from the QAPP, say so in the report text and add a row to `topics/qapp_revision_notes.md`. Remove `project_year/` and `output/legacy_project_year/` as soon as the `qaqc.qmd` complete draft renders (user decision 2026-12-03); until then keep them as a porting reference. Phase E: delete `year_files/2025_q42_decision_draft.csv` only when converting to the blank template (user decision 2026-12-04; do not delete earlier).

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
| `topics/pending_tasks.md` | Start of every session and after a compact: status, open questions, agreed order |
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
- Lessons learned: each year repo keeps `other/agent_context/lessons_learned/{year}_lessons_learned.md`; when the user points to one, follow `lessons_learned/README.md` to triage and apply it to the template.
