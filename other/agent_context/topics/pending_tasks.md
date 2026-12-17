# Pending tasks (open items only)

Rewritten 2026-12-15 at the close of Phase E. The previous full file is on branch `archive/pre-cleanup-2026-12` (`other/agent_context/archive/pending_tasks_full_2026-12-15.md`). Per-question history: `topics/qaqc_question_notes.md`; older finished items: `other/agent_context/topics/pending_tasks_done.md` on the archive branch.

## State

Phases A-E are done. Q1-Q42 are written and the template renders end to end through `render_example()` (verified 2026-12-15: all `output/cdx/` and `output/qaqc/` CSVs byte-identical to the previous render; docx not diffed, neither report opened in a browser or Word). The root template is blank (config, `year_files/`, no `data/<year>/`) and `example_2025/` holds the filled-in example. Decisions: `output/` (report, report_docx, cdx, qaqc) stays tracked; each year repo publishes its own Pages site from `gh-pages`; `data/<year>/` stays tracked.

## Waiting on the user

1. Commit (leave `output/` out): `check_config.R` and tests, README, `example_2025/README.md`, `intro.qmd`, deleted legacy `output/` files, `AGENTS.md`, `pending_tasks.md`, archive files.
2. Manual fresh-copy test (user chose to do this by hand): copy or "Use this template" into a new folder, confirm a render stops with the `check_config()` list, and follow the README checklist with `example_2025/` values to see nothing refers to a missing file.
3. Mark the repo as a GitHub template (Settings, "Template repository").
4. First Pages publish: `render_example(publish = TRUE)`; one-time Pages source is branch `gh-pages`, `/ (root)` (not confirmed done).
5. Visual checks never done: HTML in a browser (sidebar, search, Q cross-links, table captions), docx in Word (cover, table widths, `@tbl-dup-fails`, TOC field update).
6. Historical 2014-2024 scan (read-only gap table by year); user arranges `data/<year>/` and says when ready. 2014-2018 PDF reconcile Decision 2 (`topics/pdf_extraction.md`). Ask SGS about LLQC limits, LOD 0.75 x LOQ vs 1/2, blank criterion.
7. Continue the `qaqc.qmd` review the user started: Q1-Q4 and Q9 done, Q5+ next.

## Open code and doc items

- Helper to compare `reference/baseline_sites.csv` with the WQP station list (README step 3 refresh bullet does this by hand).
- `check_config()` warnings (stale `sites$verified_date`, `wqx$domain_download_date`) appear only in the render console, not in the report.
- `check_config()` does not catch stale values in `sgs$trip_blank_sites` (kept as a default; ingest stops on an unmapped label).
- Check the README step 3 sub-bullet renders indented on GitHub.
- Year-repo hygiene: README step 2 tells the user to delete the example outputs; consider a helper or `check_config()` warning if `output/` files are older than `data/<year>/`.
- Trial WQX import questions: blank non-detect value with unit, `Practical Quantitation Limit`, mixed-case units, `Limit of Quantitation` vs `Lower Quantitation Limit`, free-form `QCF` qualifier, blank Top/Bottom depth; older years' YSI parameter name (`Specific Conductivity` vs `Conductivity`); Method Speciation (`as P`, `as N`) blank; Sample Collection Method ID blank; xylene total >= isomers check; `Hach` as `lab_name` for turbidity.
- Possibly rewrite LOD/MDL wording to QAPP terms (then add a `qapp_revision_notes.md` row).
- (Resolved 2026-12-17: `cdx_upload_history/` removed from the template; EPA submission records live only in year repos.)
- `example_2025/` GitHub URL in its README was inferred from the report repo's organization; confirm it.

## Report-repo tasks (tracked in `kenai-river-wqx`)

Outdated note in appendix_a, re-run 2021 with this template, 2021 WQP verification, trend rollout, characteristic name audit, CALM counts, `review_needed` in `master_reg_limits.xlsx`. The report repo keeps its own ingest/format copies (`functions/appendix_a_scripts/`); relation to `functions/` undecided.

## Dev tips

- Purl: `knitr::purl("chapters/qaqc.qmd", output = here("qaqc_run_tmp.R"), documentation = 1)` (gitignored name), source lines before a chunk label, delete afterwards.
- `dat` has 26 columns (`reference/dat_contract.md`); field blanks use `Quality Control Sample-Field Blank`, suffix `FB`; `lab_qc_dat` never flows to the export; `prelim_report.qmd` reads only `output/qaqc/assessed_results.csv`, `config.yml` and reference data; activity types stay `Field Msr/Obs` and `Quality Control Field Replicate Msr/Obs`.
- Table numbering (`functions/show_table.R`) applies to chunks labelled `qNN-name`; the Word and HTML acronym tables both read `reference/acronyms.csv`.
- Phase D/docx design notes (prelim chapter structure, front matter, `set_metadata.R`, Preface callout) are in `other/agent_context/archive/pending_tasks_full_2026-12-15.md` on branch `archive/pre-cleanup-2026-12`.
