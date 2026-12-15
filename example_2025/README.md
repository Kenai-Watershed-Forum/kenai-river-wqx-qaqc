# Example: 2025 test fixture

A complete, working set of inputs for the 2025 project year. It shows what a filled-in `config.yml`, `year_files/` and `data/<year>/` look like, and it lets you check that the pipeline runs before you use your own data.

Contents (same layout as the repo root):

- `config.yml`: the 2025 year configuration.
- `year_files/`: flag decisions, planned samples workbook, sampled locations, unit-scale review, fieldwork photo.
- `data/2025/`: only the raw lab spreadsheets that `config.yml` references (SGS, SWWTP fecal coliform and TSS, YSI). Lab PDFs, chains of custody and `.mdb` files are not included.

To reproduce the example render in a scratch copy of the template, copy `config.yml` and `year_files/` to the repo root, copy `data/2025/` into `data/`, then render as described in the root README. Do not mix example files into a real year's repo.

The full original 2025 working set (all raw files and outputs) is in the git history of the original `kenai-river-wqx-qaqc` repository (https://github.com/Kenai-Watershed-Forum/kenai-river-wqx-qaqc), at commit `6ea0ae3`. Repos created from the template do not carry that history. To recover the raw files, clone the original repo and run `git checkout 6ea0ae3 -- data/2025`.
