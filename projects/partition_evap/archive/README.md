# Archived ET agreement scripts

These scripts are preserved for provenance and are excluded from both current
runners. They retain their original contents, including historical source paths;
they are not maintained as standalone entrypoints.

| Folder | Contents |
| --- | --- |
| `legacy_root/` | Superseded root analyses, duplicate preparation and diagnostics |
| `figures/` | Original figure/preparation scripts replaced by the current workflow |
| `tables/` | Unused table scripts reading the original analysis outputs |
| `dev/` | Old development experiments and superseded comparison drafts |
| `validation/` | Historical checks for old scripts and an unrelated precipitation check |

Older files already stored directly in this archive remain in place.
`relocation_manifest.csv` records each newly archived file's original location,
archive location and SHA-256 hash. Every moved file was checked byte-for-byte.

Current code is in `../analysis/`, `../figures_manuscript/`, and the two retained
exploratory scripts in `../dev/`. The project root retains `00_initialize.R`,
`run_analysis.R`, `analysis_settings.R`, and four upstream data-preparation
utilities: `01a_b_download_data.R`, `01a_subset_period.R`,
`01b_datasets_as_dt.R`, and `01c_clean_data.R`.
