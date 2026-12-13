# Contributing to the ET agreement analysis

Read `README.md` before changing the workflow. The active calculations are in
`analysis/`, ensemble settings in `analysis_settings.R`, and manuscript figures
in `figures_manuscript/`. Keep calculations visible and follow the existing
compact data.table style; do not add figure-building wrappers.

Raw inputs and server paths use the existing project setup. Do not put private
paths, credentials or generated production datasets into tracked configuration.
`source/partition_evap_analysis.R` separates derived analysis paths from the
original preparation setup. Preserve the original prepared inputs and results.

Use the validation commands in `README.md`. Those tests use synthetic data;
production analysis is run on the server by the owner. Changes to scientific
metrics, time periods, coverage, tolerances or spatial support require discussion.

Update `README.md` for workflow changes and `history.md` for meaningful decisions.
Commit messages should explain what changed, why and relevant validation limits.
Credit the actual contributing AI model in AI-assisted commit bodies when known;
do not invent a model identity. Do not commit, push or rewrite Git history
without the owner's instruction. No new branch restrictions are introduced.
