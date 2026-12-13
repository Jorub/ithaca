# ET product agreement analysis

Run commands from the ithaca repository root. The active analysis is in
`analysis/`, its settings are in `analysis_settings.R`, and manuscript figures
are in `figures_manuscript/`. Calculations remain visible in the scripts.

## Folder initialization

`00_initialize.R` creates the shared input folders and the currently configured
output folders, including the manuscript subfolders. Both runners call it after
loading `source/partition_evap_analysis.R`. Original path definitions stay in
`source/partition_evap.R`; the analysis configuration remaps derived outputs.
Server paths still come from the existing server configuration.

For initial data-folder setup without running any analysis:

```r
source("projects/partition_evap/00_initialize.R")
```

Initialization creates missing parent folders recursively and can be repeated.
It does not download data, load the dataset inventory or overwrite existing files.
For older scripts, it creates the original-data `paths.Rdata` only if missing.
`source/running_local.R` is a compatibility entrypoint to this shared setup.
Individual analyses and exporters may create their own optional subfolders.

## Full server rerun

```r
source("projects/partition_evap/run_analysis.R")
```

Or, from the server terminal:

```sh
ITHACA_RUN_LOCATION=server Rscript projects/partition_evap/run_analysis.R > partition_evap_rerun.log 2>&1
```

All 41 stages are recalculated, including uncentered and centered fine-grid KS
tests, KS tests at all four coarse resolutions, basin KS tests, pairwise ET
differences and basin summaries. There is no cache-reuse or skip-completed mode.
The runner stops on an error and records stage status and timings in CSV.
It does not download, regrid or repeat cleaning of the original products.

The settings exclude ETMonitor, retain 13 products and allow one missing
product per cell: at least 12 products and 66 valid pairwise KS tests.
All pair tests use the existing 2000–2019 agreement period; the water-balance
comparison retains its 2000–2016 period. sIQR uses the ensemble median.
Existing environmental-volume rounding and coarse-cell coverage rules remain.

The original combined `evap_datasets_clean.rds` is read from the existing
`PATH_SAVE/partition_evap/` directory. Complete product/cell annual series are
checked, membership is filtered, and means are recalculated. This rerun uses
the spatial coverage of that prepared input; it cannot recover cells removed
at earlier raw-data cleaning stages. The coverage map reports the number of
eligible products in this prepared domain, before the new 12-product cutoff.

Derived data go to:

```
PATH_SAVE/partition_evap/analysis/without_etmonitor/
```

The existing analysis outputs are preserved. `source/partition_evap_analysis.R` supplies
these paths to both the analysis and figures, so a separate R session uses the
same settings. Raw-data preparation scripts are outside this rerun and should
not be run as part of it. Server paths still come from the existing setup.

## Local rerun

The local route uses the 13 downloaded annual tables in
`data/partition_evap/datasets_rds/` and rebuilds the combined input in stage 00.
It applies the same complete-series and 12-product coverage rules, using all
available downloaded cells rather than the older server-prepared spatial domain.
Basin data are read from `data/geodata/masks/final/ma_et_al_water_balance/`
and the environmental mask from `data/misc/masks_global_IPCC.rds`.

```sh
ITHACA_RUN_LOCATION=local Rscript projects/partition_evap/run_analysis.R
```

To rerun only the five basin/environment stages after their upstream inputs exist:

```sh
ITHACA_RUN_LOCATION=local Rscript projects/partition_evap/run_analysis.R basin-environments
```

This explicit scope recomputes stages 21-25 in full. It does not skip completed
stages. The default `all` scope still recomputes the complete 40-stage analysis.
Stage 21 saves retained-pair consistency; stage 22 saves environmental fractions,
pair-level outcome summaries and the reviewed display order. Stages 23-25 preserve
the exploratory specifications: k-means at k=1-15 with square-root and untransformed
fractions, the shallow pruned trees, and the deeper unpruned trees. Both tree
versions retain their existing 15 predictors and five outcomes. These model outputs
do not replace the manually reviewed groups in
`figures_manuscript/basin_environment_groups.csv`.

The KS calculation retains `stats::ks.test`. A numerical guard reevaluates only
non-finite p-values caused by a statistic exceeding 1 at machine precision,
using `stats::psmirnov` at the exact boundary with the same test settings.
Other invalid p-values stop the run.

## Climate classification

All active climate summaries and manuscript figures use the Beck et al. (2023)
version 2 map for 1991-2020, stored as `KG_beck_v2` in the shared mask.
The full climate codes supply global fingerprints and the SI reference map;
broad climate groups for annual environmental summaries use the first letter
of those same codes. Basin compositions and exploratory models also use v2.
Original mask files and archived results retain their historical versions.

To refresh the climate-dependent summaries from existing agreement results:

```sh
ITHACA_RUN_LOCATION=local Rscript projects/partition_evap/run_analysis.R climate
Rscript projects/partition_evap/figures_manuscript/run_figures.R all
```

This explicit scope runs stages 02, 05, 07, 09, 22, 29 and 30. It recalculates
climate summaries and refreshes the climate fields in shared grid/scale data;
the full runner continues to recalculate every stage.

## Execution order

1. Prepare the selected annual data and product means.
2. Fine-grid magnitude agreement, masks, distribution tests, centering and joint classes.
3. Environmental product summaries, annual environmental/basin estimates and pairwise match areas.
4. Coarse magnitude and annual estimates, fresh KS tests at 1°, 2°, 4°, 8°, then scale-specific classes.
5. Basin area fractions, fresh basin KS tests, water-balance comparison and retention inputs.
6. Fresh gridwise product-pair differences, basin pair summaries and compensation selection.
7. Refresh the methods-figure time series at the configured example coordinates.
8. Calculate retained-pair consistency, environmental composition, preliminary k-means,
   and both shallow and deeper environmental regression trees.
9. Calculate five binary product roles per grid cell and product-perspective match counts/ratios.
10. Calculate area-weighted global role fractions and rank products within each category.
11. Count and rank the frequency of product retention within 10% of basin water balance.

See `analysis/script_provenance.csv` for the old-to-new script mapping. The
new pipeline excludes diagnostic plots and superseded analyses from execution.
Superseded root analyses, figures, tables, development drafts and historical
checks are stored under `archive/`. The archive README explains the layout;
`archive/relocation_manifest.csv` records original locations and content hashes.
The runners never execute archived code. The root keeps the initializer, runner,
settings and four upstream data-preparation utilities. The current gap-based
pair selection is `analysis/19_select_compensating_pairs.R`.

## Product-level grid-cell scores

Stage 26 saves five separate binary fields per product and eligible grid cell:

| Field | Value 1 means |
| --- | --- |
| `score_mean_below_q25` | Product mean ET is below the cell Q25. |
| `score_mean_above_q75` | Product mean ET is above the cell Q75. |
| `score_mean_central` | Product mean ET is within Q25–Q75, including both boundaries. |
| `score_match_below_average` | Product match ratio is below the cell-average product match ratio. |
| `score_match_at_or_above_average` | Product match ratio is at or above the cell average. |

Quartiles use unrounded product means and R quantile type 7. A match uses the
existing strict `KS_test_p > 0.05` rule. Each product's match count excludes
itself, and its percentage is `100 * matches / (available products - 1)`.
The cell summary records the arithmetic mean of these product counts and
percentages. With complete peer comparisons, that average percentage equals
the existing unordered-pair match percentage; 100% means every available pair
matches. Exact equality is included in the at-or-above score, including cells
where all products have a match ratio of 0%. The numeric reference is saved
alongside each score to preserve this context.

The existing minimum-product coverage applies. Absent products have `NA` for
all five scores; `product_present` is availability metadata, not a sixth role.
The calculation requires one finite test for every pair of available products.
It follows the separate binary-role approach of
[Thomson et al. (2026), ESSD](https://doi.org/10.5194/essd-18-8989-2026), adapted
here to mean ET and annual-distribution matches.

Outputs under the analysis directory are `grid_product_role_scores.rds`,
`grid_product_match_summary.rds`, and
`tables/grid_product_role_score_definitions.csv`. Existing agreement outputs
are unchanged. To calculate this new stage from existing upstream results:

```sh
ITHACA_RUN_LOCATION=local Rscript projects/partition_evap/analysis/26_grid_product_roles.R
```

Stage 27 aggregates these five roles using grid-cell area. Each fraction is the
area where the role equals 1 divided by that product's assessed area; absent
products are excluded. The summary records assessed area and its percentage of
the eligible global domain. Rank 1 is the largest fraction within a category;
exact ties share the minimum rank. The five ranks describe different roles,
not product accuracy or an overall performance score.

The summary is saved as `global_product_role_area_fractions.rds` and
`tables/global_product_role_area_fractions.csv`. Run the summary and exploratory
plots after stage 26 with:

```sh
ITHACA_RUN_LOCATION=local Rscript projects/partition_evap/analysis/27_global_product_role_fractions.R
ITHACA_RUN_LOCATION=local Rscript projects/partition_evap/analysis/28_product_water_balance_frequency.R
ITHACA_RUN_LOCATION=local Rscript projects/partition_evap/dev/product_role_bubbles.R
```

The plot script saves PNG/PDF versions of the five-category bubble plot and
separate mean-ET, match-ratio and water-balance views under
`figures/exploratory/product_roles/`. Viridis colour and bubble size use the same paired rank groups
(1-2, 3-4, etc.), with the first group in purple and the last in yellow.
One joint legend shows the matching coloured bubbles; individual bubbles
have no numeric labels.
The plots show all three mean-ET roles and only the at-or-above-average match
role, since the below-average role is complementary, plus the product water-balance
frequency rank. All five calculated
roles remain in the saved summaries. Products are ordered by central-ET rank (largest central area fraction at the
top), with the same order across all categories. These exploratory
plots are separate from the main/SI figure runner.

Stage 28 saves `product_water_balance_frequency.rds` and
`tables/product_water_balance_frequency.csv`. A product's frequency is the
number of assessed basins with absolute relative difference from water balance
at most 10%, divided by its number of assessed basins. Each basin has equal
weight. The existing retention input supplies the 2000-2016 means and inclusive
threshold. Exact frequency ties share the minimum rank. All products currently
have 56 assessed basins. The water-balance column is distinct from the area-based
grid-cell roles and leaves their definitions unchanged.

Main Figure 8 places the water-balance rank first and orders products by that rank.
Its visible entrypoint is `figures_manuscript/main/fig8_product_positions.R`,
reading the existing stage 27 and 28 summaries. It is included automatically
in the main and all-figure runner scopes. The existing exploratory exports
remain available separately.

Figure 8 SI 01 preserves the actual area fractions in two aligned 100%
stacked bars per product: below Q25 / central / above Q75 for mean ET, and
below / at-or-above cell average for match ratio. It uses the same central-ET
product order and is included in the SI and all-figure runner scopes. The five
calculated scores and area-fraction denominators are unchanged.

## Figures

After the analysis finishes:

```sh
Rscript projects/partition_evap/figures_manuscript/run_figures.R all
```

Figure 1 reads example coordinates from `figures_manuscript/figure1_locations.csv`
and updates their estimates and agreement classes. M1 was replaced after the
ETMonitor exclusion so it still illustrates high magnitude and low distribution
agreement with an IQR close to M2. The other three coordinates are unchanged.
Illustrative examples should be inspected after an ensemble change. Selected basin pairs are also rechecked against retention;
a pair that no longer passes is not silently replaced.

Figure 7 writes its numerical statistics to CSV and a formatted HTML table
from the recalculated pair summaries. No values are transcribed into the code.

## Analysis and plotting boundary

All scientific summaries are calculated before plotting. The five final stages
prepare global/environmental summaries and methods examples (29), scale
transitions and heatmap counts (30), basin accuracy/retention/filtering summaries
(31), compact selected-pair map inputs (32), and agreement--accuracy regressions
(33). Main and SI scripts reuse these
outputs; they do not fit models, repeat KS tests, or re-extract the global pair grid.
Plot scripts keep labels, ordering, colour bins, geometry and layout visible.

To refresh these summaries from completed upstream results without rerunning KS:

```sh
ITHACA_RUN_LOCATION=local Rscript projects/partition_evap/run_analysis.R figure-summaries
```

This explicit scope runs stages 14, 18 and 29–33. It refreshes shared basin class
fractions and pair metrics before the final summaries. The full `all` scope runs
each of the 41 stages once. The figures runner never starts analysis automatically.
Superseded agreement–consistency drafts are preserved in
`archive/dev/agreement_consistency_drafts/`; the active comparison is Figure 6 SI 02.

## Output archives

Previous generated analysis data, figures, tables and logs are preserved under
`data/output_archive/partition_evap/<timestamp>/previous/`, retaining their original
relative paths. Each archive contains output/input checksum manifests and a rerun
status record. Downloaded annual inputs, masks and reviewed configuration CSVs
stay at their original locations.

The complete fresh rerun on 2026-12-02 archived the previous results under
`data/output_archive/partition_evap/20261202_154107/`. Current results remain in
`data/partition_evap/analysis/without_etmonitor/`; logs and verification are in
its `logs/` subfolder. All 40 analysis stages, 23 main/SI figure entrypoints,
current exploratory plots and 120 selected-pair gallery boards completed.

## Validation

```sh
Rscript projects/partition_evap/validation/check_initialization.R
Rscript projects/partition_evap/validation/check_analysis_pipeline.R
Rscript projects/partition_evap/validation/check_grid_product_roles.R
Rscript projects/partition_evap/validation/check_global_product_role_fractions.R
Rscript projects/partition_evap/validation/check_product_water_balance_frequency.R
Rscript projects/partition_evap/figures_manuscript/validation/check_manuscript_figures.R
```

These are offline checks with synthetic data, not production reruns. The
pipeline check uses a deterministic KS test double to verify pair routing,
centering, coverage and complete recomputation; it does not validate the
numerical implementation of the KS test in the server R installation. Existing
private server setup and geodata are required for a production run. The runner
checks its prepared inputs and parses all stages before expensive work starts.

AI assistance: OpenAI Codex organised the existing analysis into an explicit
execution order, added ensemble settings and the runner, and adapted the
original R calculations. Existing scientific methods and authorship are retained.

- 2026-12-01: The five basin/environment stages were rerun locally. The reviewed
  consistency counts, environmental fractions and model input definitions were
  reproduced. Full main/SI figure rendering is a separate runner step.

Exploratory model outputs are saved under `basin_environments/kmeans_clustering/`,
`basin_environments/regression_trees/`, and its `deeper/` subfolder. All 21 main/SI
figure entrypoints were rendered locally on 2026-12-01 after the five-stage rerun.

## Agreement and water-balance regressions

Stage 33 uses the prepared `basin_accuracy_summary.rds` to fit ordinary
least-squares regressions of absolute water-balance error against the four
agreement measures in Figure 4. Two models are fitted per agreement measure: the ensemble median across basins
and all individual product-basin observations pooled, with an intercept and
the stated independence assumption.
The table reports slopes, 95% confidence intervals, R-squared, p-values and counts.
Slopes are the direct OLS coefficients in plotted units: absolute-error percentage
points per one percentage point of agreement area or match ratio, or per one unit
of sIQR. Figure 4 SI 02 reads saved predictions
and coefficients; no model is fitted in the plotting code.

```sh
ITHACA_RUN_LOCATION=local Rscript projects/partition_evap/analysis/33_water_balance_regressions.R
Rscript projects/partition_evap/figures_manuscript/main/fig4_agreement_water_balance.R
```

Outputs: `water_balance_agreement_regressions.rds` and
`tables/water_balance_agreement_regressions.csv`.

The exploratory `dev/water_balance_acceptance_counts.R` repeats Figure 4d-g
with the existing basin count of products within 10% of water balance on the
y-axis. It reads `N_within_tolerance` from stage 31; no counts or agreement
metrics are recalculated, and no regression is fitted in the plotting script.
Run it from the repository root with:

```sh
Rscript projects/partition_evap/dev/water_balance_acceptance_counts.R
```

Main Figure 4 now shows individual and ensemble-median signed errors in a-c
and existing counts within 10% of water balance in d-g. The four absolute-error
comparisons and both regression fits are retained in
`figures_manuscript/si/fig4_SI_02_absolute_water_balance_errors.R`.

Coarse agreement classes apply the existing fine-cell coverage requirement before
calculating the 10th, 30th, 70th and 90th percentiles at each resolution.
Both metrics use their eligible mapped cells for classification. Exact ties
remain together, so class cell counts need not equal the target percentiles exactly.
