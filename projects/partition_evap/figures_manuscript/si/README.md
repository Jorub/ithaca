# Supplementary figure entrypoints

Run from the repository root. Stems link each SI figure to its main figure.
PDF and PNG outputs go to `PATH_SAVE_PARTITION_EVAP_FIGURES/manuscript/si/`.

| Script | Export stems / content |
|---|---|
| `fig2_SI_01_coverage.R` | `fig2_SI_01_coverage`: available product counts |
| `fig2_SI_02_06_continuous_agreement.R` | `fig2_SI_02_mean_et`, `fig2_SI_03_iqr`, `fig2_SI_04_siqr`, `fig2_SI_05_match_ratio`, `fig2_SI_06_iqr_mean_relationship` |
| `fig2_SI_07_environment_maps.R` | `fig2_SI_07_environment_maps`: six environmental reference maps |
| `fig2_SI_08_centering.R` | `fig2_SI_08_centering`: centered versus uncentered distribution agreement |
| `fig8_SI_01_product_role_area_fractions.R` | Supporting Figure 8: two 100% stacked bars per product, showing mean ET below Q25 / central / above Q75 and match ratio below / at-or-above cell average. Product order follows central-ET rank. |
| `fig3_SI_01_agreement_all_scales.R` | Agreement patterns at 1, 2, 4 and 8 degrees, both metrics |
| `fig3_SI_02_transitions_all_scales.R` | Higher-agreement transitions at all four scales |
| `fig3_SI_03_scale_transfer_heatmaps.R` | Four 8-degree quantitative scale-transfer heatmaps |
| `fig4_SI_01_median_water_balance_error.R` | Median-error tolerance map |
| `fig5_SI_01_filtering_change.R` | Two maps: change in local and aggregated differences, one-retained-product basins gray |
| `fig5_SI_04_compensating_pairs.R` | Proportion of retained pairs with gap >=10 pp and compensation >50% |
| `fig5_SI_02_environmental_composition.R` | Six-group basin map and five composition rows: land cover, biome, full climate codes, elevation and ET quintiles; no consistency barplot |
| `fig6_SI_02_agreement_consistency.R` | Four panels comparing agreement area fractions with basin-grid consistency: a-b sorted by higher magnitude agreement; c-d sorted by higher distribution agreement. |
| `fig7_SI_01_basin_pair_heatmaps.R` | `fig7_SI_01_basin_<ID>_pair_heatmaps`: complete 2x2 per-basin series |
| `fig7_SI_02_basin_example_products.R` | Six columns (selected basins), three rows: relative difference, mean ET of product A and mean ET of product B |
| `fig7_online_selected_pair_maps.R` | Optional per-pair map series under `manuscript/online/`; excluded from normal SI runner |

The continuous agreement script builds five related panels in one pass.
The complete heatmaps and selected examples use the same ensemble defined
in `../../analysis_settings.R` through the shared analysis setup. ETMonitor is
excluded upstream in the full rerun.

Filtering changes use the median across per-pair summaries for both panels:
area-weighted grid-cell medians and basin-aggregated differences, respectively.
No legacy grid-comparison cache is needed.
Retained-pair proportions count unique unordered pairs with equal weight and
keep zero passes distinct from unavailable comparisons.

Exact counts, area fractions and pair membership are saved by the analysis.
Figure scripts reuse those outputs; they do not recalculate or copy the tables.
Additional regression tables are not implemented because their model and
subgroup definitions remain undecided. Older unallocated figures are retained
in their existing locations and are not automatically added to this series.

The retained-pair consistency overview is now main Figure 6.

The standalone excluded-product bars were archived because main Figure 5c already
shows this comparison. They are no longer part of the SI runner.
