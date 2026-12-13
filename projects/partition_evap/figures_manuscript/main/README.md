# Main figure entrypoints

Run from the repository root. All figures export PDF and PNG under
`PATH_SAVE_PARTITION_EVAP_FIGURES/manuscript/main/`.

| Script | Content | Archived source |
|---|---|---|
| `fig1_methods.R` | Methods for magnitude, distribution and joint agreement | `archive/figures/figure1_methods.R` |
| `fig2_agreement_environments.R` | Individual/joint agreement maps, fingerprints and gradients | `archive/figures/figure2_maps.R` and its fingerprint helper |
| `fig3_scale_persistence.R` | 2x2 maps at 8 degrees: two agreement patterns and two higher-agreement transitions | `figure3_b_maps_scale_transfer.R`, `figure3_c_maps_scale_transfer.R` |
| `fig4_agreement_water_balance.R` | Three median signed-error panels and four absolute-error panels; descriptive acceptance counts | `figure5_c_water_basin_comparison.R` |
| `fig5_water_balance_filtering.R` | Retained-product map, product-error heatmap with retention outlines and excluded-product deviation bars | Plot definitions from `figure6_basin_filtering.R`; compact 11g product status |
| `fig6_retained_pair_consistency.R` | Basin-grid consistency map and three grouped barplots: joint consistency, gap <10 pp, and <=20% area with grid-cell differences >20% | `figure6_retained_pair_agreement.R`; compact 11g pair summaries |
| `fig7_basin_examples.R` | One six-basin figure of signed differences; relative differences and product mean ET in Figure 7 SI 02 | `figure7_selected_pair_maps.R`; editable `../basin_examples.csv` |
| `fig8_product_positions.R` | Products ordered by water-balance rank, followed by ranks for below/central/above mean ET and at-or-above-average distribution matches | `dev/product_role_bubbles.R`; prepared stages 27 and 28 |

The product-retention and basin examples form the main filtering argument.
Figure 6 provides the retained-pair consistency overview in the main text.
Other diagnostic overviews remain in SI.
Main Figure 4 excludes the median-error map; that map is `fig4_SI_01`.
No environmental reference maps accompany the main fingerprint heatmap.

Figure 7 selection: California, Danube, Yellow River, Parana, Niger and Swan.
Both members must be water-balance retained; ETmonitor is excluded from
this selection. Explanations of the spatial patterns remain under investigation.

Figure 1 reads its annual series, agreement grid and prepared methods statistics
using `PATH_SAVE_PARTITION_EVAP` from `source/partition_evap_analysis.R`. The new scripts do
not replace the server's data paths or automatically regenerate inputs.

Figure 7 exports its statistics as CSV and a standalone HTML table document
under `manuscript/data/`, rather than printing them below each map.
