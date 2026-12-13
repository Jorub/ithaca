# Manuscript figures

Executable main and SI entrypoints adapted from the existing plotting code.
Run from the **ithaca repository root**, with the existing project configuration
and server data available. The original plotting and analysis scripts are preserved
under `../archive/`. These entrypoints are now the manuscript plotting versions.

## Run

```sh
Rscript projects/partition_evap/figures_manuscript/run_figures.R main
Rscript projects/partition_evap/figures_manuscript/run_figures.R si
Rscript projects/partition_evap/figures_manuscript/run_figures.R all
# Optional individual-map gallery exports:
Rscript projects/partition_evap/figures_manuscript/run_figures.R online
```

An individual main/SI script can also be sourced directly from the repository
root. No preparation or production analysis is started automatically.

The `all` scope runs all 24 main/SI entrypoints; optional online maps are separate.
Each run writes a status/timing CSV and a warnings CSV beside the output folders.

Exports are isolated under `PATH_SAVE_PARTITION_EVAP_FIGURES/manuscript/`:

- `main/`: eight main-figure slots; Figure 7 exports one six-basin board of
  signed ET differences. Relative differences and both product maps are SI.
  Figure 8 puts water-balance rank first and sorts rows by that rank.
- `si/`: contextual maps, scale series, basin overviews and full pair heatmaps.
- `data/`: supporting CSV/RDS summaries and the selected pair list.
- `online/`: optional individual two-panel pair maps; no website is published.

[Main entrypoints](main/README.md), [SI entrypoints](si/README.md), and
[source provenance](source_inventory.csv) document the mapping from old code.
Each main/SI script contains its own data preparation, plot layers and layout.
The `source/` folder contains only shared export and legend utilities. Figure-specific
builder functions are intentionally avoided so scripts can be read and edited
section by section in RStudio.

## Prepared inputs

Run the analysis first. Stages 29–32 prepare the summaries shared by main and SI
figures: methods examples/global environmental fingerprints, coarse transitions,
basin water-balance statistics and filtering changes, and compact pair maps.
Existing stages supply environmental fractions, product roles, retention ranks
and basin agreement class fractions. The figure scripts only read these results
and prepare their visual presentation. They never run analysis as a fallback.

```sh
# Refresh summaries from completed analysis inputs:
ITHACA_RUN_LOCATION=local Rscript projects/partition_evap/run_analysis.R figure-summaries
# Then render:
ITHACA_RUN_LOCATION=local Rscript projects/partition_evap/figures_manuscript/run_figures.R all
```

The full `run_analysis.R` includes these summaries automatically. Configuration
comes from `source/partition_evap_analysis.R`; use `ITHACA_RUN_LOCATION=server`
on the server. Original prepared data, example coordinates, selected pairs and
manually reviewed basin groups are preserved. Numerical tables belong to the
analysis outputs; figure scripts save images, display-order metadata and the
requested Figure 7 statistics document.

## Scientific definitions preserved

- sIQR uses the ensemble median denominator. True zero KS-match ratios remain
  valid data. Duplicate fine/coarse coordinates are rejected before plotting.
- Main Figure 3 is four maps at 8 degrees. Stored coarse classes use
  scale-specific recalculated thresholds; transition labels compare those
  classes with a >=50% area fraction of higher fine-grid agreement. Fixed
  fine-grid-reference classes are retained separately in the supporting RDS.
- Water-balance accuracy is calculated **after** taking the median of product
  basin mean estimates. Agreement retains the existing 2000-2019 period;
  water-balance errors use prepared 2000-2016 means. ETMonitor is excluded upstream by the shared analysis settings.
- The inclusive water-balance product filter is +/-10%. Retained-pair
  consistency requires an absolute basin/local gap <10 pp and <=20% area
  with pairwise relative difference >20%. Main Figure 6 shows the joint proportion
  and each condition separately, using one common assessable-pair denominator.
  Unavailable comparisons are gray (NA); true zero proportions remain zero.
- Filtering-change SI: both panels take the median across per-pair summaries.
  The local panel uses each pair's area-weighted median grid-cell difference;
  the aggregated panel uses each pair's basin-aggregated relative difference.
  Pairs receive equal weight across the ensemble. Full and retained ensembles
  use the same order of operations. Definitions are attached to the saved RDS.
  Changes are filtered minus full, in percentage points;
  one-retained-product basins are gray.
- Excluded-product bars omit retained members from the denominator and span
  100 percentage points, below/above zero according to the sign of deviation.
  A basin with no excluded products has no artificial full-height bar.
- Exception overview uses positive local-minus-basin gap >=10 pp and C>50%.
  It is not the complement of the consistency definition.
- Main Figure 7 selection is editable in [basin_examples.csv](basin_examples.csv).
  ETMonitor is excluded from the full analysis by the shared settings;
  JRA55 occurs only in Danube among the selected examples. Signed maps preserve the
  requested A-minus-B orientation, including reversed stored pairs.

## Main versus SI

Main Figure 6 shows the consistency map and three grouped barplots: the joint
proportion, the basin-grid gap condition, and the limited-area condition.
Figure 6 SI 01 shows a six-group basin map and five environmental-composition
rows (land cover, biome, full Beck climate classes, ETOPO elevation and global ET
quintiles). It omits the consistency barplot. Climate legends use class codes.
Compensation-frequency and filtering-change overviews remain in SI. Main Figure 5 contains the product-retention map, signed
water-balance-error heatmap with dark-gray retention outlines, and excluded-
product direction bars. The standalone excluded-product SI export is also retained. Main Figure 4 contains scatterplots; its median-error map
is in SI. Centering remains SI. Detailed pair heatmaps remain SI/online.

Six selected basin examples (California, Danube, Yellow, Parana, Niger and
Swan) show signed differences in one main figure. Figure 7 SI 02 places the
six basins in columns, with relative differences and mean ET for products A
and B in three rows. They illustrate
exceptions rather than representing all retained pairs. Terrain, climate,
land-cover and resolution explanations still require investigation.

## Validation and remaining decisions

```sh
Rscript projects/partition_evap/figures_manuscript/validation/check_manuscript_figures.R
```

This check parses code, checks local sources and uses synthetic fixtures for
scale transitions, pair orientation and per-pair median filtering summaries. It does not load
server data or regenerate production figures. Final rendering and layout
inspection must be done on the server after running the entrypoints.

Regression specifications for additional water-balance statistics remain to be
discussed. Preliminary environmental k-means and both existing tree specifications
are included in analysis stages 23-25; no retrospective best-member ranking
has been introduced. Overall median acceptance counts and
per-basin above/within/below-tolerance counts are exported with Figure 4.
The selected examples are California, Danube, Yellow, Parana, Niger and Swan.
Final caption wording and explanations of the spatial patterns remain open.

AI assistance: OpenAI Codex adapted the existing human and AI-assisted plotting
code, assembled the new entrypoints and wrote validation/documentation.
The original source authorship is unchanged. The complete analysis and main/SI figures were run locally in November 2026.

Figure 7 keeps the selected-basin maps free of numerical captions.
Its four summary statistics are exported to CSV and a standalone HTML table
document in `manuscript/data/`.

## Analysis inputs

Run `projects/partition_evap/run_analysis.R` first for the complete analysis
without ETMonitor. Product membership and coverage come from
`projects/partition_evap/analysis_settings.R`; output paths are shared by the
analysis and these figures. See `../README.md` for execution and input details.

Figure 1 coordinates are configured in `figure1_locations.csv`. Only M1 was
reselected after excluding ETMonitor, preserving the original figure design.
The SI environmental board omits the IPCC boundary map.

## Shared basin groups

Figure 5 panels b and c use `basin_environment_groups.csv` for the six
manually agreed environmental groups. Group membership and group order
match the environmental-composition figure; within each group, Figure 5 keeps
its original descending retained-product count order, with numeric basin ID
for ties. The plotted order is exported as `fig5_basin_order.csv`.
Group labels appear above the
heatmap; the excluded-product panel uses the same group boundaries and
column widths. The map in panel a and the underlying water-balance results
are unchanged. Set `ITHACA_BASIN_GROUPS` only to use another explicitly
reviewed membership file.

Figure 6 and the SI environmental figure sort within each reviewed group by
joint consistency, then retained count, gap proportion and numeric basin ID.
Figure 5 keeps its different within-group retained-count order. Shared palettes
and group labels are explicit vectors in `source/partition_evap_graphics.R`;
plot layers and layout remain visible inside each figure script. The Figure 6
map uses five consistency bands plus NA, a left-side legend, and basin boundary
linewidth 0.15 (Figure 5a uses 0.25).

## Text size

`manuscript_font_scale <- 1.2` in `source/partition_evap_graphics.R` enlarges
shared themes and explicit text in all main and SI entrypoints by 20%. Explicit point
sizes, line widths and scientific calculations retain their existing settings.
Explicit font settings remain visible in each figure script. Figure 2 uses
`Area fraction (%)` throughout, aligns panels e-g's titles above their plotting
areas, and uses four wider bars occupying 78% of each category interval.

Figure 6 SI 02 (`si/fig6_SI_02_agreement_consistency.R`) supports main
Figure 6 with magnitude agreement and basin-grid consistency ordered by higher
magnitude-agreement area (a-b), followed by distribution agreement and consistency
ordered by higher distribution-agreement area (c-d). Higher agreement combines
High and Above average. It uses the unchanged Figure 2 classes and current
retained-pair consistency, with no environmental grouping. The script reads
analysis outputs directly and exports the plotted fractions and both orders.
