# Development history

- 2026-11-23: Added a complete server rerun from prepared annual inputs with
  ETMonitor excluded, at least 12 of 13 products, and at least 66 valid KS tests.
  Ordered calculations are separate from figure rendering. All pairwise tests
  and derived outputs are recomputed; original results are preserved in their
  existing directory. Production execution remains on the server.

- 2026-11-24: Enabled the authorised full local rerun from downloaded product
  tables, with local basin paths. Added a narrowly scoped KS boundary correction
  for R 4.3.2 floating-point overshoot; invalid p-values otherwise stop execution.

- 2026-11-25: Confirmed successful completion of all 28 local analysis stages.
  Rendered main and SI figures; omitted the unneeded IPCC boundary panel.
  Replaced only Figure 1 M1 with a high-magnitude/low-distribution location
  whose IQR matches M2 (160.31 versus 160.41 mm/year); kept its plotting design.

- 2026-12-01: Simplified Figure 6 map classes to zero plus four positive
  consistency bands (0-25, 25-50, 50-75 and 75-100%), matching the environmental
  composition figure. Distinguished no retained products from one retained
  product. Pairwise metrics, basin ordering and stacked-bar calculations are
  unchanged. Rendered a review copy without overwriting existing manuscript outputs.

- 2026-12-01: Combined unavailable consistency on the Figure 6 map into one
  gray NA class at the author's request; product retention is already shown
  in Figure 5. The environmental figure also removes the text within unavailable
  bars and matches Figure 5a's map border, grid and axis styling.

- 2026-12-01: Applied the six author-defined environmental basin groups and
  their exact within-group basin order to Figure 5b (product heatmap) and 5c
  (excluded-product deviations). Memberships are recorded in the shared
  figures_manuscript/basin_environment_groups.csv. Retention thresholds,
  product deviations, excluded-product shares and Figure 5a are unchanged.

- 2026-12-01: Kept the shared environmental groups in Figure 5b/c, but restored
  descending retained-product count within each group, with numeric basin ID
  for ties, at the author's request. Exported the Figure 5-specific basin order;
  environmental-figure ordering and all water-balance results are unchanged.

- 2026-12-01: Placed Figure 5b's retained-product key and error colorbar beside
  each other and removed excess legend padding to reduce white space before
  panel c. Grouping, basin order and plotted values are unchanged.

- 2026-12-01: Consolidated retained-pair consistency and environmental composition
  into analysis stages 21-22; added the existing preliminary k-means and shallow/
  deeper regression-tree specifications as stages 23-25. The author explicitly
  requested preserving the exploratory settings. Added a five-stage
  `basin-environments` scope; default full reruns execute all 33 stages.
  The five-stage local run and offline pipeline/figure checks completed. Fresh
  environmental fractions match the reviewed input to 5.6e-16; consistency counts,
  model inputs/settings and the k=7 partition (up to labels) are unchanged.
- 2026-12-01: Replaced main Figure 6 with the consistency map and three grouped
  barplots (joint proportion and the two separate conditions). Added Figure 6
  SI 01 with the six-group map and five environmental-composition rows. Shared
  palette vectors retain Figure 5's product-count colors. Group memberships,
  Figure 1 coordinates and the six basin-example selections are preserved.
  Figure 5 keeps retained-count ordering within groups; Figure 6/SI use
  consistency ordering. Added per-entrypoint figure-run status and warning logs.
- 2026-12-01: Completed the final local render of all 21 main/SI entrypoints
  with a clean exit and complete start/finish/timing logs. Visually checked main
  Figures 5-6 and the new Figure 6 SI 01; corrected the SI map-legend spacing
  and land-cover legend layout. Both offline checks passed. The finalized run
  log is `run_figures_all_20261201_125714.csv`; warnings remain available beside
  it. Figure 1 locations, the six selected pairs and manual groups have unchanged
  configuration hashes. Optional online maps were not part of the `all` scope.

- 2026-12-01: At the author's request, increased text in all main and SI figures
  by 20% using the shared `manuscript_font_scale`. Updated absolute theme fonts,
  text layers, annotations, map labels, panel labels and custom colorbar text;
  explicit point sizes and line widths are unchanged. Standardized Figure 2 area labels,
  removed the gray-combinations caption, aligned gradient titles to their panels,
  and reduced spacing between gradient category groups using explicit bar widths.
- Adjusted Figure 1 annotation positions, agreement-label alignment and facet
  label wrapping to accommodate the larger type. Reduced longitude tick density
  on the main/SI basin-example boards and increased the biome/elevation row
  heights in Figure 6 SI 01. Example locations and data are unchanged.
- Regenerated all main/SI outputs with the new typography. The batch completed
  20 entrypoints before a numeric-breaks compatibility error on the final board;
  that issue was corrected and the affected boards were rerendered successfully.
  Targeted rerenders also verified the adjusted annotation and legend layouts.
  The manuscript synthetic checks passed. The font-update render check records
  both the batch status and successful follow-up renders without overwriting
  the original run log.

- 2026-12-02: Added stage 26 with five separate binary product roles per grid
  cell: mean below Q25, above Q75, within the inclusive central range, match
  ratio below the cell average, and match ratio at or above the average. The
  author explicitly assigned equality to the upper match role. Quartiles use
  unrounded means and type 7; strict KS p > 0.05, available-peer denominators,
  and the existing minimum-product coverage are preserved. Missing products
  have NA scores. Numeric product counts/percentages and their arithmetic cell
  means are saved alongside the flags. This adapts the binary-role approach of
  Thomson et al. (2026), https://doi.org/10.5194/essd-18-8989-2026.
- Included stage 26 in the full 34-stage rerun; the explicit basin-environments
  scope remains stages 21-25. Ran only the new stage on current local upstream
  data: 222,749 cells, 2,874,628 observed product-cell combinations, and 21,109
  absent combinations. All eligible cells have complete finite peer tests.
  Synthetic role/boundary/missing-data checks, full-runner orchestration, and
  saved-output checks passed. Cell-average product match ratios reproduce the
  existing pairwise percentages within 1e-10. Existing agreement outputs and
  figures were not recalculated by this new-stage run.

- 2026-12-02: Added stage 27 to calculate each product's area-weighted global
  fraction for the five binary roles. Missing-product cells are excluded from
  that product's denominator; assessed domain coverage is also saved. Products
  are ranked separately within each category, largest fraction first, with
  shared minimum ranks for exact ties. Added a visible exploratory plotting
  script with products on the y-axis, categories on the x-axis, bubble area
  proportional to fraction, and adjacent category ranks. PNG/PDF exports include
  the combined five-category plot and separate mean-ET and match-ratio views.
  The calculation ran locally for all 65 combinations. Synthetic checks of
  unequal-area weighting, missing-product denominators, complementary categories
  and tied ranks passed; the full 35-stage runner orchestration check passed.

- 2026-12-02: Changed all three product-role bubble plots to encode category
  rank in bubble area, using number of products + 1 - rank so rank 1 is largest
  and every rank remains visible. Updated the size legend to ranks and removed
  the explanatory text below it. Area-fraction calculations and ranks are unchanged.

- 2026-12-02: Simplified product-role plots to three mean-ET categories and
  the at-or-above-average match category, omitting its complementary below-average
  category. Removed individual rank labels. The five stored scores, global area
  fractions and category ranks are unchanged. Regenerated combined and separate
  PNG/PDF plots.

- 2026-12-02: Added individual viridis rank colours to product-role bubbles and
  paired adjacent ranks into equal bubble sizes (1-2, 3-4, etc.). Preserved the
  central-ET ordering and omission of the redundant below-average match column.
  Added Figure 2 SI 09 with two aligned 100% stacked bars per product, retaining
  all three mean-ET fractions and both complementary match fractions. The figure
  saves its source table and enters the normal SI/all runner automatically.
  Ranks, binary scores, weights and assessed-area denominators are unchanged.

- 2026-12-02: Unified bubble fill and size on the same paired rank groups,
  using purple-to-yellow viridis. The combined guide now shows coloured
  bubbles whose sizes match the plotted bubbles. SI fractions are unchanged.

- 2026-12-02: Added stage 28 to rank products by the fraction of assessed basins
  within the existing inclusive +/-10% water-balance retention range. Each basin
  counts once; unavailable basins are excluded from the denominator and recorded.
  Exact ties share minimum ranks, matching the global-role ranking convention.
  All 13 products have 56 assessed basins in the current data. Added the frequency
  rank as a fifth bubble column and preserved the central-ET product order, joint
  paired viridis/size legend and single legend row. The original five grid-cell
  roles and the SI area-fraction bars are unchanged. Synthetic boundary, missing
  denominator and tie checks passed; the 36-stage runner orchestration passed.

- 2026-12-02: Allocated the independently agreement-sorted four-panel basin
  comparison to Figure 6 SI 02, supporting main Figure 6. Added a visible SI
  entrypoint reading analysis outputs directly, rather than exploratory plot
  exports. It verifies the area fractions and both basin orders, exports its
  plotted data, and is automatically included in the SI/all figure runner.

- 2026-12-02: Cleaned active analysis/figure code: removed unused diagnostics and
  scratch objects, archived superseded comparison drafts, and consolidated
  scientific figure calculations into analysis stages 29–32. Main and SI figures
  reuse prepared summaries and compact map inputs. Existing KS results, retention
  frequencies and pair metrics are reused; no figure starts analysis. Added an
  explicit summaries-only scope and retained the complete 40-stage rerun.
  Validation: all 23 main/SI entrypoints rendered locally; touched figures were
  checked again after the last removal of stale setup. Existing numerical fields
  matched the pre-cleanup pair, accuracy, filtering, scale and example tables.
  The 40-stage orchestration, synthetic figure checks and three product-role/
  retention checks passed. No full global KS rerun was performed. Rendering
  warnings remain recorded in the figure runner's warnings CSV.

- 2026-12-02: Consolidated stable folder creation in `00_initialize.R`, called
  by both runners after shared configuration. Removed repeated path/folder setup
  from the legacy local entrypoint and runners. Base path definitions remain in
  `source/partition_evap.R`; initialization preserves configured analysis paths,
  existing files and legacy path caches. Moved the old subsetter's dataset
  inventory source into that subsetter so initialization needs no data files.
  Validation: isolated fresh and repeated local/simulated-server setup passed,
  including existing-file/cache preservation and conflicting-path handling.
  The 40-stage synthetic runner and manuscript figure checks also passed.

- 2026-12-02: Moved unused root analyses, original figures and tables, old
  development drafts and historical validation scripts into categorized
  `archive/` folders. Preserved uncommitted content unchanged and recorded
  original locations plus SHA-256 hashes in the relocation manifest. Kept
  initialization, upstream preparation, current analyses/figures, exploratory
  plots and active checks. Updated provenance and actionable script references.
  Verified all 85 relocated files against their content hashes and checked
  literal source paths in all 81 active R scripts. Initialization, full runner
  orchestration and synthetic manuscript figure checks passed after the move.

- 2026-12-02: Archived 530 generated output files (about 2.06 GiB) under
  `data/output_archive/partition_evap/20261202_154107/`, preserving their relative
  paths and content hashes. Verified 66 annual-input, mask, water-balance and
  reviewed configuration files unchanged. Started fresh folder initialization
  and the complete 40-stage local rerun, followed by main/SI figures, current
  exploratory plots and the selected-pair gallery. Run state and manifests are
  stored with the output archive; fresh logs are in the analysis `logs/` folder.
  Completed at 16:58 Europe/Prague: the single full analysis invocation
  finished all 40 stages (71.4 minutes), all 23 main/SI entrypoints rendered,
  both current exploratory scripts completed and 120 pair-gallery boards were
  exported. Six scientific summary tables matched the archived results; six
  offline checks passed. All 66 protected inputs/configurations and the recorded
  R source files remained unchanged. Fresh verification is recorded in
  `data/partition_evap/analysis/without_etmonitor/logs/verification.log`.

- 2026-12-03: Standardised all active climate analyses and manuscript figures
  on Beck et al. (2023) v2 for 1991-2020. Global fingerprints and the SI climate
  map now use KG_beck_v2; broad annual climate summaries derive their first
  letter from that field. Added an explicit climate scope to refresh affected
  summaries using existing agreement results. Original mask files and manual
  basin groups are preserved. Validation and rerun results are recorded in the
  dated Beck v2 output archive.

- 2026-12-03: Promoted the existing five-category product-position bubble plot
  to main Figure 8. The visible main entrypoint reads the existing global-role
  and water-balance frequency summaries; rank grouping, viridis colours and
  central-ET order are preserved. Reallocated its area-fraction companion from
  Figure 2 SI 09 to Figure 8 SI 01. Main/all runners discover Figure 8 automatically;
  no analysis stage or numerical definition changed.

- 2026-12-04: Added separate ordinary least-squares regressions of absolute
  water-balance error on the four Figure 4 agreement measures for the ensemble median
  and all product-basin observations pooled. Observations are treated as
  independent as agreed with the author. Stage 33 saves coefficients, 95%
  confidence intervals, R-squared, p-values and fitted curves before rendering.
  Figure 4 overlays the pooled-product fit and the ensemble-median fit and confidence band.

- 2026-12-05: Displayed the existing pooled-product 95% regression confidence
  interval in Figure 4 alongside the ensemble-median interval. The figure reads
  saved stage 33 predictions; model estimates and analysis data are unchanged.
  Matched the 0-10% absolute-error shading to the signed-error panels and made
  product points slightly larger and darker for legibility.

- 2026-12-07: Removed the per-0.1 predictor-step rescaling from regression
  reporting. Stage 33 fits variables in plotted units and reports direct OLS
  coefficients and confidence intervals. Figure annotations and manuscript text
  use those same units. The response, observations and regression specification
  are unchanged.

- 2026-12-07: Added a separate exploratory comparison of the number of
  products within 10% of water balance against the four Figure 4d-g agreement
  measures. The plot uses existing stage 31 basin counts, with one point per
  basin and no recalculation of metrics or fitted models.

- 2026-12-07: Added individual-product signed water-balance errors to Figure 4
  panels a-c, using the existing stage 31 mean_RE values. Grey product points
  sit behind the larger ensemble-median points; the shared y-axis now describes
  water-balance error for both. No analysis is recalculated.

- 2026-12-07: Replaced main Figure 4d-g with existing basin counts of products
  within 10% of water balance. Retained all four absolute-error comparisons,
  regression lines and confidence bands in Figure 4 SI 02. Main panels a-c
  retain signed product errors and the highlighted ensemble median. No new
  estimates or regressions were calculated.

- 2026-12-07: Fixed the rotated basin labels in Figure 6 by setting vjust = 1
  explicitly and adding bottom margin to panel d. Kept the font size, basin
  order and analysis data. PDF text-bound checks found 50 out-of-page glyphs
  before the correction and none afterwards.

- 2026-12-08: Applied coarse-cell coverage before estimating magnitude and
  distribution class thresholds at 1, 2, 4 and 8 degrees. Preserved metrics and KS
  results; refreshed classifications, transitions and Figure 3/S9-S10. Added an
  adversarial sparse-cell threshold check. Previous outputs are archived under
  `20261208_coarse_filter_first`.

- 2026-12-11: Removed the duplicate standalone excluded-product SI figure because
  main Figure 5c contains the same comparison. Archived its entrypoint, removed it
  from automatic SI rendering, and kept the excluded-share check on main Figure 5.
