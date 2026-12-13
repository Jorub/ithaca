# Figure workflow history

- 2026-11-18: Created executable main/SI entrypoints from the existing sources.
  Shared builders serve main/SI scale maps and basin-pair maps. Exports use a
  separate manuscript namespace. Diagnostic overviews are SI; nine editable
  basin-pair candidates form provisional 3x3 boards, excluding ETmonitor and
  using JRA55 only in Danube. Product-retention plotting uses compact 11g
  status rather than recalculating the global grid. Existing production scripts
  were preserved. Code validation is separate from server-data rendering.

- 2026-11-18: Confirmed median across per-pair summaries for both SI filtering-
  change panels. Removed the grid-first alternative and legacy cache dependency;
  full and retained ensembles use the same pair-first order of operations.

- 2026-11-18: Corrected the interpretation of the server file error: the user
  confirmed a different server layout, not missing data. Removed regeneration
  advice and the extra Figure 1 missing-cache guard. Project configuration is
  now sourced globally as in the original figures; shared panel functions keep
  local scope. The remaining server directory mapping requires the actual
  file locations, rather than assumptions from a failed lookup.

- 2026-11-18: Put figure-specific preparation, plotting and layout directly in
  all main and SI/online scripts. Removed ten separate figure-builder files;
  kept the shared export/legend and environmental fingerprint utilities.
  Calculations, input/output names, periods and thresholds are preserved.
  Server listing confirms both Figure 1 inputs in the configured directory.
  Set explicit four-row layouts for the two all-scale SI map series so each
  eight-panel figure remains on one page. Offline checks use synthetic inputs;
  production data and figure generation were not run locally.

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

- 2026-12-02: Cleaned active analysis/figure code: removed unused diagnostics and
  scratch objects, archived superseded comparison drafts, and consolidated
  scientific figure calculations into analysis stages 29–32. Main and SI figures
  reuse prepared summaries and compact map inputs. Existing KS results, retention
  frequencies and pair metrics are reused; no figure starts analysis. Added an
  explicit summaries-only scope and retained the complete 40-stage rerun.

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

- 2026-12-13: Moved the water-balance rank to the first column of Figure 8 and
  sorted products by that rank. The supporting area-fraction bars retain their
  central-ET order.
