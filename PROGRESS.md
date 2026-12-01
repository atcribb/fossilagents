# Agent Progress

- 2026-12-01 — Replaced interpolated colours in `scripts/figures/functional_group_longevity.R` with 20 explicit saturated custom colours for distinct functional-group rows.

- 2026-12-01 — Fixed `scripts/figures/functional_group_longevity.R` palette sizing by interpolating the earthy Paletteer palette to the observed numeric functional-group levels.

- 2026-12-01 — Updated `scripts/figures/functional_group_longevity.R` to make zero persistence transparent and use an earthy Paletteer discrete colour palette.

- 2026-12-01 — Updated `scripts/figures/functional_group_longevity.R` to order functional groups numerically on the y-axis.

- 2026-12-01 — Added `scripts/figures/functional_group_longevity.R` to plot functional group presence by timestep, with rectangle opacity representing the proportion of model runs where each group persists.

- 2026-12-01 — Added all-agent raw median value plots to `scripts/figures/niche_adaptation.R`, alongside the existing percentage-change plots.

- 2026-12-01 — Added all-agent niche shift figures to `scripts/figures/niche_adaptation.R`, with signed percentage change from each run's initial median and across-run range ribbons.

- 2026-12-01 — Updated `scripts/figures/niche_adaptation.R` to summarize adapted niche medians and calculate signed percentage changes from each run's timestep 0 baseline, displaying raw values and percentage change with run-range ribbons.

- 2026-12-01 — Updated `scripts/figures/niche_adaptation.R` to overlay functional groups as distinct coloured lines and uncertainty ribbons in one plot per niche.

- 2026-12-01 — Replaced the copied heatmap workflow in `scripts/figures/niche_adaptation.R` with per-run summaries and all-agent/functional-group figures for adapted temperature, oxygen, and Cexp niches, using the run range at each timestep as the uncertainty ribbon.

- 2026-12-01 — Updated `scripts/figures/timestep_heatmaps.R` to colour H3 cells by their share of the timestep's agents while retaining cell counts.

- 2026-12-01 — Updated `scripts/figures/timestep_heatmaps.R` to bin timestep agent coordinates into H3 resolution 2 cells and plot cell counts as hexagons without a basemap.

- 2026-12-01 11:59:19 GMT — Updated `scripts/run_static_model_batch.R` to save `agent_population_history` as a timestamped RDS file in each run's timestamped output folder.

- 2026-12-01 — Added `scripts/run_static_model_batch.R` to run the static model 20 times with per-run timestamped output directories and deterministic distinct seeds; updated `scripts/initialise_simulated_agent_population.R` to use the supplied `world_state` path while retaining its prior default.

- 2026-12-01 — Implemented `init_simulated_population()` in `R/init_simulated_population.R` to sample a reproducible tropical-peaked latitude distribution, coastal mask cells, and ETE-proportional functional groups with cluster-derived traits.

- 2026-12-01 — Updated `R/agent_map.R` to fix the overall suitability legend range at 0 to 1 and squish out-of-range values to the endpoints.

- 2026-12-01 — Updated `scripts/static_model_run.R` to save timestep agent maps with a `.png` extension so `ggsave()` can select the output device.

- 2026-12-01 — Updated `R/update_agent_population.R` to let `migrate_adapt` agents adapt in place when no viable migration cell exists, preventing `moved_agent` from being undefined.

- 2026-12-01 — Updated `R/agents_reproduce.R` to clone reproducing agents by selected row indices, preserving one child row per reproduction event when parent IDs repeat.

- 2026-12-01 — Updated `data_assembly/scratch_work/scratch_26-01-12.R` to clone reproducing agents by selected row indices, preserving one child row per reproduction event when parent IDs repeat.

- 2026-11-13 00:00:00 UTC — Implemented `record_agent_population()` in `R/record_agent_population.R` to append each population data frame under a timestep-based list name.

- 2026-11-09 00:00:00 UTC — Added a tolerance-based latitude index matching example to `R/get_accessible_cells.R`.

- 2026-11-09 00:00:00 UTC — Updated `R/get_accessible_cells.R` to map latitude to `cgenie_lat` using the matching south and north edges.

- 2026-10-28 00:00:00 UTC — Updated `R/read_environment.R` to bound oxygen, food, component, and harmonic-mean overall suitability scores to [0, 1].

- 2026-10-13 14:30:16 BST — Updated `scripts/agent_population_suitabilities.R` to catch per-cluster initialization errors, report them, and continue the loop.

- 2026-10-12 15:27:47 UTC — Updated `R/read_environment.R` to validate that required climate columns are numeric and `environment_nc_path` is a single existing filepath.

- 2026-10-12 15:24:59 UTC — Updated `R/read_environment.R` to stop with an error when `agent_state` is missing any required climate variable, regardless of column order or additional columns.

- 2026-10-05 10:32:16 UTC — Created `PROGRESS.md` with this initial entry after reading `AGENTS.md`.
- 2026-10-05 14:36:42 UTC — Updated `PROGRESS.md` to record the package, testthat, targets, and README scaffolding changes in this task.
- 2026-10-05 14:36:42 UTC — Added `DESCRIPTION` with package metadata and optional testthat/targets development dependencies.
- 2026-10-05 14:36:42 UTC — Added `NAMESPACE` for the initial package namespace.
- 2026-10-05 14:36:42 UTC — Added `R/fossilagents-package.R` as the documented package entry point.
- 2026-10-05 14:36:42 UTC — Added `tests/testthat.R` as the standard testthat test runner.
- 2026-10-05 14:36:42 UTC — Added `tests/testthat/test-package.R` with a package namespace load smoke test.
- 2026-10-05 14:36:42 UTC — Added `_targets.R` with a source-file tracking target as a minimal pipeline scaffold.
- 2026-10-05 14:36:42 UTC — Updated `README.md` with package installation, test, and targets commands.
- 2026-10-06 12:35:18 BST — Updated `R/init_population.R` to validate the total population, calculate sampling-normalised cell weights, preserve every occupied cell, and allocate an exact integer agent total using deterministic largest-remainder rounding.
- 2026-10-06 12:35:18 BST — Updated `PROGRESS.md` to record the `R/init_population.R` population-normalisation change.
- 2026-10-06 12:36:08 BST — Updated `R/init_population.R` to make invalid zero-length and nonnumeric population inputs fail cleanly before numeric validation.
- 2026-10-06 12:36:08 BST — Updated `PROGRESS.md` to record the population-validation correction in `R/init_population.R`.
- 2026-10-06 15:21:55 BST — Updated `R/init_population.R` to expand cell population counts into one row per agent, assign IDs and ecophysiotype tags, use mean within-cell palaeocoordinates, leave unresolved trait fields empty, and return the agent population.
- 2026-10-06 15:21:55 BST — Updated `PROGRESS.md` to record the agent-population table implementation in `R/init_population.R`.
