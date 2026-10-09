# Optimisation scripts

These scripts solve the land allocation problem outside the Shiny app. They build and solve the same problem the app does, but in batch: for example, all provinces at once, or the same province under several settings for calibration or sensitivity testing.

In plain terms, the optimisation assigns each hexagonal planning unit to one of three zones (Conservation, Renewable Energy, Agriculture) or leaves it unallocated. It meets an area target for each zone while keeping the total "cost" as low as possible, where cost reflects how unsuitable a hexagon is for the zone it is given. Existing Protected Areas, renewable energy facilities and cultivated land can be locked into their current zone.

## Before you start

- The data preparation scripts in `scripts/r_prep/` must have been run, so that each province has planning units with costs and lock flags, plus a boundary matrix.
- The optimisation uses the **Gurobi** solver, which needs a licence. Gurobi is free for academic institutions and registered non-profits. See the main README for setup.

## Scripts

| Script | What it does |
|---|---|
| `07_prioritizr_solve.R` | Solves the allocation for each province (and nationally), and saves the solution, a summary table and maps |
| `08_blm_calibration.R` | Solves each province at ten Boundary Length Modifier (BLM) values and measures cost, compactness and how much the allocation changes |
| `08a_sanlc_prep.R` | Prepares a natural / transformed raster from SANLC 2022, used by `08b` |
| `08b_blm_transformed_land.R` | Checks, from the `08` solutions, whether the BLM pulls transformed land into the Conservation zone |

The figures and tables for Appendix A of the Technical Reference come from `scripts/figures/08c_blm_appendix_figures.R`.

### 07: solving a scenario

Settings are at the top of the script:

- **Targets**: the share of each province allocated to each zone. The values in the script are an example only; they are not recommended targets.
- **BLM**: how strongly compact, clumped solutions are favoured over scattered ones. The default is 0, as in the app; 0.001 is the calibrated value for more compact zones (see 08).
- **Locks**: whether existing Protected Areas, facilities and cultivated land are fixed in place.
- **Scenario tag**: a label added to output file names so different runs do not overwrite each other (default `blm0`).
- **Maps**: PNG maps can be switched off (`MAKE_MAPS`) for quick runs.

Selection frequency (how often each hexagon is chosen across many near-optimal solutions) is optional and slow, so it is switched off by default.

After each solve the script reports the solver status and gap, checks that every target was met and that every locked hexagon ended up in its locked zone. The run summary (`outputs/solutions/run_summary_{tag}.csv`) collects these for all scopes.

### 08: calibrating the BLM

`08` builds and solves the 07 problem itself for each province at ten BLM values (0 to 0.1, log-spaced) with a tight optimality gap (1%), and caches each solution, so it can be stopped and restarted. For every solution it reports the cost increase and boundary reduction relative to BLM 0, the share of unlocked hexagons that keep the same zone, patch metrics, and a clumping index of the BLM 0 solution against random allocations. National is excluded: problems with a BLM at national scale need more memory than is usually available.

`08a` and `08b` then add the transformed-land check. `08b` reads the cached `08` solutions, so it does not need Gurobi.

Run order: `08` (start with one province to time it), then `08a` (once), then `08b`, then `scripts/figures/08c_blm_appendix_figures.R`.

The calibration (October 2026) found that the cost surfaces already give coherent zones without a boundary penalty, that a BLM mainly tidies zone edges, and that it draws slightly more transformed land into the Conservation zone. The app and `07` therefore default to BLM 0, with 0.001 and 0.003 as options.

The Gurobi licence used for the app allows one session at a time; do not run `07` or `08` while the app server may be solving.

## Outputs

Outputs go to `outputs/solutions/` (solutions, summaries, maps) and `outputs/blm_calibration/` (cached solutions, metrics and figures). These folders are not tracked in the repository.

## Requirements

R with `sf`, `terra`, `exactextractr`, `Matrix`, `dplyr`, `readr`, `tidyr`, `prioritizr` (9.x), `gurobi`, `ggplot2`, `patchwork`, `ggnewscale` and `here`, plus a licensed Gurobi installation.

prioritizr 9 notes: the planning unit table needs an `id` column (added in the scripts from row order), and `solve()` is called with `force = TRUE` because the problem deliberately has a single feature per zone, which prioritizr's pre-solve checks flag. Open the project from the repository root before running.
