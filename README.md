# RSA Landscape Planning Tool

A three-zone systematic conservation planning tool for South Africa, developed by the [Endangered Wildlife Trust (EWT)](https://www.ewt.org.za) Conservation Planning and Science Unit.

Live app: <https://rsa-landscapeplanning.ewt.org>

## Overview

The RSA Landscape Planning Tool (RSA LPT) uses integer linear programming (via [prioritizr](https://prioritizr.net/) and [Gurobi](https://www.gurobi.com/)) to allocate hexagonal planning units to three land-use zones, meeting an area target for each zone at minimum total cost:

- **Conservation**: areas of high biodiversity value
- **Renewable Energy (REFS)**: areas suitable for renewable energy facilities
- **Agriculture**: areas prioritised for agricultural use

Each zone's cost is a weighted combination of up to about 30 spatial layers, rescaled to 0-100. Existing protected areas, renewable energy facilities and cultivated land can be locked into their current zone. The tool covers the national extent (500 ha planning units) and all nine provinces (10-200 ha), and accepts a user-defined area of interest.

The repository holds two things:

1. **The scripted workflow** (`scripts/`): data preparation, the batch optimisation, BLM calibration and figures. This is the reproducible core of the method.
2. **The R Shiny app** (`R/app.R`): an interactive front end that solves the same problem as the workflow, with user-set targets, locks, boundary length modifier (BLM) and layer weights.

## Dependencies

### R (4.6)

- prioritizr 9.0.1
- gurobi (R package shipped with Gurobi)
- sf, terra, exactextractr, classInt, Matrix
- dplyr, readr, tidyr, ggplot2, patchwork, ggnewscale
- here
- App only: shiny, shinydashboard, shinyjs, shinycssloaders, leaflet, DT, mirai, later, zip

### External

- Gurobi 13.0.1, with a licence (free for academic institutions and registered non-profits). The app server uses a Web License Service (WLS) licence, which allows one solve session at a time.
- ArcGIS Pro 3.6.1 for some upstream preprocessing of source layers.

## Workflow

Run all scripts from the repository root; paths resolve with `here::here()` via the `.here` file. Each folder has its own README.

| Step | Folder | Scripts |
|---|---|---|
| 1. Rescale input layers to 0-100 per zone | `scripts/r_prep/` | `02_reclassification.R` (checks in `checks/`) |
| 2. Weights and composite cost surfaces | `scripts/r_prep/` | `03a_generate_weights_configs.R`, `03b_composite_cost.R` |
| 3. Planning units, locks, boundary matrices | `scripts/r_prep/` | `06a`, `06b`, `06c`; `06d_update_pu_costs.R` to refresh costs without rebuilding the grid |
| 4. Figures of inputs | `scripts/figures/` | `04a`-`05c` |
| 5. Package data for the app | `scripts/app_prep/` | `prepare_v2_planning_units.R`, `prepare_locked_layers.R` |
| 6. Batch solve | `scripts/solve/` | `07_prioritizr_solve.R` |
| 7. BLM calibration | `scripts/solve/`, `scripts/figures/` | `08_blm_calibration.R`, `08a_sanlc_prep.R`, `08b_blm_transformed_land.R`, `08c_blm_appendix_figures.R` |
| QC | `tests/` | `qc_app_vs_07.R` (app solve against 07) |

Default settings: example targets of 33% Conservation, 12% REFS and 20% Agriculture (an illustration, not recommended policy targets), all three lock layers on, and BLM = 0. The BLM calibration (Technical Reference, Appendix A) found that the cost surfaces already produce coherent zones without a boundary penalty; BLM 0.001 is the calibrated option for more compact zones, and 0.003 the upper limit offered in the app.

## Running the app locally

```r
# from the repository root, after scripts/app_prep/ has written data/app/
shiny::runApp("R/")
```

The app reads only `data/app/` and `weights/`. A BLM is offered only for problems of up to 140,000 planning units (`MAX_PU_FOR_BLM` in `app.R`), because boundary penalties need much more memory; set it to match your machine. See `deployment/README.md` for the server setup.

## Data

Large spatial input layers are sourced from national and provincial custodians (including SANBI, DFFE, ESKOM and DALRRD) and are not redistributed here because of size and licensing restrictions. The full input layer inventory, with sources and reclassification methods, is in the Technical Reference Document (`docs/technical_reference/`).

Tracked here: the layer registry (`layer_config_template.csv`), the default weights per scope (`weights/`), the national template grid (`data/sa_national_template.tif`) and a small sample area of interest for testing (`data/sample/`). Everything under `data/` other than these, and all of `outputs/`, is ignored. For access to the compiled dataset, contact the author.

## Documentation

- [Technical Reference Document](docs/technical-reference-document-v1.0.pdf) — methodology, data sources, problem formulation and parameterisation
- [User Guide](docs/user-guide-v1.0.pdf) — step-by-step guide to running scenarios in the online tool

## Licensing

Copyright (C) 2023-2026 Endangered Wildlife Trust

Code in this repository is licensed under the [GNU General Public License v3.0](LICENSE). The documentation in `docs/` is licensed under [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/).

## Project structure

```
rsa-landscape-planning-tool/
├── R/                  Shiny app (app.R) and www/ assets
├── scripts/
│   ├── r_prep/         Data preparation (02-06d) and checks/
│   ├── figures/        Input and calibration figures
│   ├── app_prep/       Packaging data for the app
│   └── solve/          Batch solve (07) and BLM calibration (08-08b)
├── weights/            Default layer weights per scope
├── data/               Template grid and sample AOI (rest ignored)
├── deployment/         Server notes and helper scripts
├── docs/               Technical Reference and User Guide
├── tests/              QC of the app against the workflow
└── outputs/            Workflow outputs (ignored)
```

## Funding and acknowledgements

Developed under the [JRS Biodiversity Foundation](https://www.jrs.org/) 30×30 grant (extended to November 2026), supporting South Africa's commitments under the Kunming-Montreal Global Biodiversity Framework. Gurobi Optimization provided a non-profit licence.

## Contact

Oliver Cowan, Conservation Planning and Science Unit, Endangered Wildlife Trust
oliverc@ewt.org
