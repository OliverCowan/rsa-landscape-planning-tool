# App data preparation

These scripts package the outputs of the data preparation workflow (`scripts/r_prep/`) into the files the Shiny app reads. They add nothing new to the method: the app uses the same costs and locked areas as the offline optimisation (`scripts/solve/`).

| Order | Script | What it does |
|---|---|---|
| 1 | `prepare_v2_planning_units.R` | Copies the workflow planning units (costs and lock flags) and adds each input layer's value per hexagon, so users can change individual layer weights in the app. Also copies each area's boundary matrix (used for the clustering setting) and saves an outline of the area for the map |
| 2 | `prepare_locked_layers.R` | Makes lightweight map overlays of the locked Protected Areas, facilities and cultivated land, for display only |
| Diagnostic | `diag_prepare_v2.R` | Explains differences between the rebuilt and stored costs for one scope, if `validate_province()` reports any |

Run both after the data preparation workflow, and again whenever costs, weights or lock flags change.

All costs stay on the same 0 to 100 scale as the rest of the workflow. Each layer value per hexagon is an area-weighted mean (`exactextractr`). Where a layer has no data in a hexagon the value is left empty, not filled. When a user sets custom layer weights, the app rebuilds each zone's cost as a weighted average of the layers with data in that hexagon, the same rule as `03b_composite_cost.R`, so with the default weights it reproduces the default costs. `validate_province()` in the first script checks this and reports layers with partial coverage.

Outputs go to `data/app/`, which is not tracked in this repository. The app (`R/app.R`) reads only from `data/app/` plus the layer weights in `weights/`, so these are the folders to copy to a server when deploying (see `deployment/README.md`).
