# =============================================================================
# QC: SHINY APP VS 07 (same scope, same settings)
# =============================================================================
#
# PURPOSE:
#   Checks that the Shiny app solves the same problem as the offline
#   workflow (scripts/solve/07_prioritizr_solve.R). Runs the app's own
#   server code headlessly (shiny::testServer, no browser, real Gurobi) for
#   one scope with default weights, then compares the result with the 07
#   solution for the same scope and settings.
#
#   Part 1 - data checks (no solve):
#     App planning units vs workflow planning units: same PUs in the same
#     order, identical costs (0-100) and lock flags (i.e. prepare_v2 was
#     re-run after 06b), boundary matrix aligned, display layers present.
#   Part 2 - app solve via the real server code, default settings.
#   Part 3 - comparison with the 07 solution:
#     targets met, lock check, zone areas, per-PU agreement, and total cost
#     and boundary length of both solutions evaluated on the same problem.
#
# WHAT TO EXPECT:
#   Both solves stop within the 5% Gurobi gap, so they need not be
#   identical PU for PU. A pass means: targets met in both, 0 locked PUs
#   outside their zone, and the objective (cost + BLM x boundary) of the
#   two solutions within about 5% of each other. Costs printed by the app
#   should be on the 0-100 scale. Large gaps or a failed Part 1 check point
#   to a real difference in the problem, not solver noise.
#
# BEFORE RUNNING:
#   1. 06b re-run, then prepare_v2_planning_units.R (overwrite = TRUE) and
#      prepare_locked_layers.R.
#   2. 07 run for QC_SCOPE with the targets, BLM, locks and SCENARIO_TAG
#      set below (all locks on).
#   Set QC_SCOPE to a mid-sized province first (e.g. north_west); large
#   scopes take as long as a normal app solve.
#
# INPUT:
#   R/app.R
#   data/app/provinces/{scope}/...                    (prepare_v2_planning_units.R)
#   data/planning_units/{scope}/pu_{scope}.gpkg       (06a + 06b)
#   data/planning_units/{scope}/boundary_matrix_{scope}.rds (06c)
#   outputs/solutions/{scope}/solution_{scope}_{tag}.gpkg   (07)
#
# OUTPUT:
#   outputs/qc/qc_app_vs_07_{scope}.csv          (check results)
#   outputs/qc/qc_app_vs_07_{scope}.gpkg         (both zone assignments per
#                                                 PU plus an 'agree' flag,
#                                                 for inspection in ArcGIS Pro)
#
# REQUIREMENTS:
#   As for the app (see R/app.R), including Gurobi and prioritizr >= 9.0.1.
#   Run with the same prioritizr version as the deployed app.
#
# =============================================================================

library(shiny)
library(sf)
library(dplyr)
library(prioritizr)
library(here)

# =============================================================================
# CONFIGURATION - must match the 07 run being compared
# =============================================================================

QC_SCOPE     <- "north_west"
TARGETS_PCT  <- c(conservation = 33, refs = 12, agriculture = 20)
BLM          <- 0
SCENARIO_TAG <- "blm0"          # as set in 07 ("" if no tag)

OBJ_TOLERANCE <- 0.05           # relative objective difference treated as a pass

base_dir <- here::here()
qc_dir   <- file.path(base_dir, "outputs", "qc")
dir.create(qc_dir, showWarnings = FALSE, recursive = TRUE)

results_log <- list()
record <- function(check, pass, detail = "") {
  status <- if (is.na(pass)) "INFO" else if (isTRUE(pass)) "PASS" else "FAIL"
  cat(sprintf("[%s] %s%s\n", status, check, if (nzchar(detail)) paste0(": ", detail) else ""))
  results_log[[length(results_log) + 1]] <<- data.frame(
    scope = QC_SCOPE, check = check, status = status, detail = detail,
    stringsAsFactors = FALSE)
  invisible(pass)
}

# =============================================================================
# LOAD THE APP (defines ui, server and helpers; does not launch it)
# =============================================================================

cat("\n=== Loading app ===\n")
app_env <- new.env()
sys.source(file.path(base_dir, "R", "app.R"), envir = app_env)

scope_label <- app_env$BASE_SCOPE_MAP[[QC_SCOPE]]
scope_cfg   <- app_env$available_scopes[[scope_label]]
if (is.null(scope_cfg)) stop("Unknown QC_SCOPE: ", QC_SCOPE)

# =============================================================================
# PART 1: DATA CHECKS
# =============================================================================

cat("\n=== Part 1: data checks ===\n")

pu_app <- st_read(scope_cfg$data_path, quiet = TRUE)
pu_wf  <- st_read(file.path(base_dir, "data/planning_units", QC_SCOPE,
                            sprintf("pu_%s.gpkg", QC_SCOPE)), quiet = TRUE)

record("PU count app = workflow", nrow(pu_app) == nrow(pu_wf),
       sprintf("%d vs %d", nrow(pu_app), nrow(pu_wf)))
record("PU order (pu_id) identical", identical(as.integer(pu_app$pu_id), as.integer(pu_wf$pu_id)))

for (z in c("bio", "refs", "agri")) {
  col <- paste0("cost_", z)
  d   <- max(abs(pu_app[[col]] - pu_wf[[col]]), na.rm = TRUE)
  record(sprintf("%s identical to workflow", col), d < 1e-9, sprintf("max abs diff %.2g", d))
  r <- range(pu_app[[col]], na.rm = TRUE)
  record(sprintf("%s on 0-100 scale", col), r[1] >= 0 && r[2] <= 100 && r[2] > 1,
         sprintf("range %.1f - %.1f", r[1], r[2]))
}

for (l in c("locked_pa", "locked_refs", "locked_agri")) {
  same <- identical(as.integer(pu_app[[l]]), as.integer(pu_wf[[l]]))
  record(sprintf("%s identical to workflow (prepare_v2 re-run after 06b)", l), same,
         sprintf("app %d, workflow %d locked", sum(pu_app[[l]] == 1), sum(pu_wf[[l]] == 1)))
}
n_multi <- sum((pu_app$locked_pa == 1) + (pu_app$locked_refs == 1) + (pu_app$locked_agri == 1) > 1)
record("No PU locked into more than one zone", n_multi == 0, sprintf("%d PUs", n_multi))

bm_app <- if (file.exists(scope_cfg$boundary_path)) readRDS(scope_cfg$boundary_path) else NULL
bm_wf  <- readRDS(file.path(base_dir, "data/planning_units", QC_SCOPE,
                            sprintf("boundary_matrix_%s.rds", QC_SCOPE)))
record("App boundary matrix present", !is.null(bm_app))
if (!is.null(bm_app)) {
  record("App boundary matrix matches 06c",
         all(dim(bm_app) == dim(bm_wf)) && isTRUE(all.equal(sum(bm_app), sum(bm_wf))),
         sprintf("%d x %d", nrow(bm_app), ncol(bm_app)))
}
record("Scope outline present", file.exists(scope_cfg$boundary_spatial_path))
for (nm in names(app_env$locked_layers)) {
  record(sprintf("Display layer '%s' loaded", nm), !is.null(app_env$locked_layers[[nm]]))
}

# =============================================================================
# PART 2: APP SOLVE (real server code, default weights)
# =============================================================================

cat("\n=== Part 2: app solve ===\n")

app_solution <- NULL
app_stats    <- NULL
testServer(app_env$server, {
  session$setInputs(
    scope = scope_label, aoi_base_layer = "national",
    target_conservation = TARGETS_PCT[["conservation"]],
    target_refs         = TARGETS_PCT[["refs"]],
    target_agriculture  = TARGETS_PCT[["agriculture"]],
    blm = as.character(BLM),
    locked_areas = c("pa", "refs", "agri")
  )
  session$flushReact()
  if (isTRUE(component_weights$modified)) stop("Layer weights unexpectedly modified")
  session$setInputs(run_optimization = 1)
  # app.R v5 solves in a background process (ExtendedTask + mirai): pump the
  # event loop until the task finishes and the result observer has run
  t0 <- Sys.time()
  while (is.null(results$stats) && solve_task$status() %in% c("initial", "running")) {
    later::run_now(1)
    session$flushReact()
    if (difftime(Sys.time(), t0, units = "mins") > 35) stop("App solve timed out")
  }
  session$flushReact()
  if (solve_task$status() == "error") {
    stop("App solve failed: ",
         conditionMessage(tryCatch(solve_task$result(), error = function(e) e)))
  }
  app_solution <<- results$solution
  app_stats    <<- results$stats
})
if (is.null(app_solution)) stop("App solve produced no solution; see console output above")

# =============================================================================
# PART 3: COMPARISON WITH 07
# =============================================================================

cat("\n=== Part 3: comparison with 07 ===\n")

tag      <- if (nchar(SCENARIO_TAG) > 0) paste0("_", SCENARIO_TAG) else ""
sol07_fp <- file.path(base_dir, "outputs/solutions", QC_SCOPE,
                      sprintf("solution_%s%s.gpkg", QC_SCOPE, tag))
if (!file.exists(sol07_fp)) stop("07 solution not found: ", sol07_fp)
sol07 <- st_read(sol07_fp, quiet = TRUE)

# Match by pu_id (both are in workflow order, but do not rely on it)
app_tbl <- st_drop_geometry(app_solution)
z_app   <- app_tbl$zone_assignment[match(sol07$pu_id, app_tbl$pu_id)]
z_07    <- sol07$zone_assignment
record("Every 07 PU found in app solution", !anyNA(z_app))

zone_lab <- c("Available", "Conservation", "REFS", "Agriculture")
area     <- sol07$Area_km2
tot      <- sum(area)
tgt      <- c(NA, TARGETS_PCT)
for (k in 0:3) {
  pa <- 100 * sum(area[z_app == k], na.rm = TRUE) / tot
  p7 <- 100 * sum(area[z_07 == k]) / tot
  if (k == 0) {
    record("Available area (%)", NA, sprintf("app %.2f | 07 %.2f", pa, p7))
  } else {
    record(sprintf("%s target met (app / 07)", zone_lab[k + 1]),
           pa >= tgt[k + 1] - 0.01 && p7 >= tgt[k + 1] - 0.01,
           sprintf("target %.0f | app %.2f | 07 %.2f", tgt[k + 1], pa, p7))
  }
}

# Lock check on the app solution (07 reports its own)
lk <- cbind(sol07$locked_pa, sol07$locked_refs, sol07$locked_agri) == 1
n_bad <- sapply(1:3, function(z) sum(lk[, z] & z_app != z, na.rm = TRUE))
record("App: locked PUs outside locked zone", all(n_bad == 0),
       sprintf("PA %d | REFS %d | Agri %d", n_bad[1], n_bad[2], n_bad[3]))

agree <- z_app == z_07
record("PUs with the same zone in app and 07", NA,
       sprintf("%.1f%% (%d of %d differ)", 100 * mean(agree, na.rm = TRUE),
               sum(!agree, na.rm = TRUE), length(agree)))

# Evaluate both solutions on the same 07-style problem
tbl <- st_drop_geometry(pu_wf)
tbl$f1 <- tbl$f2 <- tbl$f3 <- tbl$Area_km2
tbl$id <- seq_len(nrow(tbl))   # prioritizr >= 8.1 requires an 'id' column
p_eval <- problem(tbl, zones("f1", "f2", "f3", zone_names = app_env$ZONE_NAMES),
                  cost_column = c("cost_bio", "cost_refs", "cost_agri"))
to_sol <- function(z) data.frame(solution_1_Conservation = as.numeric(z == 1),
                                 solution_1_REFS         = as.numeric(z == 2),
                                 solution_1_Agriculture  = as.numeric(z == 3))
bm_eval <- if (inherits(bm_wf, "dgCMatrix")) bm_wf else as(bm_wf, "generalMatrix")
ev <- function(z) {
  s <- to_sol(z[match(pu_wf$pu_id, sol07$pu_id)])
  cs <- eval_cost_summary(p_eval, s)
  bs <- eval_boundary_summary(p_eval, s, data = bm_eval)
  c(cost     = cs$cost[cs$summary == "overall"],
    boundary = bs$boundary[bs$summary == "overall"])
}
e_app <- ev(z_app)
e_07  <- ev(z_07)
obj_app <- e_app[["cost"]] + BLM * e_app[["boundary"]]
obj_07  <- e_07[["cost"]]  + BLM * e_07[["boundary"]]
rel     <- (obj_app - obj_07) / obj_07

record("Total cost (app / 07)", NA, sprintf("%.0f / %.0f", e_app[["cost"]], e_07[["cost"]]))
record("Total boundary length, km (app / 07)", NA,
       sprintf("%.0f / %.0f", e_app[["boundary"]] / 1000, e_07[["boundary"]] / 1000))
record(sprintf("Objective (cost + BLM x boundary) within %.0f%%", 100 * OBJ_TOLERANCE),
       abs(rel) <= OBJ_TOLERANCE, sprintf("app vs 07: %+.2f%%", 100 * rel))

# =============================================================================
# SAVE
# =============================================================================

out_csv  <- file.path(qc_dir, sprintf("qc_app_vs_07_%s.csv", QC_SCOPE))
out_gpkg <- file.path(qc_dir, sprintf("qc_app_vs_07_%s.gpkg", QC_SCOPE))
log_df   <- do.call(rbind, results_log)
write.csv(log_df, out_csv, row.names = FALSE)

qc_sf <- st_sf(pu_id = sol07$pu_id, zone_07 = z_07, zone_app = z_app,
               agree = as.integer(agree), geometry = st_geometry(sol07))
st_write(qc_sf, out_gpkg, delete_dsn = TRUE, quiet = TRUE)

n_fail <- sum(log_df$status == "FAIL")
cat(sprintf("\n=== QC %s: %d checks, %d FAIL ===\n", QC_SCOPE,
            sum(log_df$status != "INFO"), n_fail))
cat("Results :", out_csv, "\n")
cat("Map     :", out_gpkg, "\n")

# Stop the app's background solver processes
mirai::daemons(0)
mirai::daemons(0, .compute = "display")
