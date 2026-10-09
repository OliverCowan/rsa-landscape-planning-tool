# =============================================================================
# 08b: BLM CALIBRATION, TRANSFORMED LAND CHECK (Oct 2026)
# =============================================================================
#
# PURPOSE:
#   Checks whether the boundary penalty pulls transformed land into the
#   Conservation zone. Uses the solutions cached by 08 (no new solves, no
#   Gurobi licence needed) and the SANLC 2022 binary raster from 08a
#   (1 = transformed: cultivated 32-41, built-up and mines 47-72).
#
# METHOD:
#   Transformed fraction per PU = area-weighted mean of the binary raster
#   within each hexagon (exact_extract "mean", PUs transformed to the
#   raster CRS, as in 06d). Transformed area = fraction x Area_km2. PUs
#   with no SANLC data are left out of the percentages. The fraction is
#   cached per scope (outputs/blm_calibration/{scope}/pu_transformed.rds).
#
#   Replaces the old 09b, which used terra::extract (cell centres), an
#   approximate degree-to-km2 cell area, BLM 0 and 0.001 only, and all
#   Conservation PUs including locked protected areas (no BLM can change
#   those).
#
# METRICS, PER SCOPE x BLM:
#   - % transformed of each zone, all PUs and UNLOCKED PUs only
#   - Conservation PUs GAINED relative to BLM 0 (and lost): their area and
#     % transformed. This is the direct test. If the PUs a BLM adds to
#     Conservation are more transformed than the ones it drops, the boundary
#     term is buying compactness with unsuitable land.
#   - Change in transformed km2 in Conservation vs BLM 0, also as
#     percentage points of the Conservation zone
#   - Reference: % transformed of all unlocked PUs in the scope (what an
#     allocation blind to land cover would get)
#
#   Transformed land in REFS is not a problem (arguably desirable) and in
#   Agriculture is expected; both are reported for context only.
#
# INPUT:
#   data/planning_units/{scope}/pu_{scope}.gpkg
#   data/sanlc/sanlc_binary.tif                    (08a_sanlc_prep.R)
#   outputs/blm_calibration/{scope}/sol_blm*.rds   (08)
#   outputs/blm_calibration/blm_metrics_overall.csv (08, optional, for the summary)
#
# OUTPUT (outputs/blm_calibration/):
#   blm_transformed_zone.csv           scope x BLM x zone
#   blm_transformed_conservation.csv   scope x BLM, gained/lost and change
#   transformed_conservation.png, transformed_gained.png
#
# RUNTIME: one extraction per scope (similar to one cost layer in 06d;
#   longest for Northern Cape), then seconds. Re-runs use the cache.
# =============================================================================

# --- Project root: run from the repository root (here() finds it via .here) ---
here::i_am("scripts/app_prep/prepare_v2_planning_units.R")

library(sf)
library(terra)
library(exactextractr)
library(dplyr)
library(readr)
library(tidyr)
library(ggplot2)
library(here)
sf::sf_use_s2(FALSE)

# =============================================================================
# SETTINGS
# =============================================================================

RUN_SCOPES <- "all"                     # "all" = every scope with 08 solutions
SHOW_BLM   <- c(0, 1e-3, 3e-3, 1e-2)    # BLMs in the console summary

base_dir   <- here::here()
pu_dir     <- file.path(base_dir, "data/planning_units")
cal_dir    <- file.path(base_dir, "outputs/blm_calibration")
sanlc_path <- file.path(base_dir, "data/sanlc/sanlc_binary.tif")

ALBERS_CRS <- "ESRI:102022"
ZONE_NAMES <- c("Conservation", "REFS", "Agriculture")
ZONE_COLS  <- c(Conservation = "#2E7D32", REFS = "#1565C0", Agriculture = "#E65100")
blm_tag <- function(b) format(b, scientific = FALSE, drop0trailing = TRUE)

# =============================================================================
# SANLC
# =============================================================================

if (!file.exists(sanlc_path)) stop("sanlc_binary.tif not found. Run 08a_sanlc_prep.R first.")
sanlc <- rast(sanlc_path)
chk <- unique(spatSample(sanlc, 1e5, method = "random", na.rm = TRUE)[, 1])
if (!all(chk %in% c(0, 1)))
  stop(sprintf("sanlc_binary.tif has values other than 0/1: %s", paste(sort(chk), collapse = ", ")))
cat(sprintf("SANLC binary: res %.6f, CRS %s\n", res(sanlc)[1], crs(sanlc, describe = TRUE)$name))

all_scopes <- basename(list.dirs(cal_dir, recursive = FALSE))
all_scopes <- all_scopes[file.exists(file.path(cal_dir, all_scopes, "sol_blm0.rds"))]
scopes <- if (identical(RUN_SCOPES, "all")) all_scopes else intersect(RUN_SCOPES, all_scopes)
cat(sprintf("Scopes with 08 solutions: %s\n", paste(scopes, collapse = ", ")))

# =============================================================================
# MAIN LOOP
# =============================================================================

zone_rows <- list(); cons_rows <- list()

for (scope in scopes) {

  cat(sprintf("\n=== %s ===\n", toupper(scope)))
  sdir <- file.path(cal_dir, scope)

  pu <- st_read(file.path(pu_dir, scope, sprintf("pu_%s.gpkg", scope)), quiet = TRUE)
  if (!"Area_km2" %in% names(pu)) {
    pu_alb <- if (st_crs(pu)$input != ALBERS_CRS) st_transform(pu, ALBERS_CRS) else pu
    pu$Area_km2 <- as.numeric(st_area(pu_alb)) / 1e6; rm(pu_alb)
  }
  n <- nrow(pu)
  area <- pu$Area_km2
  unlocked <- !(as.logical(pu$locked_pa) | as.logical(pu$locked_refs) |
                as.logical(pu$locked_agri))

  # --- Transformed fraction per PU (cached) --------------------------------
  tf_file <- file.path(sdir, "pu_transformed.rds")
  if (file.exists(tf_file)) {
    tf <- readRDS(tf_file)
    if (length(tf) != n) stop(sprintf("%s: cached pu_transformed.rds has %d values, %d PUs; delete it",
                                      scope, length(tf), n))
    cat("  Transformed fraction: cached\n")
  } else {
    t0 <- Sys.time()
    g  <- st_transform(st_geometry(pu), crs(sanlc))
    tf <- exact_extract(sanlc, g, "mean", progress = FALSE)
    tf[is.nan(tf)] <- NA
    saveRDS(tf, tf_file)
    cat(sprintf("  Transformed fraction extracted: %.1f min\n",
                as.numeric(difftime(Sys.time(), t0, units = "mins"))))
  }
  rm(pu); gc()
  has <- !is.na(tf)
  cat(sprintf("  %d PUs | %d without SANLC data | %.1f%% of scope transformed | %.1f%% of unlocked PUs\n",
              n, sum(!has), 100 * sum((tf * area)[has]) / sum(area[has]),
              100 * sum((tf * area)[has & unlocked]) / sum(area[has & unlocked])))

  tstat <- function(sel) {
    ok <- sel & has
    a  <- sum(area[ok]); t <- sum(tf[ok] * area[ok])
    c(area_km2 = sum(area[sel]), transformed_km2 = t,
      pct_transformed = if (a > 0) 100 * t / a else NA_real_)
  }
  ref_all      <- tstat(rep(TRUE, n))["pct_transformed"]
  ref_unlocked <- tstat(unlocked)["pct_transformed"]

  # --- Solutions -----------------------------------------------------------
  files <- list.files(sdir, pattern = "^sol_blm.*\\.rds$", full.names = TRUE)
  sols  <- lapply(files, readRDS)
  sols  <- sols[order(sapply(sols, `[[`, "blm"))]
  bad   <- sapply(sols, function(s) length(s$zone) != n)
  if (any(bad)) stop(sprintf("%s: %d cached solutions do not match the PU count; re-run 08",
                             scope, sum(bad)))
  z0 <- sols[[which(sapply(sols, `[[`, "blm") == 0)]]$zone
  c0 <- tstat(z0 == 1)

  for (s in sols) {
    for (k in 1:3) {
      a <- tstat(s$zone == k); u <- tstat(s$zone == k & unlocked)
      zone_rows[[length(zone_rows) + 1]] <- data.frame(
        scope = scope, blm = s$blm, zone = ZONE_NAMES[k],
        area_km2 = a[["area_km2"]], transformed_km2 = a[["transformed_km2"]],
        pct_transformed = a[["pct_transformed"]],
        unlocked_area_km2 = u[["area_km2"]], unlocked_transformed_km2 = u[["transformed_km2"]],
        pct_transformed_unlocked = u[["pct_transformed"]],
        scope_pct_transformed = ref_all, scope_pct_transformed_unlocked = ref_unlocked)
    }
    cons   <- s$zone == 1
    gained <- tstat(cons & z0 != 1)
    lost   <- tstat(!cons & z0 == 1)
    cb     <- tstat(cons)
    cons_rows[[length(cons_rows) + 1]] <- data.frame(
      scope = scope, blm = s$blm,
      cons_area_km2 = cb[["area_km2"]], cons_pct_transformed = cb[["pct_transformed"]],
      gained_km2 = gained[["area_km2"]], gained_pct_transformed = gained[["pct_transformed"]],
      lost_km2   = lost[["area_km2"]],   lost_pct_transformed   = lost[["pct_transformed"]],
      change_transformed_km2 = cb[["transformed_km2"]] - c0[["transformed_km2"]],
      change_pct_points = cb[["pct_transformed"]] - c0[["pct_transformed"]],
      scope_pct_transformed_unlocked = ref_unlocked)
  }
  cat(sprintf("  Conservation at BLM 0: %.1f%% transformed (%.0f km2)\n",
              c0[["pct_transformed"]], c0[["transformed_km2"]]))
}

zone_tbl <- bind_rows(zone_rows)
cons_tbl <- bind_rows(cons_rows)
write_csv(zone_tbl, file.path(cal_dir, "blm_transformed_zone.csv"))
write_csv(cons_tbl, file.path(cal_dir, "blm_transformed_conservation.csv"))

# =============================================================================
# PLOTS
# =============================================================================

lab_scope <- function(x) toupper(gsub("_", " ", x))
blm_levels <- blm_tag(sort(unique(zone_tbl$blm)))
zone_tbl <- zone_tbl %>% mutate(scope_lab = lab_scope(scope),
                                blm_f = factor(blm_tag(blm), levels = blm_levels))
cons_tbl <- cons_tbl %>% mutate(scope_lab = lab_scope(scope),
                                blm_f = factor(blm_tag(blm), levels = blm_levels))
ref_tbl  <- zone_tbl %>% distinct(scope_lab, scope_pct_transformed_unlocked)

p1 <- ggplot(zone_tbl, aes(blm_f, pct_transformed_unlocked, colour = zone, group = zone)) +
  geom_hline(data = ref_tbl, aes(yintercept = scope_pct_transformed_unlocked),
             linetype = "dashed", colour = "grey50") +
  geom_line() + geom_point() + scale_colour_manual(values = ZONE_COLS) +
  facet_wrap(~ scope_lab, scales = "free_y") +
  labs(title = "Transformed land (SANLC 2022) in each zone, unlocked PUs",
       subtitle = "Dashed = all unlocked PUs in the scope",
       x = "BLM", y = "% transformed", colour = "Zone") +
  theme_bw(base_size = 10) + theme(axis.text.x = element_text(angle = 45, hjust = 1))
ggsave(file.path(cal_dir, "transformed_conservation.png"), p1,
       width = 12, height = 8, dpi = 300, bg = "white")

gl <- cons_tbl %>% filter(blm > 0) %>%
  select(scope_lab, blm_f, Gained = gained_pct_transformed, Lost = lost_pct_transformed) %>%
  pivot_longer(c(Gained, Lost), names_to = "type", values_to = "pct")
p2 <- ggplot(gl, aes(blm_f, pct, colour = type, group = type)) +
  geom_hline(data = ref_tbl, aes(yintercept = scope_pct_transformed_unlocked),
             linetype = "dashed", colour = "grey50") +
  geom_line() + geom_point() +
  scale_colour_manual(values = c(Gained = "#C62828", Lost = "#2E7D32")) +
  facet_wrap(~ scope_lab, scales = "free_y") +
  labs(title = "Conservation PUs gained and lost relative to BLM 0: % transformed",
       subtitle = "Gained above lost = the BLM swaps natural for transformed land. Dashed = all unlocked PUs",
       x = "BLM", y = "% transformed", colour = NULL) +
  theme_bw(base_size = 10) + theme(axis.text.x = element_text(angle = 45, hjust = 1))
ggsave(file.path(cal_dir, "transformed_gained.png"), p2,
       width = 12, height = 8, dpi = 300, bg = "white")

# =============================================================================
# CONSOLE SUMMARY
# =============================================================================

summ <- cons_tbl %>% filter(blm %in% SHOW_BLM) %>%
  transmute(scope, blm = blm_tag(blm),
            cons_pct_tr   = round(cons_pct_transformed, 2),
            change_pp     = round(change_pct_points, 2),
            change_km2    = round(change_transformed_km2, 0),
            gained_km2    = round(gained_km2, 0),
            gained_pct_tr = round(gained_pct_transformed, 1),
            lost_pct_tr   = round(lost_pct_transformed, 1),
            unlocked_pct_tr = round(scope_pct_transformed_unlocked, 1))
of <- file.path(cal_dir, "blm_metrics_overall.csv")
if (file.exists(of)) {
  ov <- read_csv(of, show_col_types = FALSE) %>%
    transmute(scope, blm = blm_tag(blm), cost_up_pct = round(pct_cost_increase, 2),
              boundary_down_pct = round(pct_boundary_reduction, 1))
  summ <- summ %>% left_join(ov, by = c("scope", "blm"))
}
cat("\n=============================================================\n")
cat("  CONSERVATION ZONE vs TRANSFORMED LAND\n")
cat("  cons_pct_tr: % of Conservation transformed | change_pp: vs BLM 0\n")
cat("  gained/lost_pct_tr: % transformed of PUs that moved in/out of Conservation\n")
cat("=============================================================\n")
print(as.data.frame(summ), row.names = FALSE)
cat(sprintf("\nOutputs: %s\n", cal_dir))
