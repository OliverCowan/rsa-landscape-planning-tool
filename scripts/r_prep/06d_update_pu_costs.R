# =============================================================================
# 06d: UPDATE PLANNING UNIT COSTS FROM THE COMPOSITES (Oct 2026)
# =============================================================================
#
# PURPOSE:
#   Re-extracts cost_bio / cost_refs / cost_agri into the EXISTING planning
#   unit GeoPackages from the composites written by 03b. Use this instead of
#   re-running 06a after a change to the composites: 06a rebuilds the hexagon
#   grid, and any change in the grid would break the lock overlaps (06b) and
#   the boundary matrices (06c). Here the geometry, pu_id, row order and all
#   other columns are kept exactly as they are; only the three cost columns
#   are replaced.
#
# EXTRACTION:
#   Area-weighted mean of the composite cells within each hexagon
#   (exactextractr::exact_extract, "mean"), with the hexagons transformed to
#   the composite's CRS (WGS84), as in 06b and prepare_v2. NoData cells are
#   ignored. 06a instead reprojected the composite to Albers (bilinear) and
#   took the mean of cells whose centres fall inside each hexagon, so values
#   change slightly even where the composite did not.
#
# NA HANDLING (as 06a):
#   PUs with no composite data (mostly edge hexagons over the sea) are filled
#   from a 3x3 focal mean of the composite (up to 5 iterations), and any left
#   over get the scope mean of that cost column.
#
# SAFETY:
#   The original file is copied once to pu_{scope}_pre_06d.gpkg (not
#   overwritten on later runs). The updated file is written to a temporary
#   GeoPackage first, checked (same rows, same pu_id order) and only then
#   swapped in. A comparison with the previous costs is written to
#   data/planning_units/cost_update_06d.csv.
#
# INPUT:
#   data/planning_units/{scope}/pu_{scope}.gpkg        (06a, 06b)
#   data/composite/{scope}/{zone}_composite.tif         (03b v2)
#
# OUTPUT:
#   data/planning_units/{scope}/pu_{scope}.gpkg        (cost_* replaced)
#   data/planning_units/{scope}/pu_{scope}_pre_06d.gpkg (backup, first run only)
#   data/planning_units/cost_update_06d.csv
#
# NEXT: prepare_v2_planning_units.R for the same scopes, then validation.
# =============================================================================

library(sf)
library(terra)
library(exactextractr)
library(dplyr)
library(readr)
library(here)
sf::sf_use_s2(FALSE)

# =============================================================================
# USER SETTINGS
# =============================================================================

RUN_SCOPES <- "all"   # "all" or e.g. c("north_west")

# =============================================================================
# PATHS
# =============================================================================

base_dir      <- here::here()
composite_dir <- file.path(base_dir, "data/composite")
pu_dir        <- file.path(base_dir, "data/planning_units")

tmp_dir <- if (.Platform$OS.type == "windows") "C:/Temp/terra_tmp" else
  file.path(tempdir(), "terra_tmp")
dir.create(tmp_dir, showWarnings = FALSE, recursive = TRUE)
terraOptions(memfrac = 0.75, tempdir = tmp_dir)

all_scopes <- c("national", "eastern_cape", "free_state", "gauteng",
                "kwazulu_natal", "limpopo", "mpumalanga", "north_west",
                "northern_cape", "western_cape")
scopes <- if (identical(RUN_SCOPES, "all")) all_scopes else RUN_SCOPES
zones  <- c("bio", "refs", "agri")

report <- list()

for (scope in scopes) {

  cat(sprintf("\n=== %s ===\n", toupper(scope)))
  pu_path <- file.path(pu_dir, scope, sprintf("pu_%s.gpkg", scope))
  if (!file.exists(pu_path)) { cat("  [SKIP] no PU file\n"); next }

  comp_paths <- setNames(file.path(composite_dir, scope,
                                   paste0(zones, "_composite.tif")), zones)
  if (!all(file.exists(comp_paths))) {
    cat("  [SKIP] missing composite(s):",
        paste(zones[!file.exists(comp_paths)], collapse = ", "), "\n")
    next
  }

  layer_name <- st_layers(pu_path)$name[1]
  pu <- st_read(pu_path, layer = layer_name, quiet = TRUE)
  n_pu <- nrow(pu)
  ids_before <- pu$pu_id
  cat(sprintf("  %d PUs (layer '%s')\n", n_pu, layer_name))

  bak <- sub("\\.gpkg$", "_pre_06d.gpkg", pu_path)
  if (!file.exists(bak)) {
    file.copy(pu_path, bak)
    cat(sprintf("  Backup: %s\n", basename(bak)))
  }

  pu_ext <- NULL   # PUs in the composites' CRS, built once
  for (zone in zones) {
    col <- paste0("cost_", zone)
    r   <- rast(comp_paths[[zone]])
    if (is.null(pu_ext)) pu_ext <- st_transform(st_geometry(pu), crs(r))

    t0 <- Sys.time()
    v  <- exact_extract(r, pu_ext, "mean", progress = FALSE)
    v[is.nan(v)] <- NA

    # NA fill, as 06a: focal mean of the composite, then the scope mean
    n_na <- sum(is.na(v)); n_focal <- 0
    if (n_na > 0) {
      r_f <- r
      for (iter in 1:5) {
        before <- global(is.na(r_f), "sum")[1, 1]
        r_f <- focal(r_f, w = 3, fun = "mean", na.policy = "only", na.rm = TRUE)
        if (global(is.na(r_f), "sum")[1, 1] == before) break
      }
      na_idx <- which(is.na(v))
      v[na_idx] <- exact_extract(r_f, pu_ext[na_idx], "mean", progress = FALSE)
      v[is.nan(v)] <- NA
      n_focal <- n_na - sum(is.na(v))
      rm(r_f)
    }
    n_mean <- sum(is.na(v))
    if (n_mean > 0) v[is.na(v)] <- mean(v, na.rm = TRUE)

    old <- if (col %in% names(pu)) pu[[col]] else rep(NA_real_, n_pu)
    report[[length(report) + 1]] <- data.frame(
      scope = scope, zone = zone, n_pu = n_pu,
      na_filled_focal = n_focal, na_filled_mean = n_mean,
      r_vs_previous   = suppressWarnings(cor(old, v, use = "complete.obs")),
      mean_change     = mean(v - old, na.rm = TRUE),
      mean_abs_change = mean(abs(v - old), na.rm = TRUE),
      max_abs_change  = max(abs(v - old), na.rm = TRUE),
      min = min(v), max = max(v))
    pu[[col]] <- v

    cat(sprintf("  [OK] %-9s %.1f min | NA filled: %d focal, %d mean | r vs previous %.4f | mean change %+.2f\n",
                col, as.numeric(difftime(Sys.time(), t0, units = "mins")),
                n_focal, n_mean, tail(report, 1)[[1]]$r_vs_previous,
                tail(report, 1)[[1]]$mean_change))
    rm(r); gc()
  }

  # Write to a temporary file, check, then swap in
  tmp_path <- sub("\\.gpkg$", "_06d_tmp.gpkg", pu_path)
  if (file.exists(tmp_path)) file.remove(tmp_path)
  st_write(pu, tmp_path, layer = layer_name, quiet = TRUE)
  chk <- st_read(tmp_path, layer = layer_name, quiet = TRUE)
  if (nrow(chk) != n_pu || !identical(chk$pu_id, ids_before))
    stop(sprintf("%s: written file differs in rows or pu_id order; original left in place", scope))
  rm(chk)
  file.remove(pu_path)
  file.rename(tmp_path, pu_path)
  cat("  Written:", basename(pu_path), "\n")
  unlink(list.files(tmp_dir, full.names = TRUE, recursive = TRUE))
}

report_df <- bind_rows(report)
out_csv <- file.path(pu_dir, "cost_update_06d.csv")
if (file.exists(out_csv) && nrow(report_df) > 0) {
  prev <- read_csv(out_csv, show_col_types = FALSE)
  report_df <- bind_rows(prev %>% filter(!scope %in% report_df$scope), report_df)
}
write_csv(report_df, out_csv)
cat(sprintf("\nReport: %s\n", out_csv))
print(as.data.frame(report_df %>% mutate(across(where(is.numeric), ~ round(.x, 4)))),
      row.names = FALSE)
