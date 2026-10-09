# =============================================================================
# APP DATA PREPARATION: EXPANDED PLANNING UNITS FOR THE SHINY APP
# =============================================================================
#
# PURPOSE:
#   Builds the planning unit files the Shiny app reads. For each scope it
#   takes the workflow planning units (06a/06b/06d) and adds one column per
#   input layer per zone, so the app can rebuild cost surfaces at runtime
#   when a user changes individual layer weights.
#
# COST SCALE (IMPORTANT):
#   All costs stay on the 0-100 scale used throughout the workflow.
#     cost_bio / cost_refs / cost_agri
#       copied unchanged from the workflow planning units (06d), so the
#       app's default solve uses exactly the same costs as 07.
#     {layer_id}_{zone}
#       mean reclassified value (0-100) per planning unit, no rescaling.
#       NA where the layer has no data in that planning unit (v2.3).
#   At runtime, the app computes a custom cost as the NA-aware weighted mean
#   of these per-layer columns (layers with no data in a planning unit are
#   left out there), the same rule 03b v2 applies per raster cell. A custom
#   solve with the default weights therefore closely reproduces the default
#   costs (checked by validate_province()).
#
# CHANGE LOG:
#   v2: Removed per-province min-max stretching of each layer and of each
#       zone composite, and stopped recomputing composites here. Stretching
#       changed effective layer weights and the relative scale of the three
#       zones, so app solutions differed from 07 and from the method as
#       documented, and a given BLM was ~100x stronger in the app than in
#       the calibration (08). Requires the matching change in app.R.
#
#   v2.1: Also copies each scope's boundary matrix (06c) and writes a scope
#       outline into data/app (prepare_support_files()), so the app reads
#       only from data/app. Replaces the separate data/provinces/.../
#       precomputed and boundary files the app previously read.
#
#   v2.2: Per-layer columns extracted with exactextractr::exact_extract()
#       (area-weighted mean, one pass per zone stack) instead of
#       terra::extract(). ~6x faster per layer and memory-bounded; on KZN
#       r = 0.9996 vs terra, median abs diff 0 (0-100 scale).
#
#   v2.3 (Oct 2026): Per-layer columns keep NA where a layer has no data in
#       a planning unit (v2.2 filled them with the layer mean). Needed for
#       layers with partial coverage, e.g. the Western Cape succulent
#       richness layers, which only cover the succulent belt: filling gave
#       the rest of the province the belt's average richness. The app's
#       custom-weight rebuild (app.R v5) and validate_province() use the
#       NA-aware weighted mean, matching 03b v2. Per-layer NA shares are
#       reported. cost_* now come from 06d (area-weighted, NA-aware
#       composites).
#
# INPUT:
#   data/planning_units/{scope}/pu_{scope}.gpkg          (06a grid, 06b locks, 06d costs)
#   data/planning_units/{scope}/boundary_matrix_{scope}.rds (from 06c)
#   data/boundaries/{scope}.shp (national: sa_national.shp)
#   data/reclassified/{scope}/{zone}/{layer_id}.tif      (from 02)
#   weights/{scope}_weights.csv                          (from 03a)
#
# OUTPUT:
#   {APP_PU_DIR}/{scope}/spatial/planning_units.gpkg
#   {APP_PU_DIR}/{scope}/precomputed/boundary_matrix.rds
#   {APP_PU_DIR}/{scope}/spatial/boundary.gpkg
#
# USAGE:
#   check_rasters("eastern_cape")        # confirm inputs exist
#   prepare_province("eastern_cape", overwrite = TRUE)   # one scope
#   prepare_support_files("eastern_cape")  # boundary matrix + outline only
#   validate_province("eastern_cape")    # checks, incl. cost consistency
#   prepare_all_provinces(overwrite = TRUE)   # all scopes (run overnight)
#
# RUNTIME: minutes for small provinces; ~1-5 h for Northern Cape and
#   national (extraction time grows with scope width).
#
# =============================================================================

library(sf)
library(terra)
library(exactextractr)
library(dplyr)
library(readr)
library(here)

sf::sf_use_s2(FALSE)
#terra::setGDALconfig("GDAL_NUM_THREADS", "ALL_CPUS")
#terra::terraOptions(threads = 8)

# =============================================================================
# CONFIG
# =============================================================================

base_dir       <- here::here()
WF_PU_DIR      <- file.path(base_dir, "data/planning_units")
WF_WEIGHTS_DIR <- file.path(base_dir, "weights")
WF_RECLASS_DIR <- file.path(base_dir, "data/reclassified")
WF_BOUNDS_DIR  <- file.path(base_dir, "data/boundaries")

ALBERS_CRS <- "ESRI:102022"

# Where the app reads its planning units from; must match app.R
APP_PU_DIR     <- file.path(base_dir, "data/app/provinces")

ZONES <- c("bio", "refs", "agri")

PROVINCES <- c(
  "national",
  "eastern_cape",
  "free_state",
  "gauteng",
  "kwazulu_natal",
  "limpopo",
  "mpumalanga",
  "north_west",
  "northern_cape",
  "western_cape"
)

# NA-aware weighted mean of per-layer columns (as 03b v2 and app.R v5).
# m: matrix of layer values (PUs x layers, NA = no data); w: weights.
na_weighted_mean <- function(m, w) {
  has <- !is.na(m)
  m[!has] <- 0
  num <- as.vector(m %*% w)
  den <- as.vector(has %*% w)
  out <- num / den
  out[!is.finite(out)] <- NA
  out
}

# =============================================================================
# CORE FUNCTION: Process a single scope
# =============================================================================

prepare_province <- function(province, overwrite = FALSE) {

  cat("\n", strrep("=", 60), "\n")
  cat("Processing:", province, "\n")
  cat(strrep("=", 60), "\n")

  out_path <- file.path(APP_PU_DIR, province, "spatial", "planning_units.gpkg")
  if (file.exists(out_path) && !overwrite) {
    cat("  Output already exists. Set overwrite = TRUE to reprocess.\n")
    cat("  Refreshing support files only.\n")
    prepare_support_files(province)
    return(invisible(NULL))
  }

  # --- Weights ---
  weights_path <- file.path(WF_WEIGHTS_DIR, paste0(province, "_weights.csv"))
  if (!file.exists(weights_path)) {
    warning("Weights CSV not found: ", weights_path, " - skipping.")
    return(invisible(NULL))
  }
  weights <- read_csv(weights_path, show_col_types = FALSE)

  # --- Workflow planning units (grid 06a, locks 06b, costs 06d) ---
  pu_path <- file.path(WF_PU_DIR, province, paste0("pu_", province, ".gpkg"))
  if (!file.exists(pu_path)) {
    warning("PU GPKG not found: ", pu_path, " - skipping.")
    return(invisible(NULL))
  }

  cat("  Loading workflow planning units...\n")
  pu <- st_read(pu_path, quiet = TRUE)
  cat("  PUs loaded:", nrow(pu), "\n")

  required <- c("pu_id", "cost_bio", "cost_refs", "cost_agri",
                "locked_pa", "locked_refs", "locked_agri")
  missing_cols <- setdiff(required, names(pu))
  if (length(missing_cols) > 0) {
    stop("Planning units missing columns (re-run 06a/06b/06d): ",
         paste(missing_cols, collapse = ", "))
  }

  # --- Extract per-layer, per-zone values (0-100, no rescaling) ---
  layer_cols  <- list()
  missing_log <- list()
  na_log      <- list()

  cat("  Extracting per-layer values (one stacked extraction per zone)...\n")

  for (zone in ZONES) {

    include_col  <- paste0("include_", zone)
    zone_dir     <- file.path(WF_RECLASS_DIR, province, zone)
    zone_weights <- weights %>%
      filter(.data[[include_col]] == TRUE | .data[[include_col]] == "TRUE")

    if (nrow(zone_weights) == 0) {
      cat("  [SKIP] No layers for zone:", zone, "\n")
      next
    }

    valid_ids   <- character(0)
    valid_paths <- character(0)
    for (layer_id in zone_weights$layer_id) {
      raster_path <- file.path(zone_dir, paste0(layer_id, ".tif"))
      if (file.exists(raster_path)) {
        valid_ids   <- c(valid_ids, layer_id)
        valid_paths <- c(valid_paths, raster_path)
      } else {
        cat("    [MISSING]", zone, "/", layer_id, "\n")
        missing_log[[length(missing_log) + 1]] <- list(zone = zone, layer_id = layer_id)
      }
    }
    if (length(valid_paths) == 0) {
      cat("  [SKIP] No valid rasters for zone:", zone, "\n")
      next
    }

    cat(sprintf("  [%s] Extracting %d rasters (exact_extract, one pass)...\n",
                toupper(zone), length(valid_paths)))

    t0      <- Sys.time()
    stack   <- rast(valid_paths)
    names(stack) <- valid_ids
    pu_proj <- st_transform(pu, crs(stack))

    # Area-weighted mean per PU; coverage computed once and reused for all
    # layers. Reads in bounded chunks, so stacking does not blow up memory.
    extracted <- exact_extract(stack, pu_proj, "mean", progress = FALSE)
    if (!is.data.frame(extracted)) extracted <- data.frame(extracted)  # 1-layer zone

    for (i in seq_along(valid_ids)) {
      vals <- extracted[[i]]   # columns are in layer order
      # v2.3: keep NA (layer has no data in the PU); the app's NA-aware
      # weighted mean leaves the layer out there, as 03b does per cell
      vals[is.nan(vals)] <- NA
      col <- paste0(valid_ids[i], "_", zone)
      layer_cols[[col]] <- vals
      na_log[[col]] <- mean(is.na(vals))
    }

    cat(sprintf("  [%s] Done - %d layers extracted (%.1f min)\n",
                toupper(zone), length(valid_ids),
                as.numeric(difftime(Sys.time(), t0, units = "mins"))))
    rm(stack, extracted, pu_proj); gc()
  }

  if (length(missing_log) > 0) {
    cat("\n  WARNING - missing rasters (", length(missing_log), "):\n")
    for (m in missing_log) cat("     ", m$zone, "/", m$layer_id, "\n")
  }

  na_share <- unlist(na_log)
  if (any(na_share > 0)) {
    cat("\n  Layer columns with NA (no data in some PUs; left out of the weighted mean there):\n")
    for (col in names(na_share)[na_share > 0])
      cat(sprintf("     %-45s %6.2f%% of PUs\n", col, 100 * na_share[[col]]))
  }

  # --- Assemble output: workflow columns + per-layer columns ---
  cat("\n  Binding", length(layer_cols), "layer columns...\n")
  pu_out <- cbind(pu, as.data.frame(layer_cols))

  id_cols        <- intersect(c("pu_id", "province", "Area_km2"), names(pu_out))
  locked_cols    <- c("locked_pa", "locked_refs", "locked_agri")
  composite_cols <- c("cost_bio", "cost_refs", "cost_agri")
  pu_out <- pu_out[, c(id_cols, locked_cols, composite_cols, names(layer_cols))]

  out_dir <- dirname(out_path)
  if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

  cat("  Writing output GPKG...\n")
  st_write(pu_out, out_path, delete_dsn = TRUE, quiet = TRUE)

  cat(sprintf("  Done: %s | PUs: %d | Cols: %d | Size: %.1f MB\n",
              basename(out_path), nrow(pu_out), ncol(pu_out) - 1,
              file.size(out_path) / 1e6))

  prepare_support_files(province)

  invisible(pu_out)
}

# =============================================================================
# SUPPORT FILES: boundary matrix and scope outline
# =============================================================================
# The app also needs, per scope, the 06c boundary matrix (BLM) and an outline
# of the scope (preview map, clipping of display layers). Both are placed in
# data/app so the app reads only from there. The matrix is copied unchanged:
# prepare_province() keeps the 06a row order, so it stays aligned with the
# planning units (the app also checks the dimensions).

prepare_support_files <- function(province) {

  scope_dir <- file.path(APP_PU_DIR, province)

  # --- Boundary matrix (06c) ---
  bm_src <- file.path(WF_PU_DIR, province, paste0("boundary_matrix_", province, ".rds"))
  bm_dst <- file.path(scope_dir, "precomputed", "boundary_matrix.rds")
  if (file.exists(bm_src)) {
    dir.create(dirname(bm_dst), showWarnings = FALSE, recursive = TRUE)
    file.copy(bm_src, bm_dst, overwrite = TRUE)
    cat("  [OK] Boundary matrix copied\n")
  } else {
    cat("  [MISSING] Boundary matrix (run 06c):", bm_src, "\n")
  }

  # --- Scope outline (WGS84, lightly simplified; display only) ---
  bnd_name <- if (province == "national") "sa_national" else province
  bnd_src  <- file.path(WF_BOUNDS_DIR, paste0(bnd_name, ".shp"))
  bnd_dst  <- file.path(scope_dir, "spatial", "boundary.gpkg")
  if (file.exists(bnd_src)) {
    outline <- st_read(bnd_src, quiet = TRUE) %>%
      st_transform(ALBERS_CRS) %>%
      st_union() %>%
      st_simplify(dTolerance = 100, preserveTopology = TRUE) %>%
      st_make_valid() %>%
      st_transform(4326)
    dir.create(dirname(bnd_dst), showWarnings = FALSE, recursive = TRUE)
    st_write(st_sf(geometry = outline), bnd_dst, delete_dsn = TRUE, quiet = TRUE)
    cat("  [OK] Scope outline written\n")
  } else {
    cat("  [MISSING] Boundary shapefile:", bnd_src, "\n")
  }

  invisible(NULL)
}

# =============================================================================
# BATCH FUNCTION
# =============================================================================

prepare_all_provinces <- function(overwrite = FALSE) {
  cat("\nStarting app planning unit preparation\n")
  cat("Time started:", format(Sys.time()), "\n")
  for (province in PROVINCES) {
    tryCatch(
      prepare_province(province, overwrite = overwrite),
      error = function(e) cat("  ERROR in", province, ":", conditionMessage(e), "\n")
    )
  }
  cat("\nAll scopes complete.\n")
  cat("Time finished:", format(Sys.time()), "\n")
}

# =============================================================================
# VALIDATION
# =============================================================================
# Includes a consistency check: rebuilding each zone cost from the per-layer
# columns with the default weights (NA-aware, as the app does for custom
# weights) should closely match the workflow cost columns. Small differences
# are expected because 03b averages per raster cell and the rebuild averages
# per planning unit (they differ only where a layer covers part of a PU).

validate_province <- function(province) {

  out_path <- file.path(APP_PU_DIR, province, "spatial", "planning_units.gpkg")
  if (!file.exists(out_path)) {
    cat("Output not found:", out_path, "\n")
    return(invisible(NULL))
  }

  pu      <- st_read(out_path, quiet = TRUE)
  weights <- read_csv(file.path(WF_WEIGHTS_DIR, paste0(province, "_weights.csv")),
                      show_col_types = FALSE)

  cat("\n=== VALIDATION:", province, "===\n")
  cat("Rows        :", nrow(pu), "\n")
  cat("Columns     :", ncol(pu) - 1, "(excl. geom)\n")
  cat("CRS         :", st_crs(pu)$input, "\n")
  cat("Locked PA   :", sum(pu$locked_pa,   na.rm = TRUE), "\n")
  cat("Locked REFS :", sum(pu$locked_refs, na.rm = TRUE), "\n")
  cat("Locked AGRI :", sum(pu$locked_agri, na.rm = TRUE), "\n")

  bm_path <- file.path(APP_PU_DIR, province, "precomputed", "boundary_matrix.rds")
  if (file.exists(bm_path)) {
    bm_n <- nrow(readRDS(bm_path))
    cat("Boundary mat:", bm_n, "rows",
        if (bm_n == nrow(pu)) "[OK]" else "[FAIL: does not match PU count]", "\n")
  } else {
    cat("Boundary mat: [MISSING]\n")
  }

  cat("\nCost consistency (NA-aware default-weight rebuild vs workflow cost):\n")
  for (zone in ZONES) {
    wcol <- paste0(zone, "_weight"); icol <- paste0("include_", zone)
    zw <- weights %>%
      filter(.data[[icol]] == TRUE | .data[[icol]] == "TRUE", !is.na(.data[[wcol]]))
    cols <- paste0(zw$layer_id, "_", zone)
    keep <- cols %in% names(pu)
    if (!any(keep)) { cat(sprintf("  %-5s: no layer columns\n", zone)); next }

    m       <- as.matrix(st_drop_geometry(pu)[, cols[keep], drop = FALSE])
    rebuilt <- na_weighted_mean(m, zw[[wcol]][keep])
    target  <- pu[[paste0("cost_", zone)]]

    cat(sprintf("  %-5s: r = %.4f | median abs diff = %.2f | 95th pct abs diff = %.2f | PUs with no layer data: %d\n",
                zone, cor(rebuilt, target, use = "complete.obs"),
                median(abs(rebuilt - target), na.rm = TRUE),
                quantile(abs(rebuilt - target), 0.95, na.rm = TRUE),
                sum(is.na(rebuilt))))
  }

  na_total <- sum(is.na(pu$cost_bio)) + sum(is.na(pu$cost_refs)) + sum(is.na(pu$cost_agri))
  cat(if (na_total > 0) sprintf("\nWARNING: %d NA values in cost columns\n", na_total)
      else "\nNo NA values in cost columns\n")

  layer_cols <- grep("_(bio|refs|agri)$", names(pu), value = TRUE)
  layer_cols <- setdiff(layer_cols, c("locked_refs", "locked_agri",
                                      "cost_bio", "cost_refs", "cost_agri"))
  layer_df   <- st_drop_geometry(pu)[, layer_cols, drop = FALSE]
  na_share   <- colMeans(is.na(layer_df))
  all_na     <- layer_cols[na_share == 1]
  zero_cols  <- layer_cols[na_share < 1 &
                             sapply(layer_cols, function(col) all(layer_df[[col]] == 0, na.rm = TRUE))]
  part_na    <- layer_cols[na_share > 0 & na_share < 1]

  if (length(all_na) > 0) {
    cat("WARNING: layer columns with no data at all (check extraction):\n")
    for (z in all_na) cat("    ", z, "\n")
  }
  if (length(zero_cols) > 0) {
    cat("WARNING: all-zero layer columns (check extraction):\n")
    for (z in zero_cols) cat("    ", z, "\n")
  }
  if (length(part_na) > 0) {
    cat("Layer columns with partial coverage (NA left out of the weighted mean):\n")
    for (z in part_na) cat(sprintf("     %-45s %6.2f%% of PUs NA\n", z, 100 * na_share[[z]]))
  }
  if (length(all_na) + length(zero_cols) == 0) cat("No all-zero or all-NA layer columns\n")
}

# =============================================================================
# QUICK RASTER CHECK
# =============================================================================

check_rasters <- function(province) {
  weights <- read_csv(file.path(WF_WEIGHTS_DIR, paste0(province, "_weights.csv")),
                      show_col_types = FALSE)
  cat("\n=== RASTER CHECK:", province, "===\n")
  found <- 0; missing <- 0
  for (zone in ZONES) {
    icol <- paste0("include_", zone)
    for (layer_id in weights$layer_id[weights[[icol]] == TRUE | weights[[icol]] == "TRUE"]) {
      if (file.exists(file.path(WF_RECLASS_DIR, province, zone, paste0(layer_id, ".tif")))) {
        found <- found + 1
      } else {
        cat("  [MISSING]", zone, "/", layer_id, "\n"); missing <- missing + 1
      }
    }
  }
  cat("  Found  :", found, "\n  Missing:", missing, "\n")
  if (missing == 0) cat("  All rasters present\n")
}
