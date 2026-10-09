# =============================================================================
# 03b: COMPOSITE COST RASTER GENERATION (v2, Oct 2026)
# =============================================================================
#
# PURPOSE:
#   Generates composite cost rasters for each scope (national and provinces)
#   and zone (bio / refs / agri) as the weighted mean of the zone's
#   reclassified cost layers (0-100), using the layer weights in
#   weights/{scope}_weights.csv.
#
# NA HANDLING (v2):
#   In each cell the weighted mean uses only the layers with data in that
#   cell:
#       composite = sum(w_i * x_i over layers with data)
#                   / sum(w_i over layers with data)
#   A cell with no data in any layer (outside the scope boundary) is NA.
#   v1 divided by the sum of ALL weights, so a layer with no data in a cell
#   acted as a 0 there and pulled the composite down wherever any layer had
#   gaps. Zeros that are real values (thematic absence) still count as 0.
#
# WHEN TO RUN:
#   - After 02 (reclassification)
#   - After any change to weights/{scope}_weights.csv
#   - After adding new layers (run 03a first, then this script)
#   Then re-run 06d (PU costs), prepare_v2 and the solves.
#
# HOW TO CHANGE WEIGHTS:
#   1. Open weights/{scope}_weights.csv in Excel
#   2. Adjust bio_weight / refs_weight / agri_weight values
#   3. Set include_bio / include_refs / include_agri to FALSE to exclude a layer
#   4. Save the CSV and re-run this script (no R code changes needed)
#
# OUTPUT:
#   data/composite/{scope}/{zone}_composite.tif   (tiled GeoTIFF, Float32)
#   data/composite/composite_log.csv              (per layer)
#   data/composite/composite_summary.csv          (per scope and zone),
#     including pct_cells_partial (share of cells where at least one layer
#     has no data, i.e. where v1 and v2 differ) and, when a previous
#     composite exists, the mean and maximum change against it.
#
# CHANGES v2 (Oct 2026): NA-aware weighted mean; stop on duplicated
#   layer_id in a weights file; here::here() paths; effective weight shares
#   computed from the layers actually used; comparison with the previous
#   composite; tiled output; ASCII-only console output.
#
# =============================================================================

library(terra)
library(readr)
library(dplyr)
library(here)

# =============================================================================
# USER SETTINGS
# =============================================================================

RUN_PROVINCES <- "all"   # "all" or e.g. c("north_west", "national")
OVERWRITE     <- TRUE    # FALSE to skip composites that already exist

# =============================================================================
# PATHS
# =============================================================================

base_dir      <- here::here()
reclass_dir   <- file.path(base_dir, "data/reclassified")
composite_dir <- file.path(base_dir, "data/composite")
weights_dir   <- file.path(base_dir, "weights")
dir.create(composite_dir, showWarnings = FALSE, recursive = TRUE)

tmp_dir <- if (.Platform$OS.type == "windows") "C:/Temp/terra_tmp" else
  file.path(tempdir(), "terra_tmp")
dir.create(tmp_dir, showWarnings = FALSE, recursive = TRUE)
terraOptions(memfrac = 0.75, tempdir = tmp_dir)

GDAL_OPTS <- c("COMPRESS=LZW", "PREDICTOR=3", "TILED=YES", "BLOCKXSIZE=512",
               "BLOCKYSIZE=512", "BIGTIFF=IF_SAFER")

# =============================================================================
# SETUP
# =============================================================================

all_provinces <- c("national", "eastern_cape", "free_state", "gauteng",
                   "kwazulu_natal", "limpopo", "mpumalanga", "north_west",
                   "northern_cape", "western_cape")
provinces <- if (identical(RUN_PROVINCES, "all")) all_provinces else RUN_PROVINCES
zones     <- c("bio", "refs", "agri")

cat("=============================================================\n")
cat("  COMPOSITE COST RASTER GENERATION (v2, NA-aware weighted mean)\n")
cat("=============================================================\n")
cat(sprintf("  Scopes:    %s\n", paste(provinces, collapse = ", ")))
cat(sprintf("  Overwrite: %s\n\n", OVERWRITE))

log_rows     <- list()
summary_rows <- list()

# =============================================================================
# MAIN LOOP
# =============================================================================

for (prov in provinces) {

  cat("\n-------------------------------------------------------------\n")
  cat(sprintf("  SCOPE: %s\n", toupper(prov)))
  cat("-------------------------------------------------------------\n")

  weights_path <- file.path(weights_dir, paste0(prov, "_weights.csv"))
  if (!file.exists(weights_path)) {
    cat(sprintf("  [SKIP] No weights file: %s\n", weights_path))
    next
  }
  weights <- read_csv(weights_path, show_col_types = FALSE)

  # A layer listed twice would be counted twice (the national CBA problem)
  dups <- weights$layer_id[duplicated(weights$layer_id)]
  if (length(dups) > 0)
    stop(sprintf("Duplicated layer_id in %s: %s", basename(weights_path),
                 paste(unique(dups), collapse = ", ")))

  prov_out_dir <- file.path(composite_dir, prov)
  dir.create(prov_out_dir, showWarnings = FALSE, recursive = TRUE)

  for (zone in zones) {

    include_col <- paste0("include_", zone)
    weight_col  <- paste0(zone, "_weight")
    out_path    <- file.path(prov_out_dir, paste0(zone, "_composite.tif"))

    if (file.exists(out_path) && !OVERWRITE) {
      cat(sprintf("  [SKIP - exists] %s\n", zone))
      next
    }

    zone_layers <- weights %>%
      filter(.data[[include_col]] %in% c(TRUE, "TRUE"),
             !is.na(.data[[weight_col]]),
             .data[[weight_col]] > 0)

    if (nrow(zone_layers) == 0) {
      cat(sprintf("  [SKIP - no layers] %s\n", zone))
      next
    }
    cat(sprintf("\n  Zone: %s | %d candidate layers\n", toupper(zone), nrow(zone_layers)))

    # --- Pre-flight: which rasters exist and have data -----------------------
    valid_ids <- c(); valid_paths <- c(); valid_weights <- c(); skipped <- 0
    for (i in seq_len(nrow(zone_layers))) {
      layer_id <- zone_layers$layer_id[i]
      weight   <- zone_layers[[weight_col]][i]
      f        <- file.path(reclass_dir, prov, zone, paste0(layer_id, ".tif"))

      status <- if (!file.exists(f)) "skipped - missing raster" else {
        ok <- tryCatch(global(rast(f), "notNA")[1, 1] > 0, error = function(e) FALSE)
        if (ok) "included" else "skipped - empty raster"
      }
      if (status == "included") {
        valid_ids     <- c(valid_ids, layer_id)
        valid_paths   <- c(valid_paths, f)
        valid_weights <- c(valid_weights, weight)
        cat(sprintf("    [OK]   %-45s weight: %.2f\n", layer_id, weight))
      } else {
        skipped <- skipped + 1
        cat(sprintf("    [SKIP] %-45s (%s)\n", layer_id, sub("skipped - ", "", status)))
      }
      log_rows[[length(log_rows) + 1]] <- data.frame(
        province = prov, zone = zone, layer_id = layer_id, weight = weight,
        status = status, effective_pct = NA_real_)
    }

    if (length(valid_paths) == 0) {
      cat(sprintf("  [FAIL] %s - no valid layers\n", zone))
      next
    }

    # Effective weight shares, from the layers actually used
    idx <- which(sapply(log_rows, function(x) x$province == prov && x$zone == zone &&
                          x$status == "included"))
    for (k in idx) log_rows[[k]]$effective_pct <-
      round(100 * log_rows[[k]]$weight / sum(valid_weights), 1)

    # --- NA-aware weighted mean ---------------------------------------------
    cat(sprintf("\n  Building stack: %d layers...\n", length(valid_paths)))
    tmp_out <- sub("\\.tif$", "_new.tif", out_path)

    result <- tryCatch({
      stack <- rast(valid_paths)
      names(stack) <- valid_ids
      w <- valid_weights

      num <- sum(stack * w, na.rm = TRUE)      # weighted sum of layers with data
      den <- sum((!is.na(stack)) * w)          # their total weight, per cell
                                               # (brackets needed: ! binds looser than *)
      composite <- ifel(den > 0, num / den, NA)

      writeRaster(composite, tmp_out, overwrite = TRUE, datatype = "FLT4S",
                  gdal = GDAL_OPTS)
      composite <- rast(tmp_out)

      rng      <- as.numeric(global(composite, "range", na.rm = TRUE))
      n_data   <- global(den > 0, "sum", na.rm = TRUE)[1, 1]
      n_part   <- global(den > 0 & den < sum(w) - 1e-9, "sum", na.rm = TRUE)[1, 1]

      # Change against the previous composite, if there is one on the same grid
      chg <- c(NA_real_, NA_real_)
      if (file.exists(out_path)) {
        old <- tryCatch(rast(out_path), error = function(e) NULL)
        if (!is.null(old) && compareGeom(old, composite, stopOnError = FALSE)) {
          d   <- abs(composite - old)
          chg <- c(global(d, "mean", na.rm = TRUE)[1, 1],
                   global(d, "max",  na.rm = TRUE)[1, 1])
        }
        rm(old)
      }

      rm(stack, num, den, composite); gc()
      list(rng = rng, pct_part = 100 * n_part / n_data, chg = chg)
    }, error = function(e) {
      cat(sprintf("  [ERROR] %s / %s: %s\n", prov, zone, e$message))
      NULL
    })

    if (is.null(result)) {
      if (file.exists(tmp_out)) file.remove(tmp_out)
      next
    }

    # Replace the old composite only after the new one was written
    if (file.exists(out_path)) file.remove(out_path)
    file.rename(tmp_out, out_path)
    unlink(list.files(tmp_dir, full.names = TRUE, recursive = TRUE))

    cat(sprintf(paste0("  [DONE] %s | layers %d/%d | weight sum %.1f | range %.2f-%.2f",
                       " | cells with a layer gap %.1f%%%s\n"),
                toupper(zone), length(valid_paths), length(valid_paths) + skipped,
                sum(valid_weights), result$rng[1], result$rng[2], result$pct_part,
                if (is.na(result$chg[1])) "" else
                  sprintf(" | change vs previous: mean %.2f, max %.2f",
                          result$chg[1], result$chg[2])))

    summary_rows[[length(summary_rows) + 1]] <- data.frame(
      province = prov, zone = zone,
      n_included = length(valid_paths), n_skipped = skipped,
      total_weight = sum(valid_weights),
      range_min = result$rng[1], range_max = result$rng[2],
      pct_cells_partial = round(result$pct_part, 2),
      mean_change_vs_previous = result$chg[1],
      max_change_vs_previous  = result$chg[2],
      output_path = out_path)
  }
}

# =============================================================================
# LOGS AND SUMMARY
# =============================================================================

log_df     <- bind_rows(log_rows)
summary_df <- bind_rows(summary_rows)
write_csv(log_df,     file.path(composite_dir, "composite_log.csv"))
write_csv(summary_df, file.path(composite_dir, "composite_summary.csv"))

cat("\n=============================================================\n")
cat("  COMPOSITE GENERATION COMPLETE\n")
cat("=============================================================\n")
cat(sprintf("  Composites generated: %d / %d\n",
            nrow(summary_df), length(provinces) * length(zones)))
cat(sprintf("  Skipped layers:       %d\n",
            sum(log_df$status != "included", na.rm = TRUE)))

if (nrow(summary_df) > 0) {
  cat("\n  Per-scope summary:\n")
  print(as.data.frame(summary_df %>%
    select(province, zone, n_included, n_skipped, range_min, range_max,
           pct_cells_partial, mean_change_vs_previous) %>%
    arrange(province, zone)), row.names = FALSE)

  oob <- summary_df %>% filter(range_min < 0 | range_max > 100)
  if (nrow(oob) > 0) {
    cat("\n  WARNING - outside the 0-100 range:\n")
    print(as.data.frame(oob[, c("province", "zone", "range_min", "range_max")]))
  } else {
    cat("\n  OK: all composites within 0-100\n")
  }
}
