# =============================================================================
# DIAGNOSTIC: find where prepare_province() crashes (one scope)
# =============================================================================
# Writes a line to a log file BEFORE each risky step. The file is reopened on
# every write, so it survives an R crash: the last line in the log is the
# step that killed R.
#
# Stage 1: open each raster and extract a small PU subset (finds a bad raster
#          quickly)
# Stage 2: full extraction, one layer at a time (as in prepare_v2)
# Stage 3: bind columns and write the GPKG to a temp folder OUTSIDE OneDrive
#
# Log: outputs/diag_{scope}.txt
# =============================================================================

library(sf)
library(terra)
library(dplyr)
library(readr)
library(here)
sf::sf_use_s2(FALSE)

PROVINCE <- "kwazulu_natal"
TEST_N   <- 1000   # PUs used in the quick per-layer test (stage 1)

base_dir       <- here::here()
WF_PU_DIR      <- file.path(base_dir, "data/planning_units")
WF_WEIGHTS_DIR <- file.path(base_dir, "weights")
WF_RECLASS_DIR <- file.path(base_dir, "data/reclassified")
ZONES          <- c("bio", "refs", "agri")

log_file <- file.path(base_dir, "outputs", paste0("diag_", PROVINCE, ".txt"))
dir.create(dirname(log_file), showWarnings = FALSE, recursive = TRUE)
if (file.exists(log_file)) file.remove(log_file)

logmsg <- function(fmt, ...) {
  msg <- paste0(format(Sys.time(), "%H:%M:%S"), "  ", sprintf(fmt, ...))
  cat(msg, "\n")
  cat(msg, "\n", file = log_file, append = TRUE)
}
r_mem <- function() sum(gc()[, 2])   # MB used by R's heap (not GDAL's cache)

logmsg("R %s | terra %s | sf %s | GDAL %s",
       as.character(getRversion()), as.character(packageVersion("terra")),
       as.character(packageVersion("sf")), terra::gdal())
logmsg("Scope: %s", PROVINCE)

# --- Inputs -----------------------------------------------------------------
weights <- read_csv(file.path(WF_WEIGHTS_DIR, paste0(PROVINCE, "_weights.csv")),
                    show_col_types = FALSE)
logmsg("Weights: %d rows", nrow(weights))

pu_path <- file.path(WF_PU_DIR, PROVINCE, paste0("pu_", PROVINCE, ".gpkg"))
logmsg("Reading PUs: %s", pu_path)
pu <- st_read(pu_path, quiet = TRUE)
pu_vect <- vect(pu)
logmsg("PUs: %d | R heap %.0f MB", nrow(pu), r_mem())

# --- Layer list (same selection as prepare_v2) --------------------------------
layers <- list()
for (zone in ZONES) {
  icol <- paste0("include_", zone)
  ids  <- weights$layer_id[which(weights[[icol]] %in% c(TRUE, "TRUE"))]
  for (id in ids) {
    layers[[length(layers) + 1]] <- list(
      zone = zone, id = id,
      path = file.path(WF_RECLASS_DIR, PROVINCE, zone, paste0(id, ".tif")))
  }
}
logmsg("Layers listed: %d", length(layers))

# --- Stage 1: each raster on a small subset ----------------------------------
logmsg("=== STAGE 1: open each raster + extract %d PUs ===", TEST_N)
pu_sub <- pu_vect[seq_len(min(TEST_N, nrow(pu)))]

for (L in layers) {
  if (!file.exists(L$path)) { logmsg("  [MISSING] %s/%s", L$zone, L$id); next }
  logmsg("  %s/%s: opening (%.1f MB on disk)", L$zone, L$id, file.size(L$path) / 1e6)
  r <- rast(L$path)
  logmsg("    res=%s dim=%s type=%s",
         paste(signif(res(r), 4), collapse = "x"),
         paste(dim(r), collapse = "x"), paste(datatype(r), collapse = ","))
  pv <- if (!same.crs(pu_sub, r)) project(pu_sub, crs(r)) else pu_sub
  logmsg("    extracting subset")
  v <- terra::extract(r, pv, fun = "mean", na.rm = TRUE, ID = FALSE)[, 1]
  logmsg("    OK: mean = %.2f, NA = %d", mean(v, na.rm = TRUE), sum(is.na(v)))
  rm(r, pv, v); invisible(gc())
}

# --- Stage 2: full extraction, one layer at a time ---------------------------
logmsg("=== STAGE 2: full extraction, one layer at a time ===")
layer_cols <- list()

for (L in layers) {
  if (!file.exists(L$path)) next
  r  <- rast(L$path)
  pv <- if (!same.crs(pu_vect, r)) project(pu_vect, crs(r)) else pu_vect
  logmsg("  %s/%s: extracting %d PUs | R heap %.0f MB",
         L$zone, L$id, nrow(pv), r_mem())
  v <- terra::extract(r, pv, fun = "mean", na.rm = TRUE, ID = FALSE)[, 1]
  v[is.na(v)] <- mean(v, na.rm = TRUE)
  layer_cols[[paste0(L$id, "_", L$zone)]] <- v
  logmsg("    OK")
  rm(r, pv, v); invisible(gc())
}

# --- Stage 3: bind and write outside OneDrive --------------------------------
logmsg("=== STAGE 3: bind + write GPKG outside OneDrive ===")
pu_out <- cbind(pu, as.data.frame(layer_cols))
logmsg("  Bound: %d columns | R heap %.0f MB", ncol(pu_out), r_mem())

tmp_out <- file.path(tempdir(), paste0("diag_", PROVINCE, ".gpkg"))
logmsg("  Writing %s", tmp_out)
st_write(pu_out, tmp_out, delete_dsn = TRUE, quiet = TRUE)
logmsg("  OK: %.1f MB written", file.size(tmp_out) / 1e6)

logmsg("=== ALL STAGES COMPLETE: extraction and write both work ===")
