# =============================================================================
# 02: RECLASSIFICATION OF PROCESSED RASTERS (v2, Oct 2026)
# =============================================================================
#
# ENTRY POINT OF THE WORKFLOW
#   This is the first scripted step. It assumes every input cost layer has
#   already been "processed", meaning that for each layer and each planning
#   scope (national plus the nine provinces) a single-band GeoTIFF exists at:
#
#     data/processed/{province}/{layer_id}.tif
#
#   and that each of these rasters has been:
#     - reprojected to WGS84 (EPSG:4326)
#     - resampled and snapped to the SA national template grid
#       (data/sa_national_template.tif, ~90 m / 0.000878 decimal degrees)
#     - clipped and masked to the relevant national or provincial boundary
#     - rasterised first, if the source data was a vector layer
#
#   Values are left in their original units (e.g. species counts, wind speed,
#   class codes). Rescaling to 0-100 happens in this script, not before.
#   The {layer_id} file name must exactly match the layer_id column in
#   layer_config_template.csv.
#
# LAYER REGISTRY: layer_config_template.csv (repo root)
#   One row per input layer. This script reads the following columns:
#     layer_id           unique short name; matches the .tif file name
#     status             only rows marked "confirmed" are processed
#     processing_method  binary / manual / jenks
#     jenks_classes      number of Jenks classes (defaults to 5 if blank)
#     manual_values      "value=score;value=score" remap string (manual only)
#     zone               zones the layer feeds: bio, refs, agri, or "all"
#                        (multiple zones separated by ";")
#     invert_bio / invert_refs / invert_agri
#                        TRUE where the layer is a benefit for that zone and
#                        must be inverted (100 - value) to act as a cost
#     national, eastern_cape, ... western_cape
#                        TRUE/FALSE: which scopes the layer applies to
#   The default per-zone weights (component_weight_bio / _refs / _agri)
#   are also stored here but are read by 03a, not by this script.
#   To add a new layer, add a row here and place the processed rasters in
#   data/processed/ (see also add_new_cost_layer.R).
#
# PURPOSE:
#   Reclassifies each standardised input layer to a common 0-100 cost scale,
#   separately for each zone (bio / refs / agri) in which the layer is used.
#   Three methods are supported, set per layer in layer_config_template.csv:
#     binary : presence = 100, absence = 0
#     manual : categorical remap from a "value=score;value=score" string
#     jenks  : continuous values split into n Jenks natural breaks classes,
#              then linearly rescaled to 0-100
#   Benefit layers are inverted (100 - value) per zone where flagged in the
#   config, so that all layers contribute to cost in a consistent direction.
#
# JENKS (v2):
#   - Breaks are computed once per layer per scope and shared by all zones of
#     that layer, from a reproducible random sample (seed derived from
#     BASE_SEED, layer_id and scope) of JENKS_SAMPLE cells WITH DATA, all
#     of which are used (v1 sampled NoData cells too, and classInt then
#     silently subsampled the rest to 10%, so v1 breaks came from roughly
#     600-1,000 cells).
#   - The outer breaks are anchored to the full raster minimum and maximum,
#     so no cell falls outside the classes (v1 dropped cells above the
#     sampled maximum).
#   - Zero-inflated layers (minimum 0 and at least ZERO_CLASS_SHARE (10%) of cells
#     equal to 0): zero is its own class (score 0) and the Jenks classes are
#     computed on the non-zero values only, scored from 100/(n-1) to 100
#     (e.g. 5 classes: 0 | 25 | 50 | 75 | 100). In v1 a sample of only zeros
#     flattened the whole layer to 0 (or 100 where inverted).
#   - Layers with no more distinct values than classes get one class per
#     value (class limits halfway between values).
#   - A layer with a single value across the whole scope is genuinely
#     constant: it is written as 0 (100 where inverted) and logged.
#   - Breaks, zero share and any cells lost are written to the log.
#
# INPUT:
#   layer_config_template.csv                     (layer registry)
#   data/processed/{province}/{layer_id}.tif      (standardised to template grid)
#
# OUTPUT:
#   data/reclassified/{province}/{zone}/{layer_id}.tif   (tiled GeoTIFF)
#   data/reclassified/reclassification_log_{timestamp}.csv
#
# RE-RUNNING:
#   All zone files of a layer/scope are always (re)written together, so the
#   zones of one layer never come from different runs. With OVERWRITE =
#   FALSE a layer/scope is skipped only if every zone file already exists.
#   RUN_SCOPES, RUN_LAYERS and RUN_METHODS limit what is run.
#
# CHANGES v2 (Oct 2026): seeded sample of valid cells; anchored outer breaks;
#   zero class for zero-inflated layers; one class per value for layers with
#   few values; all zones of a layer regenerated together; unmatched manual
#   codes reported; tiled output (INT1U where all scores are whole numbers);
#   breaks logged; here::here() paths; Fisher-Jenks ("fisher") by default,
#   which finds the same optimal natural breaks as "jenks" far faster.
#
# =============================================================================

library(terra)
library(readr)
library(dplyr)
library(classInt)
library(here)

# =============================================================================
# USER SETTINGS
# =============================================================================

RUN_SCOPES  <- "all"        # "all" or e.g. c("north_west")
RUN_LAYERS  <- "all"        # "all" or e.g. c("RSA_SpR_VERYHIGH")
RUN_METHODS <- c("jenks")   # "all", or any of c("binary", "manual", "jenks")
OVERWRITE   <- TRUE         # FALSE: skip layer/scopes whose zone files all exist

JENKS_SAMPLE     <- 10000   # cells with data sampled to compute the breaks
JENKS_STYLE      <- "fisher" # classInt style: "fisher" (Fisher-Jenks, same
                             # optimal natural breaks, fast) or "jenks" (very
                             # slow on 10,000 values with many classes)
ZERO_CLASS_SHARE <- 0.1     # zero share at or above which 0 is its own class
                            # (0.1, Oct 2026: species-count layers keep 0 = absent separate)
BASE_SEED        <- 20261006

# =============================================================================
# PATHS
# =============================================================================

base_dir      <- here::here()
processed_dir <- file.path(base_dir, "data/processed")
reclass_dir   <- file.path(base_dir, "data/reclassified")
config_path   <- file.path(base_dir, "layer_config_template.csv")

tmp_dir <- if (.Platform$OS.type == "windows") "C:/Temp/terra_tmp" else
  file.path(tempdir(), "terra_tmp")
dir.create(tmp_dir, showWarnings = FALSE, recursive = TRUE)
terraOptions(memfrac = 0.8, tempdir = tmp_dir)

GDAL_OPTS <- c("COMPRESS=LZW", "TILED=YES", "BLOCKXSIZE=512",
               "BLOCKYSIZE=512", "BIGTIFF=IF_SAFER")

province_map <- c("national", "eastern_cape", "free_state", "gauteng",
                  "kwazulu_natal", "limpopo", "mpumalanga", "north_west",
                  "northern_cape", "western_cape")
scopes <- if (identical(RUN_SCOPES, "all")) province_map else RUN_SCOPES

config <- read_csv(config_path, show_col_types = FALSE) %>%
  filter(status == "confirmed")

dups <- config$layer_id[duplicated(config$layer_id)]
if (length(dups) > 0)
  stop("Duplicated layer_id in layer_config_template.csv: ",
       paste(unique(dups), collapse = ", "))

if (!identical(RUN_LAYERS, "all")) {
  missing_ids <- setdiff(RUN_LAYERS, config$layer_id)
  if (length(missing_ids) > 0)
    stop("RUN_LAYERS not found among confirmed layers: ",
         paste(missing_ids, collapse = ", "))
  config <- config %>% filter(layer_id %in% RUN_LAYERS)
}

cat(sprintf("Loaded config: %d confirmed layers | scopes: %s | methods: %s\n\n",
            nrow(config), paste(scopes, collapse = ", "),
            paste(RUN_METHODS, collapse = ", ")))

# =============================================================================
# HELPERS
# =============================================================================

parse_manual_values <- function(manual_str) {
  pairs  <- strsplit(trimws(manual_str), ";")[[1]]
  result <- c()
  for (pair in pairs) {
    parts <- strsplit(trimws(pair), "=")[[1]]
    if (length(parts) != 2) next
    result[trimws(parts[1])] <- as.numeric(trimws(parts[2]))
  }
  result
}

# Reproducible seed per layer and scope (re-running one layer gives the same
# breaks as a full run)
layer_seed <- function(layer_id, scope) {
  codes <- utf8ToInt(paste(layer_id, scope, sep = "|"))
  as.integer((BASE_SEED + sum(codes * seq_along(codes))) %% .Machine$integer.max)
}

# Breaks from sampled values, anchored to the true range [lo, hi]
breaks_from_values <- function(vals, k, lo, hi) {
  u <- sort(unique(vals))
  if (length(u) <= k) {
    # Few distinct values: one class per value, limits halfway between values
    b <- c(lo, (head(u, -1) + tail(u, -1)) / 2, hi)
  } else {
    # largeN = Inf: use every sampled value. By default classInt quietly
    # subsamples to 10% when there are more than 3,000 values (v1 hid the
    # warning, so its breaks came from only ~600-1,000 cells).
    b <- suppressMessages(
      classIntervals(vals, n = k, style = JENKS_STYLE, largeN = Inf)$brks)
    b[1] <- lo
    b[length(b)] <- hi
  }
  b <- sort(unique(b))
  if (length(b) < 2) b <- c(lo - 1, hi)   # a single value: one class
  b
}

# Jenks breaks for one layer in one scope. Returns a list describing the
# classes, or NULL if the raster has no data.
compute_jenks <- function(r, jenks_n, seed) {
  g <- global(r, c("min", "max"), na.rm = TRUE)
  lo <- g[1, 1]; hi <- g[1, 2]
  if (is.na(lo)) return(NULL)
  if (lo == hi) return(list(type = "constant", value = lo, zero_share = NA))

  set.seed(seed)
  s <- spatSample(r, JENKS_SAMPLE, method = "random", na.rm = TRUE)[, 1]
  s <- s[!is.na(s)]
  zero_share <- mean(s == 0)

  if (lo == 0 && zero_share >= ZERO_CLASS_SHARE) {
    r_nz  <- ifel(r == 0, NA, r)
    nz_lo <- global(r_nz, "min", na.rm = TRUE)[1, 1]
    set.seed(seed)
    # Sparse layers can have fewer non-zero cells than JENKS_SAMPLE; all are used
    s_nz <- suppressWarnings(
      spatSample(r_nz, JENKS_SAMPLE, method = "random", na.rm = TRUE)[, 1])
    s_nz <- s_nz[!is.na(s_nz)]
    if (length(s_nz) == 0) s_nz <- c(nz_lo, hi)   # extremely sparse layer
    k  <- max(1, jenks_n - 1)
    b  <- breaks_from_values(s_nz, k, nz_lo, hi)
    nk <- length(b) - 1
    return(list(type = "jenks", zero_class = TRUE, breaks = b, n_classes = nk,
                scores = round(seq(0, 100, length.out = nk + 1))[-1],
                zero_share = zero_share))
  }

  b  <- breaks_from_values(s, jenks_n, lo, hi)
  nk <- length(b) - 1
  list(type = "jenks", zero_class = FALSE, breaks = b, n_classes = nk,
       scores = round(seq(0, 100, length.out = nk)), zero_share = zero_share)
}

# Classify r (before inversion) with the classes from compute_jenks()
apply_jenks <- function(r, jb) {
  if (jb$type == "constant") return(ifel(!is.na(r), 0, NA))
  b   <- jb$breaks
  rcl <- cbind(head(b, -1), tail(b, -1), jb$scores)
  rcl[nrow(rcl), 2] <- rcl[nrow(rcl), 2] + 1e-6   # make sure the maximum is in
  out <- classify(r, rcl, include.lowest = TRUE, others = NA)
  if (isTRUE(jb$zero_class)) out <- ifel(r == 0, 0, out)
  out
}

breaks_string <- function(jb) {
  if (is.null(jb)) return(NA_character_)
  if (jb$type == "constant") return(sprintf("constant %g", jb$value))
  paste0(if (isTRUE(jb$zero_class)) "0 | " else "",
         paste(signif(jb$breaks, 6), collapse = "; "),
         "  ->  ", paste(jb$scores, collapse = "/"))
}

# =============================================================================
# MAIN LOOP
# =============================================================================

log_rows        <- list()
skipped_missing <- c()
t_run           <- Sys.time()
dir.create(reclass_dir, showWarnings = FALSE, recursive = TRUE)
log_path <- file.path(reclass_dir, sprintf("reclassification_log_%s.csv",
                                           format(t_run, "%Y%m%d_%H%M")))
n_not_run       <- 0

for (i in seq_len(nrow(config))) {

  row         <- config[i, ]
  layer_id    <- row$layer_id
  method      <- tolower(trimws(row$processing_method))
  jenks_n     <- ifelse(is.na(row$jenks_classes), 5, as.integer(row$jenks_classes))
  manual_vals <- ifelse(is.na(row$manual_values), "", trimws(row$manual_values))

  if (!identical(RUN_METHODS, "all") && !(method %in% RUN_METHODS)) {
    n_not_run <- n_not_run + 1
    next
  }

  zone <- tolower(trimws(row$zone))
  active_components <- if (grepl("all", zone)) c("bio", "refs", "agri") else
    trimws(strsplit(zone, ";")[[1]])

  target_scopes <- scopes[sapply(scopes, function(p) {
    v <- row[[p]]
    !is.null(v) && !is.na(v) && isTRUE(as.logical(v))
  })]

  cat(sprintf("\n[%d/%d] %s | method: %s | zones: %s\n",
              i, nrow(config), layer_id, method,
              paste(active_components, collapse = "/")))

  for (prov in target_scopes) {

    in_path <- file.path(processed_dir, prov, paste0(layer_id, ".tif"))
    if (!file.exists(in_path)) {
      skipped_missing <- c(skipped_missing, sprintf("%s / %s", layer_id, prov))
      cat(sprintf("  [SKIP - no processed file] %s\n", prov))
      next
    }

    out_paths <- setNames(file.path(reclass_dir, prov, active_components,
                                    paste0(layer_id, ".tif")),
                          active_components)
    if (!OVERWRITE && all(file.exists(out_paths))) {
      cat(sprintf("  [SKIP - all zones exist] %s\n", prov))
      next
    }

    t_ls <- Sys.time()
    r <- tryCatch(rast(in_path), error = function(e) {
      cat(sprintf("  [ERROR loading] %s: %s\n", prov, e$message)); NULL
    })
    if (is.null(r)) next

    # --- One classification per layer/scope, shared by all zones -----------
    jb <- NULL; note <- ""; integer_scores <- TRUE
    base <- tryCatch({
      if (method == "binary") {
        ifel(r == 0, 0, 100)

      } else if (method == "manual") {
        if (manual_vals == "") stop("manual_values required for method 'manual'")
        int_map <- parse_manual_values(manual_vals)
        from <- as.numeric(names(int_map)); to <- as.numeric(int_map)
        integer_scores <- all(to == round(to))
        present   <- unique(r)[, 1]
        unmatched <- setdiff(present, from)
        if (length(unmatched) > 0) {
          integer_scores <- FALSE   # raw codes kept: do not force to INT1U
          note <- sprintf("unmatched codes passed through unchanged: %s",
                          paste(head(unmatched, 10), collapse = ";"))
          cat(sprintf("  [WARN] %s: %s\n", prov, note))
        }
        subst(r, from, to)

      } else if (method == "jenks") {
        jb <- compute_jenks(r, jenks_n, layer_seed(layer_id, prov))
        if (is.null(jb)) stop("no valid values")
        if (jb$type == "constant") {
          note <- sprintf("constant layer (value %g): written as 0", jb$value)
          cat(sprintf("  [CONSTANT] %s: %s\n", prov, note))
        }
        apply_jenks(r, jb)

      } else stop(sprintf("unknown processing_method '%s'", method))
    }, error = function(e) {
      cat(sprintf("  [ERROR] %s: %s\n", prov, e$message)); e
    })

    if (inherits(base, "error")) {
      log_rows[[length(log_rows) + 1]] <- data.frame(
        layer_id = layer_id, scope = prov, method = method, zones = NA,
        status = paste0("error: ", conditionMessage(base)), breaks = NA,
        zero_share = NA, cells_lost = NA, note = note)
      rm(r); gc(); next
    }

    # Compute the classification once, to a temporary file, then derive every
    # zone from it (a lazy terra chain would be recomputed for each zone)
    dtype     <- if (integer_scores) "INT1U" else "FLT4S"
    base_file <- file.path(tmp_dir, sprintf("base_%s_%s.tif", layer_id, prov))
    base <- writeRaster(mask(base, r), base_file, overwrite = TRUE,
                        datatype = dtype, gdal = GDAL_OPTS)
    lost <- global(!is.na(r) & is.na(base), "sum", na.rm = TRUE)[1, 1]
    if (lost > 0) cat(sprintf("  [WARN] %s: %d cells with data lost in reclassification\n",
                              prov, lost))

    # --- Write every zone (old files removed first) --------------------------
    status <- "done"
    for (comp in active_components) {
      out_path <- out_paths[[comp]]
      dir.create(dirname(out_path), showWarnings = FALSE, recursive = TRUE)
      if (file.exists(out_path)) file.remove(out_path)
      invert <- isTRUE(as.logical(row[[paste0("invert_", comp)]]))
      res <- tryCatch({
        if (invert) {
          writeRaster(100 - base, out_path, overwrite = TRUE, datatype = dtype,
                      gdal = GDAL_OPTS)
        } else {
          if (!file.copy(base_file, out_path, overwrite = TRUE)) stop("copy failed")
        }
        "done"
      }, error = function(e) paste0("error: ", e$message))
      if (res != "done") status <- res
      cat(sprintf("  [%-5s] %s / %s | invert: %s\n", toupper(substr(res, 1, 5)),
                  prov, comp, invert))
    }
    if (!is.null(jb) && jb$type == "jenks")
      cat(sprintf("          breaks: %s\n", breaks_string(jb)))
    cat(sprintf("          %.1f min (run total %.0f min)\n",
                as.numeric(difftime(Sys.time(), t_ls, units = "mins")),
                as.numeric(difftime(Sys.time(), t_run, units = "mins"))))

    log_rows[[length(log_rows) + 1]] <- data.frame(
      layer_id = layer_id, scope = prov, method = method,
      zones = paste(active_components, collapse = ";"), status = status,
      breaks = breaks_string(jb),
      zero_share = if (is.null(jb)) NA else round(jb$zero_share, 4),
      cells_lost = lost, note = note)

    rm(r, base); gc()
    if (file.exists(base_file)) file.remove(base_file)
    unlink(list.files(tmp_dir, full.names = TRUE, recursive = TRUE))
  }
  # Log written after every layer, so an interrupted run keeps its breaks
  if (length(log_rows) > 0) write_csv(bind_rows(log_rows), log_path)
}

# =============================================================================
# LOG AND SUMMARY
# =============================================================================

log_df <- bind_rows(log_rows)
write_csv(log_df, log_path)

cat("\n", paste(rep("=", 60), collapse = ""), "\n")
cat("RECLASSIFICATION COMPLETE\n\n")
if (nrow(log_df) > 0) {
  cat(sprintf("  Layer/scopes written: %d\n", sum(log_df$status == "done")))
  cat(sprintf("  Errors:               %d\n", sum(grepl("^error", log_df$status))))
  cat(sprintf("  Constant layers:      %d\n", sum(grepl("^constant", log_df$note))))
  cat(sprintf("  Zero-class layers:    %d\n", sum(grepl("^0 \\|", log_df$breaks))))
  cat(sprintf("  With cells lost:      %d\n", sum(log_df$cells_lost > 0, na.rm = TRUE)))
}
cat(sprintf("  Layers not run (method not in RUN_METHODS): %d\n", n_not_run))
cat(sprintf("  Log: %s\n", log_path))

if (length(skipped_missing) > 0) {
  cat(sprintf("\n  Skipped - no processed file (%d):\n", length(skipped_missing)))
  for (s in skipped_missing) cat(sprintf("    %s\n", s))
}
if (nrow(log_df) > 0 && any(grepl("^error", log_df$status))) {
  cat("\n  ERRORS:\n")
  print(as.data.frame(log_df %>% filter(grepl("^error", status))), row.names = FALSE)
}
