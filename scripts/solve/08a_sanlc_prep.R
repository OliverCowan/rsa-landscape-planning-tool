# =============================================================================
# 08a: SANLC PREPARATION - RECLASSIFY TO BINARY, REPROJECT AND RESAMPLE
# =============================================================================
#
# PURPOSE:
#   Prepares the raw SA National Land Cover (SANLC 2022) raster for use in
#   the transformed-land check of the BLM calibration (08b). Steps:
#     1. Reclassify to binary: 1 = transformed, 0 = natural/semi-natural
#     2. Reproject and resample (modal) to the SA national template grid
#        (WGS84, ~90 m)
#
# TRANSFORMED CLASSES (strict definition):
#   32–41  Cultivated commercial & subsistence crops
#   47–72  Built-up, residential, commercial, industrial, transport, mines
#
# NATURAL/SEMI-NATURAL (all other valid classes):
#   1–4    Forest & woodland
#   8–18   Shrubland, grassland, waterbodies
#   22–31  Wetlands, barren land
#   5–7    Plantation forest (retained as natural)
#   19–21  Artificial waterbodies (retained as natural)
#   42–46, 73  Fallow/old fields (retained as natural)
#
# OUTPUT:
#   data/sanlc/sanlc_binary.tif   — 0=natural, 1=transformed, NA=no data
#   data/sanlc/sanlc_binary_info.txt — summary of reclassification
#
# NOTE:
#   Resampling uses modal (majority) resampling — each output cell takes the
#   most common class value from the overlapping 20 m input cells. 08b then
#   takes the area-weighted mean of the binary cells within each planning
#   unit as its transformed fraction.
#
# RUNTIME: ~10-20 minutes depending on machine (large raster)
#
# =============================================================================

library(terra)

# =============================================================================
# CONFIGURATION
# =============================================================================

# Run from the repository root. SANLC 2022 (DFFE) is not redistributed here:
# download SA_NLC_2022_ALBERS.tif and set sanlc_path to it.
base_dir    <- here::here()
template_path <- file.path(base_dir, "data/sa_national_template.tif")
sanlc_path  <- file.path(base_dir, "data/raw/SA_NLC_2022_ALBERS.tif")
out_dir     <- file.path(base_dir, "data/sanlc")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# Transformed class values (strict definition)
TRANSFORMED_CLASSES <- c(32:41, 47:72)

# =============================================================================
# STEP 1: LOAD TEMPLATE AND SANLC
# =============================================================================

cat("Loading template and SANLC raster...\n")
template <- rast(template_path)
sanlc    <- rast(sanlc_path)

cat(sprintf("Template CRS:    %s\n", crs(template, describe = TRUE)$code))
cat(sprintf("Template res:    %.0f x %.0f m\n", res(template)[1], res(template)[2]))
cat(sprintf("Template extent: %s\n", as.character(ext(template))))
cat(sprintf("\nSANLC CRS:    %s\n", crs(sanlc, describe = TRUE)$proj))
cat(sprintf("SANLC res:    %.0f x %.0f m\n", res(sanlc)[1], res(sanlc)[2]))
cat(sprintf("SANLC extent: %s\n\n", as.character(ext(sanlc))))

# =============================================================================
# STEP 2: RECLASSIFY TO BINARY FIRST (reduces memory for reprojection)
# =============================================================================

cat("Reclassifying SANLC to binary (0=natural, 1=transformed)...\n")
cat(sprintf("Transformed classes: %s\n\n", paste(TRANSFORMED_CLASSES, collapse = ", ")))

# Build reclassification matrix: from, to, becomes
# All valid classes default to 0 (natural)
# Transformed classes become 1
all_classes <- 1:73
reclass_mat <- cbind(
  from    = all_classes,
  to      = all_classes,
  becomes = ifelse(all_classes %in% TRANSFORMED_CLASSES, 1, 0)
)
# Also map 0 (unclassified) to NA
reclass_mat <- rbind(c(0, 0, NA), reclass_mat)

# Use classify() — works tile-by-tile, memory efficient
sanlc_binary <- classify(
  sanlc,
  rcl      = reclass_mat[, c(1, 3)],  # from, becomes
  right    = FALSE,
  include.lowest = TRUE,
  filename = file.path(out_dir, "sanlc_binary_raw.tif"),
  overwrite = TRUE,
  datatype = "INT1U",
  progress = TRUE
)

cat("Reclassification complete.\n\n")

# =============================================================================
# STEP 3: REPROJECT AND RESAMPLE TO MATCH TEMPLATE
# =============================================================================

cat("Reprojecting and resampling to match SA national template...\n")
cat("(This may take 10-15 minutes)\n\n")

sanlc_aligned <- project(
  sanlc_binary,
  template,
  method   = "mode",        # majority resampling for categorical data
  filename = file.path(out_dir, "sanlc_binary.tif"),
  overwrite = TRUE,
  datatype  = "INT1U",
  progress  = TRUE
)

cat("\nReprojection complete.\n\n")

# =============================================================================
# STEP 4: VALIDATION
# =============================================================================

cat("Validating output...\n")
result <- rast(file.path(out_dir, "sanlc_binary.tif"))

# Sample-based frequency count (avoids loading full raster)
cat("Sampling 1,000,000 cells for validation...\n")
sample_vals <- spatSample(result, size = 1000000, method = "random", na.rm = TRUE)
freq_tbl <- table(sample_vals[,1])

total_valid <- sum(freq_tbl)
n_natural     <- ifelse("0" %in% names(freq_tbl), freq_tbl["0"], 0)
n_transformed <- ifelse("1" %in% names(freq_tbl), freq_tbl["1"], 0)

cat(sprintf("\n=== SANLC Binary Output Summary ===\n"))
cat(sprintf("Resolution:       %.0f x %.0f m\n", res(result)[1], res(result)[2]))
cat(sprintf("Dimensions:       %d rows x %d cols\n", nrow(result), ncol(result)))
cat(sprintf("CRS matches template: %s\n", 
            ifelse(crs(result) == crs(template), "YES", "NO - CHECK!")))
cat(sprintf("\nSample-based estimates (n=1,000,000):\n"))
cat(sprintf("  Natural     (0): %d cells (%.1f%%)\n", 
            n_natural, n_natural / total_valid * 100))
cat(sprintf("  Transformed (1): %d cells (%.1f%%)\n", 
            n_transformed, n_transformed / total_valid * 100))

# =============================================================================
# STEP 5: SAVE INFO FILE
# =============================================================================

info_lines <- c(
  "SANLC Binary Reclassification — Summary",
  "========================================",
  sprintf("Date: %s", Sys.Date()),
  sprintf("Source: %s", sanlc_path),
  sprintf("Template: %s", template_path),
  "",
  "Transformed classes (value=1):",
  "  32-41: Cultivated commercial & subsistence crops",
  "  47-72: Built-up, residential, commercial, industrial, transport, mines",
  "",
  "Natural/semi-natural classes (value=0):",
  "  1-4:   Indigenous forest & woodland",
  "  5-7:   Plantation forest (retained as natural)",
  "  8-18:  Shrubland, grassland, natural waterbodies",
  "  19-21: Artificial waterbodies (retained as natural)",
  "  22-31: Wetlands, barren land",
  "  42-46, 73: Fallow/old fields (retained as natural)",
  "",
  "Resampling method: modal (majority)",
  sprintf("Output: %s", file.path(out_dir, "sanlc_binary.tif")),
  "",
  sprintf("Sample estimates (n=1,000,000):"),
  sprintf("  Natural     (0): %.1f%%", n_natural / total_valid * 100),
  sprintf("  Transformed (1): %.1f%%", n_transformed / total_valid * 100)
)

writeLines(info_lines, file.path(out_dir, "sanlc_binary_info.txt"))

cat(sprintf("\nInfo file saved to: %s\n", file.path(out_dir, "sanlc_binary_info.txt")))
cat(sprintf("Binary raster saved to: %s\n", file.path(out_dir, "sanlc_binary.tif")))
cat("\n08a complete - ready for 08b_blm_transformed_land.R.\n")
