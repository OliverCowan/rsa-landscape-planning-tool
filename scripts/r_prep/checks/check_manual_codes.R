# =============================================================================
# CHECK: manual layers, codes present in the rasters vs the lookup (read-only)
# =============================================================================
# For every confirmed layer with processing_method "manual" and every scope it
# applies to, lists raster values in data/processed/{scope}/{layer_id}.tif
# that are missing from manual_values in layer_config_template.csv. Such
# codes are passed through unchanged by 02 (raw codes instead of 0-100
# scores). Writes nothing except outputs/check_manual_codes.csv.
# =============================================================================

# --- Project root: run from the repository root (here() finds it via .here) ---
here::i_am("scripts/app_prep/prepare_v2_planning_units.R")

library(terra)
library(readr)
library(dplyr)
library(here)

base_dir      <- here::here()
processed_dir <- file.path(base_dir, "data/processed")
scopes <- c("national", "eastern_cape", "free_state", "gauteng",
            "kwazulu_natal", "limpopo", "mpumalanga", "north_west",
            "northern_cape", "western_cape")

cfg <- read_csv(file.path(base_dir, "layer_config_template.csv"),
                show_col_types = FALSE) %>%
  filter(status == "confirmed", tolower(trimws(processing_method)) == "manual")
cat(sprintf("Manual layers: %d\n\n", nrow(cfg)))

rows <- list()
for (i in seq_len(nrow(cfg))) {
  row  <- cfg[i, ]
  keys <- sapply(strsplit(trimws(strsplit(row$manual_values, ";")[[1]]), "="),
                 function(p) as.numeric(trimws(p[1])))
  for (s in scopes) {
    v <- row[[s]]
    if (is.null(v) || is.na(v) || !isTRUE(as.logical(v))) next
    f <- file.path(processed_dir, s, paste0(row$layer_id, ".tif"))
    if (!file.exists(f)) next
    present   <- unique(rast(f))[, 1]
    unmatched <- setdiff(present, keys)
    cat(sprintf("  %-35s %-14s %s\n", row$layer_id, s,
                if (length(unmatched)) paste("UNMATCHED:", paste(unmatched, collapse = ";")) else "ok"))
    rows[[length(rows) + 1]] <- data.frame(
      layer_id = row$layer_id, scope = s,
      codes_present = paste(sort(present), collapse = ";"),
      unmatched = paste(unmatched, collapse = ";"))
  }
}

out <- bind_rows(rows)
dir.create(file.path(base_dir, "outputs"), showWarnings = FALSE)
write_csv(out, file.path(base_dir, "outputs", "check_manual_codes.csv"))
cat(sprintf("\n%d layer/scopes checked, %d with unmatched codes\n",
            nrow(out), sum(out$unmatched != "")))
