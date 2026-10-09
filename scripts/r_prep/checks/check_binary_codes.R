# =============================================================================
# CHECK: binary layers contain only 0 and 1 (read-only)
# =============================================================================
# 02 scores binary layers as 0 where the value is 0 and 100 everywhere else,
# so any other value (e.g. NoData exported as a number such as 2^31, 255 or
# -9999) would silently be scored 100. For every confirmed "binary" layer and
# every scope it applies to, lists the values present in
# data/processed/{scope}/{layer_id}.tif and flags anything other than 0 or 1.
# Writes nothing except outputs/check_binary_codes.csv.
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
  filter(status == "confirmed", tolower(trimws(processing_method)) == "binary")
cat(sprintf("Binary layers: %d\n\n", nrow(cfg)))

rows <- list()
for (i in seq_len(nrow(cfg))) {
  row <- cfg[i, ]
  for (s in scopes) {
    v <- row[[s]]
    if (is.null(v) || is.na(v) || !isTRUE(as.logical(v))) next
    f <- file.path(processed_dir, s, paste0(row$layer_id, ".tif"))
    if (!file.exists(f)) next
    present <- unique(rast(f))[, 1]
    other   <- setdiff(present, c(0, 1))
    cat(sprintf("  %-35s %-14s %s\n", row$layer_id, s,
                if (length(other)) paste("OTHER VALUES:", paste(head(other, 10), collapse = ";")) else "ok"))
    rows[[length(rows) + 1]] <- data.frame(
      layer_id = row$layer_id, scope = s,
      values_present = paste(head(sort(present), 20), collapse = ";"),
      other_values   = paste(head(other, 20), collapse = ";"))
  }
}

out <- bind_rows(rows)
dir.create(file.path(base_dir, "outputs"), showWarnings = FALSE)
write_csv(out, file.path(base_dir, "outputs", "check_binary_codes.csv"))
cat(sprintf("\n%d layer/scopes checked, %d with values other than 0/1\n",
            nrow(out), sum(out$other_values != "")))
