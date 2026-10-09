# =============================================================================
# AUDIT: Jenks reclassification (02) per scope, layer and zone
# =============================================================================
# 02 computes Jenks breaks from an unseeded 10,000-cell random sample, skips
# zone files that already exist, and uses classify(..., others = NA). This
# audit measures three possible consequences:
#
#   lost_pct   cells with a value in data/processed but NA after reclass
#              (values outside the sampled range dropped by others = NA)
#   constant   reclassified layer has a single value (e.g. the "single value,
#              assign 0" fallback when the sample contained only zeros;
#              shows as 0 for non-inverted zones, 100 for inverted ones)
#   zone_diff  max |difference| between zones after undoing inversion.
#              Should be 0 (breaks are meant to be shared across zones);
#              > 0 means the zones were built from different random samples
#
# Read-only. Output: outputs/audit_jenks_reclass.csv
# Provinces take a few minutes each; national is slower (runs last).
# After 02 v2 expect: lost_pct 0, zone_diff 0, constant only for layers
# that are genuinely constant in a scope (none in the 6 Oct run).
# =============================================================================

# --- Project root: run from the repository root (here() finds it via .here) ---
here::i_am("scripts/app_prep/prepare_v2_planning_units.R")

library(terra)
library(readr)
library(dplyr)
library(here)

SCOPES <- c("eastern_cape", "free_state", "gauteng", "kwazulu_natal", "limpopo",
            "mpumalanga", "north_west", "northern_cape", "western_cape",
            "national")

base_dir      <- here::here()
processed_dir <- file.path(base_dir, "data/processed")
reclass_dir   <- file.path(base_dir, "data/reclassified")
out_csv       <- file.path(base_dir, "outputs", "audit_jenks_reclass.csv")
dir.create(dirname(out_csv), showWarnings = FALSE, recursive = TRUE)

config <- read_csv(file.path(base_dir, "layer_config_template.csv"),
                   show_col_types = FALSE) %>%
  filter(status == "confirmed",
         tolower(trimws(processing_method)) == "jenks")

cat(sprintf("Jenks layers in config: %d\n\n", nrow(config)))

n_valid <- function(r) global(!is.na(r), "sum")[1, 1]
v_range <- function(r) {
  g <- global(r, c("min", "max"), na.rm = TRUE)
  c(g[1, 1], g[1, 2])
}

rows <- list()

for (i in seq_len(nrow(config))) {
  row   <- config[i, ]
  id    <- row$layer_id
  zone  <- tolower(trimws(row$zone))
  comps <- if (grepl("all", zone)) c("bio", "refs", "agri") else trimws(strsplit(zone, ";")[[1]])

  for (s in SCOPES) {
    flag <- row[[s]]
    if (is.na(flag) || !isTRUE(as.logical(flag))) next

    src_path <- file.path(processed_dir, s, paste0(id, ".tif"))
    if (!file.exists(src_path)) {
      cat(sprintf("  [no processed file] %s / %s\n", s, id))
      next
    }

    src     <- rast(src_path)
    src_n   <- n_valid(src)
    src_rng <- v_range(src)
    uninv   <- list()
    idx     <- c()

    for (z in comps) {
      z_path <- file.path(reclass_dir, s, z, paste0(id, ".tif"))
      if (!file.exists(z_path)) next

      rz  <- rast(z_path)
      inv <- isTRUE(as.logical(row[[paste0("invert_", z)]]))
      zr  <- v_range(rz)
      zn  <- n_valid(rz)

      rows[[length(rows) + 1]] <- data.frame(
        layer_id    = id, scope = s, zone = z, invert = inv,
        src_min     = src_rng[1], src_max = src_rng[2],
        src_cells   = src_n, reclass_cells = zn,
        lost_pct    = round(100 * (src_n - zn) / src_n, 3),
        reclass_min = zr[1], reclass_max = zr[2],
        constant    = isTRUE(zr[1] == zr[2]),
        zone_diff   = NA_real_
      )
      idx[z]    <- length(rows)
      uninv[[z]] <- if (inv) 100 - rz else rz
    }

    # Zones should be identical once inversion is undone
    if (length(uninv) > 1) {
      ref <- uninv[[1]]
      rows[[idx[1]]]$zone_diff <- 0
      for (z in names(uninv)[-1]) {
        d <- tryCatch(global(abs(uninv[[z]] - ref), "max", na.rm = TRUE)[1, 1],
                      error = function(e) NA_real_)
        rows[[idx[z]]]$zone_diff <- d
      }
    }

    cat(sprintf("  [done] %-14s %s\n", s, id))
    rm(src, uninv); invisible(gc())
  }
}

audit <- bind_rows(rows)
write_csv(audit, out_csv)

flagged <- audit %>%
  filter(constant | lost_pct > 0 | (!is.na(zone_diff) & zone_diff > 0))

cat(sprintf("\nAudited %d layer x scope x zone rasters; %d flagged.\n",
            nrow(audit), nrow(flagged)))
cat(sprintf("Full table: %s\n\n", out_csv))
print(as.data.frame(flagged %>%
  select(layer_id, scope, zone, lost_pct, reclass_min, reclass_max, constant, zone_diff)),
  row.names = FALSE)
