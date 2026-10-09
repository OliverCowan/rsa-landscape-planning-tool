# =============================================================================
# 08: BLM CALIBRATION (v3, Oct 2026)
# =============================================================================
#
# PURPOSE:
#   Calibrates the boundary length modifier (BLM) per province on the
#   corrected cost surfaces, and quantifies how much clumping the cost
#   surfaces produce on their own (BLM = 0). The results decide the app and
#   07 default (BLM 0 or a calibrated value) and feed Appendix A.
#
# WHAT IT DOES, PER SCOPE:
#   1. Solves the 07 problem (same targets, locks, costs) for each BLM in
#      BLM_SERIES, log-spaced from 0, with a tight optimality gap (1%) so
#      differences between BLM values are not solver noise. Each solution is
#      cached (outputs/blm_calibration/{scope}/), so the script is resumable
#      and re-running only computes what is missing.
#   2. For every solution: total cost (excluding the boundary penalty),
#      total boundary length, and per zone the number of patches, median
#      patch size and the share of zone area in small patches (<= SMALL_PATCH_N
#      PUs). Patches are connected components of PUs sharing an edge
#      (from the 06c boundary matrix, no geometry needed).
#   3. Agreement with the BLM 0 solution (% of UNLOCKED PUs in the same
#      zone): how much a BLM changes the allocation beyond tidying edges.
#   4. Null model for BLM 0: N_RANDOM random allocations with the same
#      number of PUs per zone and the same locks. Clumping index =
#      boundary(BLM 0) / mean boundary(random); well below 1 means the cost
#      surfaces already produce coherent zones without any BLM.
#   5. Penalty share = BLM x boundary(BLM 0) / cost(BLM 0): the size of the
#      boundary term relative to the cost term. Comparable across scopes,
#      unlike the raw BLM (PU sizes and costs differ, e.g. Gauteng 10 ha).
#   6. Suggested BLM per scope: the knee of the curve of % boundary
#      reduction against % cost increase (point furthest from the straight
#      line between BLM 0 and the largest BLM, on normalised axes). A guide
#      for the decision, not the decision itself.
#
# DIFFERENCES FROM v2: solves directly instead of reading 07 outputs; ten
#   log-spaced BLM values instead of four; 1% gap; patch metrics from the
#   boundary matrix (fast) instead of st_union; small-patch share,
#   agreement with BLM 0, random null model, penalty share and knee
#   detection added; prioritizr 9 fixes (id column, force = TRUE).
#
# RUN ON THE LAPTOP, NOT THE VPS: Northern Cape and Gauteng with BLM > 0 need
#   more memory than the VPS has. The Gurobi WLS licence allows ONE session:
#   do not run while the VPS app may be solving (public users included).
#
# INPUT:
#   data/planning_units/{scope}/pu_{scope}.gpkg              (06a/06b/06d)
#   data/planning_units/{scope}/boundary_matrix_{scope}.rds  (06c)
#
# OUTPUT (outputs/blm_calibration/):
#   {scope}/sol_blm{value}.rds       cached solutions (zone per PU + solve info)
#   {scope}/random_null.rds          cached random allocations
#   blm_metrics_overall.csv          one row per scope x BLM
#   blm_metrics_zone.csv             one row per scope x BLM x zone
#   blm_suggested.csv                knee per scope
#   tradeoff.png, small_patches.png, n_patches.png, clumping_vs_random.png
#
# RUNTIME: one solve per scope x BLM. At a 1% gap expect several times the
#   07 solve time (NW ~1.5 min at 5%); Northern Cape can take an hour per
#   BLM. Start with RUN_SCOPES <- "north_west" to gauge it.
# =============================================================================

# --- Project root: run from the repository root (here() finds it via .here) ---
here::i_am("scripts/app_prep/prepare_v2_planning_units.R")

library(sf)
library(dplyr)
library(readr)
library(tidyr)
library(ggplot2)
library(Matrix)
library(here)
sf::sf_use_s2(FALSE)

# =============================================================================
# SETTINGS
# =============================================================================

RUN_SCOPES <- c("north_west", "kwazulu_natal", "limpopo", "free_state",
                "western_cape", "mpumalanga", "eastern_cape", "gauteng",
                "northern_cape")   # national: no (memory). Start with one to time it

BLM_SERIES <- c(0, 1e-5, 3e-5, 1e-4, 3e-4, 1e-3, 3e-3, 1e-2, 3e-2, 1e-1)

# Must match 07
TARGET_CONSERVATION <- 0.33
TARGET_REFS         <- 0.12
TARGET_AGRI         <- 0.20
LOCK_PA   <- TRUE
LOCK_REFS <- TRUE
LOCK_AGRI <- TRUE

GUROBI_GAP       <- 0.01    # tighter than 07/app (0.05) on purpose
GUROBI_TIMELIMIT <- 3600    # seconds per solve; hitting it is logged
GUROBI_THREADS   <- 8

SMALL_PATCH_N <- 3          # patches of <= this many PUs count as "small"
N_RANDOM      <- 5          # random allocations for the BLM 0 null model
EDGE_FACTOR   <- 0.5        # weight of unshared (outer) edges, prioritizr default
SEED          <- 20261007

# Rule-based choice (reported next to the knee): the smallest BLM at which
#   (a) small patches hold <= RULE_SMALL of Conservation and REFS area,
#   (b) total cost rises by <= RULE_COST % over BLM 0, and
#   (c) no zone grows more than RULE_OVER % of the scope area beyond what
#       BLM 0 allocates (i.e. the BLM is not buying extra area to join
#       patches). Agriculture is left out of (a): where its target is
#       non-binding (e.g. North West) its patches are just the locked
#       cultivation and no BLM can change them without exceeding the target.
RULE_SMALL <- 0.01
RULE_COST  <- 1
RULE_OVER  <- 0.5

base_dir <- here::here()
pu_dir   <- file.path(base_dir, "data/planning_units")
out_dir  <- file.path(base_dir, "outputs/blm_calibration")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

ALBERS_CRS <- "ESRI:102022"
ZONE_NAMES <- c("Conservation", "REFS", "Agriculture")
ZONE_COLS  <- c(Conservation = "#2E7D32", REFS = "#1565C0", Agriculture = "#E65100")

blm_tag <- function(b) format(b, scientific = FALSE, drop0trailing = TRUE)
`%||%` <- function(x, y) if (is.null(x)) y else x

cat("=============================================================\n")
cat("  08 BLM CALIBRATION (v3)\n")
cat("  Gurobi WLS: single session. Make sure the VPS app is not solving.\n")
cat("=============================================================\n\n")

# =============================================================================
# HELPERS: problem and solve (as 07)
# =============================================================================

build_lock_matrix <- function(pu_tbl) {
  n <- nrow(pu_tbl)
  matrix(c(if (LOCK_PA)   as.logical(pu_tbl$locked_pa)   else rep(FALSE, n),
           if (LOCK_REFS) as.logical(pu_tbl$locked_refs) else rep(FALSE, n),
           if (LOCK_AGRI) as.logical(pu_tbl$locked_agri) else rep(FALSE, n)),
         ncol = 3, dimnames = list(NULL, ZONE_NAMES))
}

solve_blm <- function(pu_tbl, bm, targets_abs, lock_mat, blm) {
  suppressPackageStartupMessages({ library(prioritizr); library(gurobi) })
  tbl <- pu_tbl
  tbl$feat_conservation <- tbl$Area_km2
  tbl$feat_refs         <- tbl$Area_km2
  tbl$feat_agri         <- tbl$Area_km2
  tbl$id <- seq_len(nrow(tbl))                 # prioritizr >= 8.1

  p <- problem(x = tbl,
               features = zones("feat_conservation", "feat_refs", "feat_agri",
                                zone_names = ZONE_NAMES),
               cost_column = c("cost_bio", "cost_refs", "cost_agri")) %>%
    add_min_set_objective() %>%
    add_absolute_targets(targets_abs) %>%
    add_binary_decisions()
  if (any(lock_mat)) p <- add_locked_in_constraints(p, lock_mat)
  if (blm > 0) p <- add_boundary_penalties(p, penalty = blm, data = bm)
  p <- add_gurobi_solver(p, gap = GUROBI_GAP, time_limit = GUROBI_TIMELIMIT,
                         threads = GUROBI_THREADS, verbose = FALSE)

  t0  <- Sys.time()
  # force = TRUE: prioritizr's presolve check fails on a single-feature
  # problem, which is by design here; its printed report is suppressed
  sol <- suppressMessages(solve(p, force = TRUE))
  mins <- as.numeric(difftime(Sys.time(), t0, units = "mins"))

  z <- integer(nrow(tbl))
  z[sol$solution_1_Conservation == 1] <- 1L
  z[sol$solution_1_REFS         == 1] <- 2L
  z[sol$solution_1_Agriculture  == 1] <- 3L
  list(zone = z, blm = blm, mins = mins,
       status = attr(sol, "status") %||% NA_character_,
       gap    = attr(sol, "gap")    %||% NA_real_)
}

# =============================================================================
# HELPERS: metrics from the boundary matrix
# =============================================================================

# Shared edges (i < j) and the unshared ("exposed") part of each perimeter.
# prioritizr boundary matrices store the total perimeter on the diagonal in
# recent versions; older ones stored only the unshared part. Detected here.
edge_data <- function(bm) {
  bm  <- as(bm, "generalMatrix")
  d   <- Matrix::diag(bm)
  up  <- Matrix::summary(Matrix::triu(bm, k = 1))
  up  <- up[up$x > 0, ]
  shared_total <- Matrix::rowSums(bm) - d
  diag_is_total <- median(d - shared_total) > -1e-6
  exposed <- if (diag_is_total) pmax(d - shared_total, 0) else d
  list(i = up$i, j = up$j, len = up$x, exposed = exposed,
       diag_is_total = diag_is_total)
}

# Connected components among selected PUs (min-label propagation with
# pointer jumping; no igraph needed). Returns a component id per selected PU.
patch_ids <- function(sel, ei, ej) {
  idx <- which(sel); n <- length(idx)
  if (n == 0) return(integer(0))
  loc <- integer(length(sel)); loc[idx] <- seq_len(n)
  keep <- sel[ei] & sel[ej]
  a <- loc[ei[keep]]; b <- loc[ej[keep]]
  lab <- seq_len(n)
  if (length(a) == 0) return(lab)
  repeat {
    m  <- pmin(lab[a], lab[b])
    o  <- order(m, decreasing = TRUE)       # later (smaller) values win
    na <- lab; na[a[o]] <- m[o]
    nb <- lab; nb[b[o]] <- m[o]
    new <- pmin(lab, na, nb)
    repeat { j <- new[new]; if (identical(j, new)) break; new <- j }
    if (identical(new, lab)) break
    lab <- new
  }
  lab
}

zone_metrics <- function(zone, ed, area, cost) {
  out <- lapply(1:3, function(k) {
    sel <- zone == k
    bnd <- EDGE_FACTOR * sum(ed$exposed[sel]) +
      sum(ed$len[xor(sel[ed$i], sel[ed$j])])
    pid <- patch_ids(sel, ed$i, ed$j)
    if (length(pid) == 0)
      return(data.frame(zone = ZONE_NAMES[k], n_pu = 0, area_km2 = 0, cost = 0,
                        boundary = 0, n_patches = 0, median_patch_km2 = NA,
                        small_patch_share = NA))
    a  <- area[sel]
    pa <- tapply(a, pid, sum); pn <- tapply(a, pid, length)
    small <- as.character(names(pn)[pn <= SMALL_PATCH_N])
    data.frame(zone = ZONE_NAMES[k], n_pu = sum(sel), area_km2 = sum(a),
               cost = sum(cost[[k]][sel]), boundary = bnd,
               n_patches = length(pa), median_patch_km2 = median(pa),
               small_patch_share = sum(pa[small]) / sum(pa))
  })
  bind_rows(out)
}

# Random allocation with the same PU count per zone and the same locks
random_allocation <- function(zone_ref, lock_mat) {
  z <- integer(length(zone_ref))
  for (k in 1:3) z[lock_mat[, k]] <- k
  pool <- sample(which(z == 0))
  for (k in 1:3) {
    need <- sum(zone_ref == k) - sum(z == k)
    if (need > 0) { z[pool[seq_len(need)]] <- k; pool <- pool[-seq_len(need)] }
  }
  z
}

# Knee of a curve (normalised distance to the chord), x and y in order of BLM
knee_index <- function(x, y) {
  if (length(x) < 3 || diff(range(x)) == 0 || diff(range(y)) == 0) return(NA_integer_)
  xn <- (x - min(x)) / diff(range(x)); yn <- (y - min(y)) / diff(range(y))
  x1 <- xn[1]; y1 <- yn[1]; x2 <- xn[length(xn)]; y2 <- yn[length(yn)]
  d <- abs((y2 - y1) * xn - (x2 - x1) * yn + x2 * y1 - y2 * x1) /
       sqrt((y2 - y1)^2 + (x2 - x1)^2)
  which.max(d)
}

# =============================================================================
# MAIN LOOP
# =============================================================================

overall_rows <- list(); zone_rows <- list(); null_rows <- list()
t_run <- Sys.time()

for (scope in RUN_SCOPES) {

  cat(sprintf("\n=== %s ===\n", toupper(scope)))
  sdir <- file.path(out_dir, scope); dir.create(sdir, showWarnings = FALSE)

  pu <- st_read(file.path(pu_dir, scope, sprintf("pu_%s.gpkg", scope)), quiet = TRUE)
  if (st_crs(pu)$input != ALBERS_CRS) pu <- st_transform(pu, ALBERS_CRS)
  if (!"Area_km2" %in% names(pu)) pu$Area_km2 <- as.numeric(st_area(pu)) / 1e6
  pu_tbl <- st_drop_geometry(pu); rm(pu); gc()

  bm <- readRDS(file.path(pu_dir, scope, sprintf("boundary_matrix_%s.rds", scope)))
  if (!inherits(bm, "dgCMatrix")) bm <- as(bm, "generalMatrix")
  ed <- edge_data(bm)
  cat(sprintf("  %d PUs | %d shared edges | diagonal = %s\n", nrow(pu_tbl),
              length(ed$i), if (ed$diag_is_total) "total perimeter" else "unshared part"))

  total_area  <- sum(pu_tbl$Area_km2)
  targets_abs <- matrix(total_area * c(TARGET_CONSERVATION, TARGET_REFS, TARGET_AGRI),
                        nrow = 1)
  lock_mat <- build_lock_matrix(pu_tbl)
  costs    <- list(pu_tbl$cost_bio, pu_tbl$cost_refs, pu_tbl$cost_agri)

  # --- Solve (or load) every BLM -------------------------------------------
  sols <- list()
  for (b in BLM_SERIES) {
    f <- file.path(sdir, sprintf("sol_blm%s.rds", blm_tag(b)))
    if (file.exists(f)) {
      sols[[blm_tag(b)]] <- readRDS(f)
      cat(sprintf("  BLM %-8s cached (%.1f min when solved)\n", blm_tag(b),
                  sols[[blm_tag(b)]]$mins))
      next
    }
    cat(sprintf("  BLM %-8s solving... ", blm_tag(b)))
    s <- tryCatch(solve_blm(pu_tbl, bm, targets_abs, lock_mat, b),
                  error = function(e) { cat("FAILED:", conditionMessage(e), "\n"); NULL })
    if (is.null(s)) next
    saveRDS(s, f)
    sols[[blm_tag(b)]] <- s
    cat(sprintf("%.1f min | status %s | gap %s | run total %.0f min\n", s$mins,
                s$status, if (is.na(s$gap)) "NA" else sprintf("%.4f", s$gap),
                as.numeric(difftime(Sys.time(), t_run, units = "mins"))))
    gc()
  }
  if (!"0" %in% names(sols)) { cat("  [SKIP] no BLM 0 solution\n"); next }

  # --- Metrics -------------------------------------------------------------
  z0 <- sols[["0"]]$zone
  unlocked <- !apply(lock_mat, 1, any)
  for (nm in names(sols)) {
    s  <- sols[[nm]]
    zm <- zone_metrics(s$zone, ed, pu_tbl$Area_km2, costs)
    zm$target_km2      <- as.vector(targets_abs)
    zm$over_target_pct <- 100 * (zm$area_km2 - zm$target_km2) / total_area   # % of scope area
    zone_rows[[length(zone_rows) + 1]] <- cbind(scope = scope, blm = s$blm, zm)
    overall_rows[[length(overall_rows) + 1]] <- data.frame(
      scope = scope, blm = s$blm, solve_mins = s$mins, status = s$status, gap = s$gap,
      cost = sum(zm$cost), boundary = sum(zm$boundary),
      n_patches = sum(zm$n_patches),
      small_patch_share = sum(zm$small_patch_share * zm$area_km2, na.rm = TRUE) /
        sum(zm$area_km2),
      agree_unlocked_pct = 100 * mean(s$zone[unlocked] == z0[unlocked]))
  }

  # --- Random null model for BLM 0 ----------------------------------------
  nf <- file.path(sdir, "random_null.rds")
  rnd <- if (file.exists(nf)) readRDS(nf) else {
    set.seed(SEED)
    r <- lapply(seq_len(N_RANDOM), function(i) random_allocation(z0, lock_mat))
    saveRDS(r, nf); r
  }
  rz <- bind_rows(lapply(seq_along(rnd), function(i)
    cbind(rep = i, zone_metrics(rnd[[i]], ed, pu_tbl$Area_km2, costs))))
  rz_mean <- rz %>% group_by(zone) %>%
    summarise(across(c(boundary, n_patches, median_patch_km2, small_patch_share), mean),
              .groups = "drop")
  z0m <- zone_metrics(z0, ed, pu_tbl$Area_km2, costs)
  null_rows[[scope]] <- z0m %>%
    select(zone, boundary, n_patches, median_patch_km2, small_patch_share) %>%
    left_join(rz_mean, by = "zone", suffix = c("_blm0", "_random")) %>%
    mutate(scope = scope, clumping_index = boundary_blm0 / boundary_random,
           .before = 1)
  cat(sprintf("  Clumping index at BLM 0 (boundary / random): %s\n",
              paste(sprintf("%s %.2f", null_rows[[scope]]$zone,
                            null_rows[[scope]]$clumping_index), collapse = " | ")))
  rm(bm, ed, pu_tbl, sols); gc()
}

# =============================================================================
# TABLES
# =============================================================================

overall <- bind_rows(overall_rows) %>%
  group_by(scope) %>% arrange(blm, .by_group = TRUE) %>%
  mutate(pct_cost_increase      = 100 * (cost / cost[blm == 0] - 1),
         pct_boundary_reduction = 100 * (1 - boundary / boundary[blm == 0]),
         penalty_share          = blm * boundary[blm == 0] / cost[blm == 0]) %>%
  ungroup()
zone_tbl <- bind_rows(zone_rows) %>% arrange(scope, zone, blm)
null_tbl <- bind_rows(null_rows)

suggested <- overall %>% group_by(scope) %>% arrange(blm, .by_group = TRUE) %>%
  summarise(knee_i = knee_index(pct_cost_increase, pct_boundary_reduction),
            suggested_blm = if (is.na(knee_i)) NA_real_ else blm[knee_i],
            cost_increase_pct_at_knee = if (is.na(knee_i)) NA_real_ else pct_cost_increase[knee_i],
            boundary_reduction_pct_at_knee = if (is.na(knee_i)) NA_real_ else pct_boundary_reduction[knee_i],
            agreement_with_blm0_pct = if (is.na(knee_i)) NA_real_ else agree_unlocked_pct[knee_i],
            penalty_share_at_knee = if (is.na(knee_i)) NA_real_ else penalty_share[knee_i],
            .groups = "drop") %>% select(-knee_i)

write_csv(overall,   file.path(out_dir, "blm_metrics_overall.csv"))
write_csv(zone_tbl,  file.path(out_dir, "blm_metrics_zone.csv"))
write_csv(null_tbl,  file.path(out_dir, "blm0_vs_random.csv"))
# Rule-based suggestion (see RULE_* in SETTINGS)
zone_wide <- zone_tbl %>%
  group_by(scope, zone) %>% arrange(blm, .by_group = TRUE) %>%
  mutate(extra_area_pct = over_target_pct - over_target_pct[blm == 0]) %>%
  ungroup() %>%
  group_by(scope, blm) %>%
  summarise(max_small_cons_refs = max(small_patch_share[zone %in% c("Conservation", "REFS")]),
            max_extra_area_pct  = max(extra_area_pct), .groups = "drop")
rule <- overall %>% inner_join(zone_wide, by = c("scope", "blm")) %>%
  group_by(scope) %>% arrange(blm, .by_group = TRUE) %>%
  summarise(rule_blm = {
              ok <- max_small_cons_refs <= RULE_SMALL & pct_cost_increase <= RULE_COST &
                    max_extra_area_pct <= RULE_OVER
              if (any(ok)) blm[which(ok)[1]] else NA_real_ },
            .groups = "drop")
suggested <- suggested %>% left_join(rule, by = "scope") %>%
  left_join(overall %>% select(scope, blm, rule_cost_increase_pct = pct_cost_increase,
                               rule_boundary_reduction_pct = pct_boundary_reduction,
                               rule_agreement_pct = agree_unlocked_pct,
                               rule_penalty_share = penalty_share),
            by = c("scope", "rule_blm" = "blm"))
write_csv(suggested, file.path(out_dir, "blm_suggested.csv"))

# =============================================================================
# PLOTS
# =============================================================================

lab_scope <- function(x) toupper(gsub("_", " ", x))
overall$scope_lab  <- lab_scope(overall$scope)
zone_tbl$scope_lab <- lab_scope(zone_tbl$scope)
zone_tbl$blm_f     <- factor(blm_tag(zone_tbl$blm), levels = blm_tag(BLM_SERIES))
knees <- overall %>% inner_join(suggested %>% select(scope, suggested_blm), by = "scope") %>%
  filter(blm == suggested_blm)

p1 <- ggplot(overall, aes(pct_cost_increase, pct_boundary_reduction)) +
  geom_line(colour = "grey40") + geom_point(size = 2) +
  geom_point(data = knees, colour = "#C62828", size = 3.5) +
  geom_text(aes(label = blm_tag(blm)), vjust = -0.9, size = 2.6, colour = "grey30") +
  facet_wrap(~ scope_lab, scales = "free") +
  labs(title = "BLM trade-off: boundary reduction against cost increase (vs BLM 0)",
       subtitle = "Labels = BLM; red = knee (suggested BLM)",
       x = "Cost increase (%)", y = "Boundary reduction (%)") +
  theme_bw(base_size = 10)
ggsave(file.path(out_dir, "tradeoff.png"), p1, width = 12, height = 8, dpi = 300, bg = "white")

p2 <- ggplot(zone_tbl, aes(blm_f, 100 * small_patch_share, colour = zone, group = zone)) +
  geom_line() + geom_point() + scale_colour_manual(values = ZONE_COLS) +
  facet_wrap(~ scope_lab) +
  labs(title = sprintf("Share of zone area in small patches (<= %d PUs)", SMALL_PATCH_N),
       x = "BLM", y = "% of zone area", colour = "Zone") +
  theme_bw(base_size = 10) + theme(axis.text.x = element_text(angle = 45, hjust = 1))
ggsave(file.path(out_dir, "small_patches.png"), p2, width = 12, height = 8, dpi = 300, bg = "white")

p3 <- ggplot(zone_tbl, aes(blm_f, n_patches, colour = zone, group = zone)) +
  geom_line() + geom_point() + scale_colour_manual(values = ZONE_COLS) +
  facet_wrap(~ scope_lab, scales = "free_y") +
  labs(title = "Number of patches per zone", x = "BLM", y = "Patches", colour = "Zone") +
  theme_bw(base_size = 10) + theme(axis.text.x = element_text(angle = 45, hjust = 1))
ggsave(file.path(out_dir, "n_patches.png"), p3, width = 12, height = 8, dpi = 300, bg = "white")

if (nrow(null_tbl) > 0) {
  p4 <- null_tbl %>% mutate(scope_lab = lab_scope(scope)) %>%
    ggplot(aes(scope_lab, clumping_index, fill = zone)) +
    geom_col(position = "dodge") + geom_hline(yintercept = 1, linetype = "dashed") +
    scale_fill_manual(values = ZONE_COLS) + coord_flip() +
    labs(title = "Clumping at BLM 0: boundary relative to random allocation",
         subtitle = "1 = no more clumped than random; lower = more coherent zones from costs alone",
         x = NULL, y = "Boundary(BLM 0) / boundary(random)", fill = "Zone") +
    theme_bw(base_size = 10)
  ggsave(file.path(out_dir, "clumping_vs_random.png"), p4, width = 9, height = 6, dpi = 300, bg = "white")
}

# =============================================================================
# CONSOLE SUMMARY
# =============================================================================

cat("\n=============================================================\n")
cat("  SUMMARY\n")
cat("=============================================================\n")
print(as.data.frame(overall %>%
  transmute(scope, blm, mins = round(solve_mins, 1), status,
            cost_up_pct = round(pct_cost_increase, 2),
            boundary_down_pct = round(pct_boundary_reduction, 1),
            small_patch_pct = round(100 * small_patch_share, 1),
            agree_blm0_pct = round(agree_unlocked_pct, 1),
            penalty_share = signif(penalty_share, 2))), row.names = FALSE)
cat("\nSuggested BLM (knee, and rule-based: smallest BLM meeting RULE_*):\n")
print(as.data.frame(suggested), row.names = FALSE)
cat("\nZone area beyond BLM 0 allocation (% of scope area):\n")
print(as.data.frame(zone_tbl %>% group_by(scope, zone) %>% arrange(blm, .by_group = TRUE) %>%
  mutate(extra = round(over_target_pct - over_target_pct[blm == 0], 2)) %>% ungroup() %>%
  select(scope, zone, blm, extra) %>%
  pivot_wider(names_from = zone, values_from = extra)), row.names = FALSE)
cat("\nBLM 0 vs random:\n")
print(as.data.frame(null_tbl %>% transmute(scope, zone, clumping_index = round(clumping_index, 2),
  patches_blm0 = n_patches_blm0, patches_random = round(n_patches_random),
  small_share_blm0 = round(small_patch_share_blm0, 3),
  small_share_random = round(small_patch_share_random, 3))), row.names = FALSE)
cat(sprintf("\nOutputs: %s\n", out_dir))
