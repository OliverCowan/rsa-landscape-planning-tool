# =============================================================================
# 08c: BLM CALIBRATION FIGURES AND TABLES (Technical Reference, Appendix A)
# =============================================================================
# Reads the outputs of 08_blm_calibration.R and 08b_blm_transformed_land.R
# and writes Figures A.1-A.4 and the CSVs behind Tables A.1-A.2 to
# outputs/blm_calibration/appendix_a/. No solving. Run from the repository
# root after 08 (all nine provinces) and 08b.
# =============================================================================

suppressMessages({library(dplyr);library(readr);library(tidyr);library(ggplot2);library(scales)})
cal <- here::here("outputs/blm_calibration")
out <- file.path(cal, "appendix_a"); dir.create(out, showWarnings = FALSE, recursive = TRUE)
o <- read_csv(file.path(cal, "blm_metrics_overall.csv"), show_col_types = FALSE)
r <- read_csv(file.path(cal, "blm0_vs_random.csv"), show_col_types = FALSE)
tc <- read_csv(file.path(cal, "blm_transformed_conservation.csv"), show_col_types = FALSE)
tz <- read_csv(file.path(cal, "blm_transformed_zone.csv"), show_col_types = FALSE)
if (n_distinct(o$scope) < 9) warning("blm_metrics_overall.csv has ", n_distinct(o$scope), " provinces; re-run 08 with all nine")
if (any(o$status != "OPTIMAL")) warning("some calibration solves are not OPTIMAL")
lab <- function(x) tools::toTitleCase(gsub("_"," ",x)) |> sub(pattern="Kwazulu Natal", replacement="KwaZulu-Natal")
pal <- c("#1f77b4","#ff7f0e","#2ca02c","#d62728","#9467bd","#8c564b","#e377c2","#7f7f7f","#17becf")
names(pal) <- lab(sort(unique(o$scope)))
ZC <- c(Conservation="#2E7D32", REFS="#1565C0", Agriculture="#E65100")
cap <- "Endangered Wildlife Trust - 30x30 Conservation Planning"
th <- theme_bw(base_size=10) + theme(plot.title=element_text(face="bold"), legend.position="right")
blm_breaks <- c(1e-5,1e-4,1e-3,1e-2,1e-1)
blm_labs <- c("0.00001","0.0001","0.001","0.01","0.1")
bands <- annotate("rect", xmin=c(0.0008,0.0024), xmax=c(0.00125,0.00375), ymin=-Inf, ymax=Inf, fill="#2E7D32", alpha=0.12)

# A.1 clumping index
d1 <- r |> mutate(Province=lab(scope), zone=factor(zone, levels=names(ZC)))
p1 <- ggplot(d1, aes(clumping_index, reorder(Province, desc(Province)), fill=zone)) +
  geom_col(position=position_dodge(width=0.8), width=0.75) +
  geom_vline(xintercept=1, linetype="dashed") +
  scale_fill_manual(values=ZC) + scale_x_continuous(limits=c(0,1.05), breaks=seq(0,1,0.2)) +
  labs(title="Clumping at BLM = 0 relative to random allocation",
       x="Clumping index (boundary of BLM = 0 solution / mean boundary of random allocations)", y=NULL, fill="Zone", caption=cap) + th
ggsave(file.path(out, "figA1_clumping.png"), p1, width=9, height=6, dpi=300, bg="white")

# A.2 trade-off panels
d2 <- o |> filter(blm>0) |> mutate(Province=lab(scope)) |>
  transmute(Province, blm, `Boundary reduction (%)`=pct_boundary_reduction, `Cost increase (%)`=pct_cost_increase,
            `Unlocked PUs in same zone as BLM = 0 (%)`=agree_unlocked_pct) |>
  pivot_longer(-c(Province,blm)) |>
  mutate(name=factor(name, levels=c("Boundary reduction (%)","Cost increase (%)","Unlocked PUs in same zone as BLM = 0 (%)")))
p2 <- ggplot(d2, aes(blm, value, colour=Province)) + bands + geom_line() + geom_point(size=1.3) +
  facet_wrap(~name, ncol=1, scales="free_y") +
  scale_x_log10(breaks=blm_breaks, labels=blm_labs) + scale_colour_manual(values=pal) +
  labs(title="Effect of the BLM on boundary length, cost and allocation (relative to BLM = 0)",
       subtitle="Shaded: BLM 0.001 and 0.003, the values offered in the app", x="BLM (log scale)", y=NULL, caption=cap) + th
ggsave(file.path(out, "figA2_tradeoff.png"), p2, width=9, height=9, dpi=300, bg="white")

# A.3 transformed land in Conservation
d3 <- tc |> filter(blm>0) |> mutate(Province=lab(scope))
p3 <- ggplot(d3, aes(blm, change_pct_points, colour=Province)) + bands + geom_hline(yintercept=0, colour="grey40") +
  geom_line() + geom_point(size=1.3) + scale_x_log10(breaks=blm_breaks, labels=blm_labs) + scale_colour_manual(values=pal) +
  labs(title="Change in the share of transformed land in the Conservation zone (relative to BLM = 0)",
       subtitle="SANLC 2022: cultivated (classes 32-41) and built-up / mines (47-72)",
       x="BLM (log scale)", y="Change in % transformed (percentage points)", caption=cap) + th
ggsave(file.path(out, "figA3_transformed_change.png"), p3, width=9, height=5.5, dpi=300, bg="white")

# A.4 gained vs lost
d4 <- tc |> filter(blm>0) |> mutate(Province=lab(scope)) |>
  select(Province, blm, Gained=gained_pct_transformed, Lost=lost_pct_transformed, ref=scope_pct_transformed_unlocked) |>
  pivot_longer(c(Gained,Lost), names_to="type", values_to="pct")
refs <- d4 |> distinct(Province, ref)
p4 <- ggplot(d4, aes(blm, pct, colour=type)) + bands +
  geom_hline(data=refs, aes(yintercept=ref), linetype="dashed", colour="grey40") +
  geom_line() + geom_point(size=1.2) + facet_wrap(~Province, scales="free_y") +
  scale_x_log10(breaks=c(1e-4,1e-3,1e-2,1e-1), labels=c("0.0001","0.001","0.01","0.1")) +
  scale_colour_manual(values=c(Gained="#C62828", Lost="#2E7D32"), labels=c("Moved into Conservation","Moved out of Conservation")) +
  labs(title="Transformed land in planning units moved into and out of the Conservation zone by the BLM",
       subtitle="Dashed: all unlocked planning units in the province", x="BLM (log scale)", y="% transformed", colour=NULL, caption=cap) +
  th + theme(legend.position="bottom", axis.text.x=element_text(angle=45, hjust=1))
ggsave(file.path(out, "figA4_transformed_gained_lost.png"), p4, width=10, height=8, dpi=300, bg="white")

# Tables (Agriculture inflation is expressed as % of the province area,
# approximated by the BLM = 0 Conservation area / 0.33)
t1 <- o |> filter(blm %in% c(0.001,0.003)) |> mutate(Province=lab(scope)) |>
  select(Province, blm, cost=pct_cost_increase, bnd=pct_boundary_reduction, agree=agree_unlocked_pct) |>
  pivot_wider(names_from=blm, values_from=c(cost,bnd,agree))
write_csv(t1 |> mutate(across(where(is.numeric), ~round(.x,2))), file.path(out, "tableA1.csv"))
t2 <- tc |> filter(blm %in% c(0.001,0.003,0.01)) |> mutate(Province=lab(scope)) |>
  select(Province, blm, change_pct_points, change_transformed_km2, gained_pct_transformed, lost_pct_transformed, cons_pct_transformed)
write_csv(t2 |> mutate(across(where(is.numeric), ~round(.x,2))), file.path(out, "tableA2.csv"))
base <- tc |> filter(blm==0) |> transmute(Province=lab(scope), cons0=round(cons_pct_transformed,2), unl=round(scope_pct_transformed_unlocked,1))
write_csv(base, file.path(out, "tableA2_base.csv"))
ag <- tz |> filter(zone=="Agriculture") |> group_by(scope) |> arrange(blm, .by_group=TRUE) |>
  mutate(extra_pct_scope = 100*(area_km2-area_km2[blm==0]) / (tz$area_km2[tz$scope==first(scope) & tz$blm==0 & tz$zone=="Conservation"] / 0.33)) |>
  ungroup() |> filter(blm>=0.003) |> transmute(Province=lab(scope), blm, extra=round(extra_pct_scope,2))
write_csv(ag, file.path(out, "agri_inflation.csv"))
ps <- o |> filter(blm %in% c(0.001,0.003)) |> mutate(Province=lab(scope)) |> select(Province, blm, penalty_share, solve_mins)
write_csv(ps |> mutate(penalty_share=signif(penalty_share,2), solve_mins=round(solve_mins,1)), file.path(out, "penalty.csv"))
