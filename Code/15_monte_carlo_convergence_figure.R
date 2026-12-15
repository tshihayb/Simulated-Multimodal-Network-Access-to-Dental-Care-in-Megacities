# 15_monte_carlo_convergence_figure.R: Supplementary Appendix Figure 7 (the Monte Carlo convergence of the random-target
#   estimates, the draws as made: without replacement) and the numbers its caption quotes, for the uniform sample.
#
# What it does: reads the trips of the tables step (one row per home, target and draw, at 37.8 km/h) and keeps the random
#   targets (10 draws per home and sector). With the functions of Code/lib/convergence_figure.R it computes, for the road
#   distance, the metro-only total chain and the multimodal total best path: the estimate (the mean over homes of each home's
#   mean over its eligible draws), the Monte Carlo standard error for 1 to 100 draws per home (with and without replacement)
#   and the running estimate over the first 1 to 10 draws (random order, seed 7) with its 95% band. The figure shows the draws
#   as made (without replacement: the error and the band use the finite-population correction).
#   Checks and printouts: draws per home and sector (10 different clinics each); eligible draws per home, against the tables
#   step's counts; the error at 10 draws; the public target's error without against with replacement; the draw count from
#   which the running estimate stays inside its band; the estimates against Table 1's random columns.
#   The figure is drawn at its printed size: the canvas at which, trimmed of its white border and fitted to the appendix's
#   7.9 x 9.6 in figure box, its tick and key labels print at 8 pt.
# The article's figure also has three rows for the population-weighted sample (sample 3), whose trips are not public; drawn
#   from the uniform sample alone, the figure has its three rows (each taller, in the same box).
# Inputs (the tables step's outputs, from outputs/ or the data record's checkpoints/): table1_frame_s1.rds (its trips),
#   table1_eligible_draws_s1.csv and table1_s1.csv (for the comparisons).
# Outputs (outputs/): figures/Supplementary Appendix Figure 7.tiff (300 dpi, RGB, LZW); monte_carlo_convergence_s1.rds (the
#   statistics: MC, AGG and RUN for both schemes; RUN_without_replacement and MC_without_replacement as drawn).
# Run: Rscript Code/15_monte_carlo_convergence_figure.R     (about 1 minute)

source("Code/paths.R")
options(warn = 1, width = 200)
source(file.path(ROOT, "Code", "lib", "convergence_figure.R"))
suppressMessages(library(data.table))
F1  <- ckpt("table1_frame_s1.rds", "c4dfe14f")               # the tables step's trips
EL1 <- ckpt("table1_eligible_draws_s1.csv", "7204e0a3")      # the tables step's eligible draws per home (for the check)
TB1 <- ckpt("table1_s1.csv", "9888763a")                     # Table 1
cat(sprintf("Monte Carlo convergence, run %s, the uniform sample. Inputs: %s %s; %s %s; %s %s\n", format(Sys.time(), "%d %b %Y %H:%M"),
            basename(F1), md5_8(F1), basename(EL1), md5_8(EL1), basename(TB1), md5_8(TB1)))

COLS <- c("rp_id", "dest_type", "k", "clinic", "road_dist_m", "metro_only_total_m", "multi_total_m")
rd <- function(f) { z <- as.data.table(readRDS(f)$frame); z <- z[grepl("^random", dest_type), ..COLS]; invisible(gc()); z }
FRAMES <- list(unweighted = rd(F1))

# ---- checks on the draws (counts only) ----
cat("\n==== the random draws: per home and sector ====\n")
for (tg in names(FRAMES)) { z <- FRAMES[[tg]]
  A <- z[, .(draws = .N, clinics = uniqueN(clinic)), by = .(dest_type, rp_id)]
  S <- A[, .(origins = .N, draws_min = min(draws), draws_max = max(draws), homes_with_a_repeated_clinic = sum(clinics < draws)), by = dest_type]
  D <- z[, .(clinics_ever_drawn = uniqueN(clinic)), by = dest_type]
  cat("--", tg, "\n"); print(merge(S, D, by = "dest_type"), row.names = FALSE)
  E <- z[, .(`metro-only` = sum(is.finite(metro_only_total_m)), multimodal = sum(is.finite(multi_total_m)), road = sum(is.finite(road_dist_m))), by = .(dest_type, rp_id)]
  L <- melt(E, id.vars = c("dest_type", "rp_id"), variable.name = "mode", value.name = "n")[, .(mean = round(mean(n), 2), min = min(n), max = max(n), homes = .N), by = .(mode, dest_type)]
  L[, mode := as.character(mode)]; b <- as.data.table(read.csv(EL1, stringsAsFactors = FALSE))   # against the tables step's counts
  L <- merge(L, b, by.x = c("mode", "dest_type"), by.y = c("mode", "target"), all.x = TRUE)
  L$same_as_table_counts <- ifelse(is.na(L$mean_eligible), NA, abs(L$mean - round(L$mean_eligible, 2)) < 1e-9 & L$min == L$min_eligible & L$max == L$max_eligible)
  cat("   eligible draws per home (draws with a value), and the tables step's counts:\n")
  print(L[, .(mode, dest_type, mean, min, max, homes, table_mean = mean_eligible, table_min = min_eligible, table_max = max_eligible, same_as_table_counts)], row.names = FALSE) }

# ---- the statistics (both sampling schemes) ----
Pu <- prep_tag("unweighted")
RUN <- bind_rows(Pu$run) %>% mutate(weighting = factor(weighting, WLV), mlab = factor(mlab, MLV))
MC  <- bind_rows(Pu$mc)  %>% mutate(weighting = factor(weighting, WLV), mlab = factor(mlab, MLV))
AGG <- bind_rows(Pu$agg) %>% mutate(weighting = factor(weighting, WLV), mlab = factor(mlab, MLV))

cat("\n==== MCSE at m=10 (km and % of estimate) ====\n")
MC %>% filter(m == 10) %>%
  transmute(weighting, mlab, dest_type, scheme, theta = round(theta, 2),
            mcse_km = round(mcse, 4), pct = round(pct, 3)) %>%
  arrange(weighting, mlab, dest_type, scheme) %>% as.data.frame() %>% print(row.names = FALSE)
AGGb <- row_lab(AGG)

# ---- the draws as made: without replacement ----
RUNw <- RUN %>% mutate(mcse_m = mcse_m * FPC(dest_type, m), lo = theta - 1.96 * mcse_m, hi = theta + 1.96 * mcse_m)
MCw  <- MC %>% filter(scheme == "Without replacement")
ann10w <- MCw %>% filter(m == 10, dest_type == "random_priv") %>% mutate(lab = sprintf("m=10: %.3f km (%.2f%%)", mcse, pct))
RUNwb <- row_lab(RUNw); MCwb <- row_lab(MCw); ann10wb <- row_lab(ann10w)
saveRDS(list(MC = as.data.frame(MC), AGG = as.data.frame(AGG), RUN = as.data.frame(RUN),
             RUN_without_replacement = as.data.frame(RUNw), MC_without_replacement = as.data.frame(MCw)), outp("monte_carlo_convergence_s1.rds"))
cat("\n   the notes at 10 draws:", paste(ann10wb$lab, collapse = " | "), "\n")

# ---- the numbers the caption quotes ----
cat("\n==== error at 10 draws, every measure and target (km and percent of the estimate) ====\n")
R10 <- MC %>% filter(m == 10) %>% group_by(scheme) %>% summarise(mcse_km_min = min(mcse), mcse_km_max = max(mcse), pct_min = min(pct), pct_max = max(pct), .groups = "drop")
print(as.data.frame(R10), row.names = FALSE)
cat("-- public target at 10 draws, without against with replacement (ratio of the errors):\n")
print(as.data.frame(MC %>% filter(m == 10, dest_type == "random_pub") %>% select(weighting, mlab, scheme, mcse) %>% pivot_wider(names_from = scheme, values_from = mcse) %>%
  mutate(ratio = `Without replacement` / `With replacement`)), row.names = FALSE)
cat("\n==== stability: the first draw count from which the running estimate stays inside its 95% band (with-replacement band) ====\n")
first_in <- function(m, inside) { o <- order(m); m <- m[o]; inside <- inside[o]; k <- which(!rev(cumprod(rev(inside)) == 1)); if (length(k)) m[max(k)] + 1 else m[1] }
ST <- RUN %>% group_by(weighting, mlab, dest_type) %>% summarise(theta_km = first(theta), est_m1 = est[m == 1], est_m3 = est[m == 3],
  stays_inside_from_m = first_in(m, abs(est - theta) <= 1.96 * mcse_m + 1e-12), gap_m3_pct = 100 * abs(est[m == 3] - first(theta)) / first(theta), .groups = "drop")
print(as.data.frame(ST %>% mutate(across(where(is.numeric), ~ round(.x, 4)))), row.names = FALSE)
STw <- RUNw %>% group_by(weighting, mlab, dest_type) %>% summarise(stays_inside_from_m = first_in(m, abs(est - theta) <= 1.96 * mcse_m + 1e-12), .groups = "drop")
cat("-- the same with the without-replacement band:\n"); print(as.data.frame(STw), row.names = FALSE)
cat("\n==== the 10-draw estimates (km) against Table 1's random columns ====\n")
tb <- read.csv(TB1, stringsAsFactors = FALSE, check.names = FALSE)
rows <- tb[grepl("road|chain|best path", tb$label, ignore.case = TRUE) & !grepl("ratio", tb$label, ignore.case = TRUE), c("label", "random_priv", "random_pub")]
cat("-- Table 1 rows:\n"); print(rows, row.names = FALSE)
print(as.data.frame(AGG %>% transmute(weighting, mlab, dest_type, theta_km = round(theta, 3), origins = Norig, eligible_draws = elig)), row.names = FALSE)

# ---- Supplementary Appendix Figure 7, at its printed size ----
TIF <- outp("figures", "Supplementary Appendix Figure 7.tiff")
z <- print_canvas(TIF); ii <- image_info(image_read(TIF))
cat(sprintf("\nwritten figures/%s: canvas %.3f x %.3f in at 300 dpi = %d x %d px; trimmed %.3f x %.3f in; in the %.1f x %.1f in box it prints %.2f x %.2f in (scale %.4f, aimed %.4f)\n",
            basename(TIF), z$canvas[1], z$canvas[2], ii$width, ii$height, z$trimmed[1], z$trimmed[2], BOX[1], BOX[2], z$printed[1], z$printed[2], z$scale, S_PRINT))
cat("\nFiles written (MD5):\n")
for (f in c(file.path("figures", "Supplementary Appendix Figure 7.tiff"), "monte_carlo_convergence_s1.rds")) cat(sprintf("  %s  %s\n", md5_8(file.path(OUTR, f)), f))
