# 12_travel_time_figures.R: main Figures 2, 3 and 4 and Supplementary Appendix Figure 17 (the uniform sample), the time-saved
#   comparison quoted in the Results and the counts the captions quote.
#
# What it does: reads step 10's curves and break-even speeds for the uniform sample (sample 1) and draws, with the functions of
#   Code/lib/travel_time_figures.R:
#   Figure 2 (the mean travel time), Figure 3 (the share of trips faster than driving, with the break-even speeds) and Figure 4
#     (the mean time saved over driving), by target and sector, against the average speed of the car, every 0.25 km/h from 5 to
#     80 km/h; 16 x 9 in at 300 dpi;
#   Supplementary Appendix Figure 17: multimodal minus metro-only, the mean travel time and the mean time saved, from the points
#     Figures 2 and 4 plot, set at its printed size (the canvas at which, trimmed of its white border and fitted to the
#     appendix's 7.9 x 9.75 in figure box, its tick and key labels print at 8 pt).
#   Checks: every curve has its 301 speeds; every plotted point equals its input; Figure 3's break-even lines and labels are the
#   break-even speeds; and it reports any point beyond the axis limits (the time saved is shown from 0 to 7 h).
#   Then the time-saved comparison of the Results (multimodal against metro-only, from Figure 17's time-saved rows, 10 to 40 km/h),
#   a check of the random targets' eligible draws per home (from step 10's trips, against the tables step's counts) and the
#   counts the captions quote (homes reached by transit; homes with a trip faster than driving).
# The population-weighted versions (Appendix Figures 16, 18, 19 and 20) are drawn by the same functions from sample 3's curves,
#   which are not public; this script draws the uniform sample only.
# Inputs (from outputs/ or the data record's checkpoints/): travel_time_curves_s1.rds, breakeven_speeds_s1.csv and
#   trips_at_24_8_and_37_8_s1.rds (step 10); table1_eligible_draws_s1.csv (the tables step, for the check).
# Outputs (outputs/): figures/Figure 2.tiff, Figure 3.tiff, Figure 4.tiff and Supplementary Appendix Figure 17.tiff (300 dpi,
#   RGB, LZW); differences_multimodal_minus_metro_only_s1.rds (Figure 17's points); time_saved_multimodal_vs_metro_only_s1.csv
#   and time_saved_multimodal_vs_metro_only_points_s1.csv; caption_numbers_reach_and_faster_s1.csv.
# Run: Rscript Code/12_travel_time_figures.R     (about 2 minutes; reads the 94 MB trips file for the check of the draws)

source("Code/paths.R")
options(warn = 1, width = 200)
source(file.path(ROOT, "Code", "lib", "travel_time_figures.R"))
suppressMessages(library(data.table))
F_EV <- ckpt("travel_time_curves_s1.rds", "829bc774"); F_BE <- ckpt("breakeven_speeds_s1.csv", "be565c6f")
F_TR <- ckpt("trips_at_24_8_and_37_8_s1.rds", "69bb8b34"); F_EL <- ckpt("table1_eligible_draws_s1.csv", "7204e0a3")   # for the check of the draws
cat(sprintf("Travel-time figures, run %s, the uniform sample. Inputs: %s %s; %s %s; %s %s; %s %s\n", format(Sys.time(), "%d %b %Y %H:%M"),
            basename(F_EV), md5_8(F_EV), basename(F_BE), md5_8(F_BE), basename(F_TR), md5_8(F_TR), basename(F_EL), md5_8(F_EL)))
TAG <- "unweighted"                       # the uniform sample (sample 1)

# ---- 1. the inputs, in the figures' layout ----
RES <- list(unweighted = prep(F_EV, F_BE))
e <- RES[[TAG]]$ev_fine; n_per <- table(paste(e$anchor, e$Mode, e$Init))
stopifnot(all(n_per == length(FIG_SPEEDS)), identical(sort(unique(e$speed)), FIG_SPEEDS))
cat(sprintf("   %d curves x %d speeds (5 to 80 km/h); break-even speeds: %d of %d curves (metro-only and multimodal)\n",
            length(n_per), length(FIG_SPEEDS), sum(is.finite(RES[[TAG]]$be$be)), nrow(RES[[TAG]]$be)))
rm(e, n_per)

# ---- 2. Figures 2, 3 and 4 ----
sv_write <- function(file, p, w, h, dpi = 300) { f <- outp("figures", file)
  ggsave(f, p, width = w, height = h, dpi = dpi, bg = "white", compression = "lzw"); cat(sprintf("   wrote figures/%s (%g x %g in, %d dpi)\n", file, w, h, dpi)) }
draw_main_figures(RES, TAG, c("Figure 2", "Figure 3", "Figure 4"), sv_write)

# ---- 3. every plotted point against its input; Figure 3's break-even lines and labels ----
fd <- FIG$to_fd(RES[[TAG]]$ev_fine, RES[[TAG]]$be); pal <- FIG$PAL$colour
r2 <- check_points(FIG$mk_fig2(fd, TAG, FALSE), fd, "mean_time", 60, pal, TRUE)
r3 <- check_points(FIG$mk_fig3(fd, TAG, FALSE), fd, "pct", 1, pal, FALSE)
r4 <- check_points(FIG$mk_fig4(fd, TAG, FALSE), fd, "saved", 1, pal, FALSE)
bb <- check_be(FIG$mk_fig3(fd, TAG, FALSE), fd)
CK <- data.frame(figure = c("Figure 2 (travel time)", "Figure 3 (percent faster)", "Figure 4 (time saved)"),
                 points = c(r2["points"], r3["points"], r4["points"]), undefined = c(r2["undefined"], r3["undefined"], r4["undefined"]),
                 max_gap = c(r2["max_gap"], r3["max_gap"], r4["max_gap"]), be_lines = c(NA, bb["lines"], NA), be_lines_gap = c(NA, bb["lines_gap"], NA),
                 be_labels_equal = c(NA, as.logical(bb["labels_equal"]), NA))
cat("\n   plotted points against the inputs (gap in the plotted unit):\n"); print(CK, row.names = FALSE)
stopifnot(all(CK$max_gap == 0), all(CK$be_lines_gap[!is.na(CK$be_lines_gap)] == 0), all(CK$be_labels_equal[!is.na(CK$be_labels_equal)]))
# points beyond the axis limits (the population-weighted travel time is shown from 0 to 8 h; the time saved from 0 to 7 h,
#   0 to 6 h population-weighted)
beyond <- function(ev, tg) { e <- as.data.frame(ev); e <- e[e$Mode %in% MODES & e$speed %in% FIG_SPEEDS, ]; out <- NULL
  if (tg == "weighted") { a <- e[is.finite(e$mean_time) & e$mean_time / 60 > 8, ]
    if (nrow(a)) out <- rbind(out, a %>% group_by(anchor, Mode, Init) %>% summarise(what = "travel time above 8 h", points = n(), from_kmh = min(speed), to_kmh = max(speed), .groups = "drop")) }
  ytop <- if (tg == "weighted") 6 else 7
  b <- e[e$Mode != "Car" & is.finite(e$saved) & (e$saved > ytop | e$saved < 0), ]
  if (nrow(b)) out <- rbind(out, b %>% group_by(anchor, Mode, Init) %>% summarise(what = sprintf("time saved outside 0 to %d h", ytop), points = n(), from_kmh = min(speed), to_kmh = max(speed), .groups = "drop"))
  if (is.null(out)) data.frame(note = "none") else as.data.frame(out) }
cat("\n   points beyond the axis limits:\n"); print(beyond(RES[[TAG]]$ev_fine, TAG), row.names = FALSE)

# ---- 4. Supplementary Appendix Figure 17, at its printed size ----
CAP <- list(); sv_keep <- function(file, p, w, h, dpi = 300) { CAP[[file]] <<- list(p = p, w = w, h = h, dpi = dpi); invisible(NULL) }
DIFF <- draw_differences(RES, TAG, sv_keep)
saveRDS(DIFF, outp("differences_multimodal_minus_metro_only_s1.rds"))
cat(sprintf("\n   Figure 17's points (multimodal minus metro-only, every plotted point): %s rows\n", format(nrow(DIFF[[TAG]]), big.mark = ",")))
print_size_difference_figure("S17", CAP[["Figure S17.tiff"]]$p, outp("figures", "Supplementary Appendix Figure 17.tiff"))

# ---- 5. the time-saved comparison quoted in the Results ----
cat("\n   the time-saved comparison (multimodal against metro-only, 10 to 40 km/h):\n")
time_saved_comparison(DIFF, outp("time_saved_multimodal_vs_metro_only_points_s1.csv"), outp("time_saved_multimodal_vs_metro_only_s1.csv"))

# ---- 6. eligible random draws per home (at 37.8 km/h, the trips started by car), from the trips, against the tables step's counts ----
elig <- function(f_tr) { X <- as.data.table(readRDS(f_tr)); h1 <- sort(unique(X$how))[1]
  X <- X[dest_type %in% c("random_priv", "random_pub") & abs(v - 37.8) < 1e-9 & how == h1]
  A <- X[, .(mo = uniqueN(k[is.finite(mo_total)]), mm = uniqueN(k[is.finite(mm_total)])), by = .(dest_type, home)]
  rm(X); invisible(gc())
  rbind(A[, .(mode = "metro-only", mean = round(mean(mo), 2), min = min(mo), max = max(mo), homes = .N), by = dest_type],
        A[, .(mode = "multimodal", mean = round(mean(mm), 2), min = min(mm), max = max(mm), homes = .N), by = dest_type]) }
a <- elig(F_TR); b <- read.csv(F_EL, stringsAsFactors = FALSE)
a$target <- a$dest_type; m <- merge(as.data.frame(a), b, by = c("mode", "target"))
m$same <- abs(m$mean - round(m$mean_eligible, 2)) < 1e-9 & m$min == m$min_eligible & m$max == m$max_eligible & m$homes == m$origins
cat("\n   eligible random draws per home: from the trips, and the tables step's counts:\n")
print(m[, c("mode", "target", "mean", "min", "max", "homes", "mean_eligible", "min_eligible", "max_eligible", "same")], row.names = FALSE)
rm(a, b, m); invisible(gc())

# ---- 7. the numbers the captions quote (homes reached by transit; homes with a trip faster than driving) ----
ev <- as.data.table(readRDS(F_EV))[Mode %in% MODES[-1]]
R <- ev[, .(reach_min = min(n_reach), reach_max = max(n_reach)), by = .(anchor, Mode, Init)]
cat("\n   every curve reaches the same number of homes at every speed:", all(R$reach_min == R$reach_max), "\n")
print(dcast(R[Init == "car"], anchor ~ Mode, value.var = "reach_min"), row.names = FALSE)
W <- ev[grepl("^random", anchor) & (abs(speed - 20) < 1e-9 | abs(speed - 40) < 1e-9 | abs(speed - 60) < 1e-9), .(anchor, Mode, Init, speed, n_win)]
cat("   homes with at least one trip faster than driving, random targets, at 20, 40 and 60 km/h:\n")
print(dcast(W, anchor + Mode + Init ~ speed, value.var = "n_win"), row.names = FALSE)
Z <- ev[anchor == "random_priv" & Init == "walk" & speed > 34 + 1e-9 & n_win > 0, .(from = min(speed), to = max(speed), fewest = min(n_win), most = max(n_win)), by = Mode]
cat("   random private, walk to the first stop, above 34 km/h (speeds with at least one home faster):\n"); print(Z, row.names = FALSE)
CN <- ev[, .(sample = TAG, anchor, Mode, Init, speed, n_reach, n_win)]
fwrite(CN[speed %in% c(10, 15, 20, 24.8, 30, 34, 35, 37.8, 40, 45, 50, 60)], outp("caption_numbers_reach_and_faster_s1.csv"))

cat("\nFiles written (MD5):\n")
for (f in c(file.path("figures", c("Figure 2.tiff", "Figure 3.tiff", "Figure 4.tiff", "Supplementary Appendix Figure 17.tiff")),
            "differences_multimodal_minus_metro_only_s1.rds", "time_saved_multimodal_vs_metro_only_s1.csv",
            "time_saved_multimodal_vs_metro_only_points_s1.csv", "caption_numbers_reach_and_faster_s1.csv"))
  cat(sprintf("  %s  %s\n", md5_8(file.path(OUTR, f)), f))
