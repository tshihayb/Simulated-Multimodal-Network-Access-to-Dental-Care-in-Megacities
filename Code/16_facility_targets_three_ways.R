# 16_facility_targets_three_ways.R: Supplementary Appendix Table 2, the rows for the random origins' facility targets: how often the
#   nearest, median and farthest private and public facility differs when chosen by straight line, by road and on foot.
#
# For each origin and each target (nearest, median, farthest private and public facility):
#   - the choice by straight line: the straight-line targets (from the origin's road join), as in the straight-line step;
#   - the choice by road: the main analysis's own target (the route search's trips, ranked by the directed drive from the origin), and
#     the set of facilities that rank the same by the drive (a tie counts as the same; for the median, either of the two middle
#     facilities, of which the main analysis takes one by a seeded coin flip);
#   - the choice on foot: the same ranking on the walking network, for the origins that can walk to every facility of the sector.
#   "Differs by road" = the straight-line choice is not one of the road's choices; "differs on foot" likewise on the walking network;
#   "road and walk differ" = the main analysis's target is not one of the walk's choices.
# Checks: the main analysis's targets are the road's choices for every origin; the facilities, origins and sectors line up across files.
# Inputs (outputs/ or the data record's checkpoints/): routes_s<n>.rds (the route search's trips), straight_line_targets_s<n>.rds,
#   car_distances_s<n>.rds, walk_distances_s<n>.rds, walk_clinic_nearest_s1.csv (each facility's sector).
# Output (outputs/): facility_targets_three_ways_s<n>.csv (one row per sector and target).
# Run from the repository's top folder:  Rscript Code/16_facility_targets_three_ways.R 1   (the uniform sample; under a minute, up to about 3 GB)
source("Code/paths.R")
suppressMessages({ library(data.table); library(matrixStats) }); options(warn = 1, width = 200, scipen = 100)
ARGS <- commandArgs(TRUE); SAMPLE <- as.integer(ARGS[1]); stopifnot(SAMPLE %in% c(1L, 3L))
P <- function(...) { cat(sprintf(...), "\n", sep = ""); flush.console() }
F_TR <- ckpt(sprintf("routes_s%d.rds", SAMPLE), if (SAMPLE == 1L) "566d0220")
F_TS <- ckpt(sprintf("straight_line_targets_s%d.rds", SAMPLE), if (SAMPLE == 1L) "7de604a5")
F_AP <- ckpt(sprintf("car_distances_s%d.rds", SAMPLE), if (SAMPLE == 1L) "62866097")
F_WK <- ckpt(sprintf("walk_distances_s%d.rds", SAMPLE), if (SAMPLE == 1L) "e2f1b9ab")
F_CN <- ckpt("walk_clinic_nearest_s1.csv", "70fade85")
P("Facility targets by straight line, road and walk, sample %d", SAMPLE)
P("inputs: trips %s, straight-line targets %s, drives %s, walks %s, facilities %s", md5_8(F_TR), md5_8(F_TS), md5_8(F_AP), md5_8(F_WK), md5_8(F_CN))

STEP <- "drives"; AP <- readRDS(F_AP); H <- as.character(AP$homes$id); CL <- as.character(AP$clinics$id); V <- AP$car_home_to_clinic; rm(AP); invisible(gc())
stopifnot(length(H) == 10000L, length(CL) == 766L, identical(dim(V), c(10000L, 766L)), !anyNA(V))
CN <- fread(F_CN, colClasses = list(character = "id")); sec <- CN$sector[match(CL, CN$id)]
stopifnot(!anyNA(sec), sum(sec == "Private") == 732L, sum(sec == "Public") == 34L)
STEP <- "walks"; WH <- readRDS(F_WK)$walk_home_facility_dm; wi <- match(H, rownames(WH)); wj <- match(CL, colnames(WH)); stopifnot(!anyNA(wi), !anyNA(wj))
WK <- WH[wi, wj, drop = FALSE]; rm(WH); invisible(gc())
STEP <- "straight-line targets"; TS <- readRDS(F_TS); stopifnot(identical(as.character(TS$homes), H))
TG <- as.data.table(TS$targets)[, `:=`(id = as.character(id), target = as.character(target))]; rm(TS)
STEP <- "main-analysis targets"; TR <- as.data.table(readRDS(F_TR)$trips)[k == 0L & dest_type %like% "^(nearest|median|farthest)_(priv|pub)$"]
stopifnot(all(TR[, uniqueN(clinic), by = .(home, dest_type)]$V1 == 1L))   # the same target by car and on foot
TR <- unique(TR[, .(home, dest_type, clinic)]); stopifnot(nrow(TR) == 6L * 10000L)

STEP <- "counts"; rows <- list()
for (S in c("Private", "Public")) {
  s3 <- if (S == "Private") "priv" else "pub"; jj <- which(sec == S); n <- length(jj)
  Vs <- V[, jj, drop = FALSE]; Ws <- WK[, jj, drop = FALSE]
  okw <- rowSums(is.na(Ws)) == 0L                                    # origins that can walk to every facility of the sector
  vmin <- rowMins(Vs); vmax <- rowMaxs(Vs); v1 <- rowOrderStats(Vs, which = n / 2); v2 <- rowOrderStats(Vs, which = n / 2 + 1)
  Wo <- Ws[okw, , drop = FALSE]; wmin <- wmax <- w1 <- w2 <- rep(NA_real_, nrow(Ws))
  wmin[okw] <- rowMins(Wo); wmax[okw] <- rowMaxs(Wo); w1[okw] <- rowOrderStats(Wo, which = n / 2); w2[okw] <- rowOrderStats(Wo, which = n / 2 + 1); rm(Wo)
  for (t in c("nearest", "median", "farthest")) {
    dt <- paste0(t, "_", s3)
    sl <- TG[dest_type == dt]; stopifnot(nrow(sl) == 10000L); ks <- match(sl$target[match(H, sl$id)], CL[jj]); stopifnot(!anyNA(ks))
    rd <- TR[dest_type == dt]; kr <- match(rd$clinic[match(H, rd$home)], CL[jj]); stopifnot(!anyNA(kr))
    ix <- cbind(seq_along(H), ks); ixr <- cbind(seq_along(H), kr)
    vs <- Vs[ix]; vr <- Vs[ixr]; ws <- Ws[ix]; wr <- Ws[ixr]
    is_choice <- function(x, lo, hi, a, b) switch(t, nearest = x == lo, farthest = x == hi, median = x == a | x == b)
    stopifnot(all(is_choice(vr, vmin, vmax, v1, v2)))               # the main analysis took one of the road's choices, every origin
    d_road <- !is_choice(vs, vmin, vmax, v1, v2)
    d_walk <- !is_choice(ws, wmin, wmax, w1, w2)[okw]
    d_rw <- !is_choice(wr, wmin, wmax, w1, w2)[okw]
    gap <- if (t == "median") NA_real_ else median(abs(vs - vr)[d_road]) / 1e4   # km by road between the straight-line choice and the road's (decimetres)
    rows[[length(rows) + 1L]] <- data.table(sector = S, target = t, n = length(H), road_differs = sum(d_road), road_pct = 100 * mean(d_road),
      n_walk = sum(okw), walk_differs = sum(d_walk), walk_pct = 100 * mean(d_walk), road_walk_differs = sum(d_rw), road_walk_pct = 100 * mean(d_rw),
      gap_road_median_km = gap)
  }
}
TB <- rbindlist(rows)
P("\nCHECK: the main analysis's target is one of the road's choices for every origin and target: PASS")
P("origins that can walk to every facility: private %s, public %s (of 10,000)", format(TB[sector == "Private"]$n_walk[1], big.mark = ","),
  format(TB[sector == "Public"]$n_walk[1], big.mark = ","))
P("\nHOW OFTEN THE CHOICE DIFFERS (sample %d; percentages of the origins counted):", SAMPLE)
for (i in seq_len(nrow(TB))) with(TB[i], P("  %-8s %-9s by road vs straight line %5.1f%% (%s of %s) | on foot vs straight line %5.1f%% (%s of %s) | road vs foot %5.1f%%%s",
  sector, target, road_pct, format(road_differs, big.mark = ","), format(n, big.mark = ","), walk_pct, format(walk_differs, big.mark = ","),
  format(n_walk, big.mark = ","), road_walk_pct, if (is.na(gap_road_median_km)) "" else sprintf(" | where it differs, the two are a median %.2f km apart by road", gap_road_median_km)))
FO <- outp(sprintf("facility_targets_three_ways_s%d.csv", SAMPLE)); fwrite(TB, FO)
P("\nwritten: %s", FO)
