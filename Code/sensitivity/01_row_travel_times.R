# 01_row_travel_times.R: the travel times and break-even speeds of one row of the break-even sensitivity analysis (Supplementary
#   Appendix Figure 21, and the sensitivity numbers in the text).
# A row is the main analysis with one assumption changed: either its own route search (--routes: the waits, crowding, stop time, red
#   lanes, walking weight, change penalty or preference weights; the shortest drives) or a setting of the trip minutes and the pick
#   (--walk-kmh, --park-station, --park-clinic-car, --park-clinic-walk, --tol, --rank) on the main analysis's routes. Run with every
#   default, it gives the main analysis's results on the 2.5 km/h grid (checked by check_rows_main.R).
# The same computation as the main analysis's travel-time step: each trip's route is the one chosen at that traffic speed (trip_choice(),
#   on the preference weights) and it is timed without the weights (trip_time(): leg 1, waits, rides, the walks inside, leg 3; the
#   minutes of a change and the walking weight belong to the route choice alone). The car: the drive on the car network at the traffic
#   speed, plus the row's parking minutes. The measures (Code/lib/sensitivity_measures.R) at the 33 speeds of the 2.5 km/h grid with
#   24.8 and 37.8 km/h; the break-even speed of each curve, where the share of trips faster than the car first falls below 50%: the
#   bracket from the 2.5 km/h grid, then bisection to 1e-6 km/h on the target's trips and way.
# Checks (the run stops unless each holds): the fast copy (Code/lib/sensitivity_rows.R) equals trip_time() for every trip, both ways,
#   at 12.5, 24.8 and 37.8 km/h (the same option, routes and best mode, the same weighted totals, the unweighted minutes within 1e-9);
#   the measures summed all kinds at once equal the step taken one kind at a time at 5, 24.8, 37.8 and 80 km/h; the measures recomputed
#   a second way (data.table group means) at 12.5, 24.8 and 37.8 km/h; each break-even checked with trip_time() itself on both ends of
#   its last bracket.
# Inputs: the routes of the row's route search (routes_s<n>.rds for the main routes, sensitivity/routes_<label>_s<n>.rds for a row's own;
#   from outputs/ or the data record's checkpoints/), the drives (car_distances_s<n>.rds, or the shortest drives with --car-distances).
# Writes (outputs/sensitivity/rows/): travel_time_curves_<tag>_s<n>.rds and .csv (the measures at every speed), breakeven_speeds_<tag>_s<n>.csv
#   (each curve's break-even, the shares at 5 and 80 km/h, the crossings of 50% on the grid), trips_at_24_8_and_37_8_<tag>_s<n>.rds
#   (trip_time()'s rows at 24.8 and 37.8 km/h, with the drive).
# Usage, from the repository's top folder (the options: Code/lib/sensitivity_rows.R):
#   Rscript Code/sensitivity/01_row_travel_times.R 1 --routes wbest                 (a row with its own route search)
#   Rscript Code/sensitivity/01_row_travel_times.R 1 --tag kmh2 --walk-kmh 2         (a setting on the main routes)
#   Rscript Code/sensitivity/01_row_travel_times.R 1 --routes carshort --car-distances sensitivity/car_distances_shortest_s1.rds
# About 11 minutes a row and up to about 3 GB of memory.
source("Code/paths.R")
cat("Break-even sensitivity analysis: one row's travel times and break-even speeds.\n")
source(file.path(ROOT, "Code", "lib", "sensitivity_rows.R"))   # the options, the trips, the drives, the homes' groups and the fast copy
FN <- function(what, ext) outp("sensitivity", "rows", sprintf("%s_%s_s%d.%s", what, TAG, SAMPLE, ext))   # the files written

# ---------------- 3. the fast copy against trip_time(), every trip, both ways ----------------
SPD <- seq(5, 80, 2.5); V_MAIN <- c(12.5, 24.8, 37.8); V_RAND <- numeric(0)   # the 2.5 km/h grid; trip_time() checked at 3 speeds
F0 <- mk_fast(B)
cat(sprintf("\n(2) THE FAST COPY AGAINST trip_time(): every trip with a transit trip, both ways (%s), at %d speeds (%d main, %d drawn at random)\n",
            format(nrow(F0$TK), big.mark = ","), length(V_MAIN) + length(V_RAND), length(V_MAIN), length(V_RAND)))
KEEP <- list(); CK <- list()
for (v in c(V_MAIN, V_RAND)) {
  t1 <- Sys.time(); TT <- trip_time(B, v, CH = trip_choice(B, v, NULL, TOL, RANK == "on")); t2 <- Sys.time(); X <- at_speed(F0, v); t3 <- Sys.time()
  stopifnot(identical(TT$tk, X$tk))
  same <- identical(TT$orow, X$orow) && identical(TT$ri, X$ri) && identical(TT$mri, X$mri) && identical(TT$best, X$best) &&
          identical(TT$mm_w, X$mm_w) && identical(TT$mo_w, X$mo_w) && identical(TT$best_w, X$best_w) &&
          identical(is.na(TT$mm_total), is.na(X$mm_t)) && identical(is.na(TT$mo_total), is.na(X$mo_t)) && identical(is.na(TT$best_min), is.na(X$best_t))
  dmx <- max(abs(TT$mm_total - X$mm_t), abs(TT$mo_total - X$mo_t), abs(TT$best_min - X$best_t), na.rm = TRUE)
  CK[[length(CK) + 1]] <- data.table(v = v, same_choice = same, max_minutes_diff = dmx, ref_s = as.numeric(difftime(t2, t1, units = "secs")), fast_s = as.numeric(difftime(t3, t2, units = "secs")))
  if (!same || dmx > 1e-9) { print(rbindlist(CK)); stop(sprintf("the fast copy differs from trip_time() at %.6f km/h", v)) }
  if (v %in% c(24.8, 37.8)) KEEP[[sprintf("%.1f", v)]] <- TT
}
CK <- rbindlist(CK)
cat(sprintf("   ALL EQUAL: the same option, routes, best mode and weighted totals for every trip at all %d speeds; the largest gap in the unweighted minutes %.1e min.\n",
            nrow(CK), max(CK$max_minutes_diff)))
cat(sprintf("   time a speed: trip_time() %.1f s, the fast copy %.2f s (both ways, every trip). [%s]\n", mean(CK$ref_s), mean(CK$fast_s), el()))
if (!is.null(F0$PL)) { x <- KEEP[["37.8"]]; oth <- !is.na(x$orow) & !B$options$base[ifelse(is.na(x$orow), 1L, x$orow)]   # the rapid-bus platforms: a count
  cat(sprintf("   the platforms at 37.8 km/h: trips whose chosen option starts or ends at another platform than the base one %s (by car %s, on foot %s); option rows %s, of them other platforms %s.\n",
              format(sum(oth), big.mark = ","), format(sum(oth & x$how == "by car"), big.mark = ","), format(sum(oth & x$how == "on foot"), big.mark = ","),
              format(nrow(B$options), big.mark = ","), format(sum(!B$options$base), big.mark = ","))); rm(x, oth) }
TRIPS2 <- rbindlist(lapply(names(KEEP), function(s) { x <- copy(KEEP[[s]]); x[, drive_min := TR$road_km[trip] / v * 60]; x }))   # v: trip_time()'s column (the speed)
saveRDS(TRIPS2, FN("trips_at_24_8_and_37_8", "rds")); rm(KEEP, TRIPS2, TT, X); invisible(gc())
cat(sprintf("   the trips at 24.8 and 37.8 km/h saved (trip_time()'s rows and the drive). [%s]\n", el()))

# ---------------- 4. the measures at every speed of the grid ----------------
source(file.path(ROOT, "Code", "lib", "sensitivity_measures.R"))   # MODES, INITS, times_of(), eval_one(), measures_at()
V_GRID <- sort(c(SPD, 24.8, 37.8))
roadm <- agg2(TR$road_km, rep(1, NT), TR$og, C0); EV <- vector("list", length(V_GRID)); XS <- list(); SAME1 <- logical(0)
for (j in seq_along(V_GRID)) { v <- V_GRID[j]; X <- at_speed(F0, v); EV[[j]] <- measures_at(X, v)
  if (v %in% c(5, 24.8, 37.8, 80)) {   # the batched measures against eval_one() (the step taken one kind at a time): identical
    car <- TR$road_km / v * 60; out <- list(EV[[j]][Mode == "Car"])
    for (md in names(MODES)) for (ini in names(INITS)) out[[length(out) + 1]] <- eval_one(times_of(X, MODES[[md]], INITS[[ini]], NT) + park_t(ini), car + park_c(ini), TR$og, C0, md, ini, v)
    SAME1 <- c(SAME1, isTRUE(all.equal(as.data.frame(rbindlist(out)), as.data.frame(EV[[j]]), tolerance = 0))) }
  if (v %in% c(12.5, 24.8, 37.8)) XS[[sprintf("%.1f", v)]] <- X
  if (j %% 50 == 0) cat(sprintf("   %d of %d speeds [%s]\n", j, length(V_GRID), el())) }
stopifnot(length(SAME1) == 4L, all(SAME1))
EV <- rbindlist(EV); saveRDS(EV, FN("travel_time_curves", "rds")); fwrite(EV, FN("travel_time_curves", "csv"))
cat(sprintf("\n(3) THE MEASURES at %d speeds (%s): %s rows written. [%s]\n", length(V_GRID), "the 2.5 km/h grid, 24.8, 37.8",
            format(nrow(EV), big.mark = ","), el()))
cat("   the measures summed all kinds at once equal the step taken one kind at a time (at 5, 24.8, 37.8 and 80 km/h): identical.\n")

# the measures a second way (data.table group means, not agg2), at 12.5, 24.8 and 37.8 km/h
D2 <- list(); smax <- function(x) if (all(is.na(x))) 0 else max(x, na.rm = TRUE)
for (s in names(XS)) { v <- as.numeric(s); X <- XS[[s]]
  for (md in names(MODES)) for (ini in names(INITS)) {
    d <- data.table(anchor = TR$anchor, home = TR$home, t = times_of(X, MODES[[md]], INITS[[ini]], NT) + park_t(ini), car = TR$road_km / v * 60 + park_c(ini))[!is.na(t) & !is.na(car)]
    h <- d[, .(mt = mean(t), pc = mean(t < car), sv = if (any(t < car)) mean((car - t)[t < car]) else NA_real_), by = .(anchor, home)]
    a <- h[, .(mean_time = mean(mt), pct = 100 * mean(pc), saved = mean(sv, na.rm = TRUE) / 60, n_reach = .N, n_win = sum(!is.na(sv))), by = anchor]
    e <- EV[Mode == md & Init == ini & speed == v][match(a$anchor, anchor)]
    D2[[length(D2) + 1]] <- data.table(v = v, Mode = md, Init = ini, d_mean = max(abs(a$mean_time - e$mean_time)), d_pct = max(abs(a$pct - e$pct)),
                                       d_saved = smax(abs(a$saved - e$saved)), d_n = max(abs(a$n_reach - e$n_reach), abs(a$n_win - e$n_win))) } }
D2 <- rbindlist(D2); stopifnot(all(D2$d_mean < 1e-9), all(D2$d_pct < 1e-9), all(D2$d_saved < 1e-9), all(D2$d_n == 0))
cat(sprintf("   the same measures recomputed a second way at 12.5, 24.8 and 37.8 km/h: equal (largest gaps: mean %.1e min, share %.1e points, saved %.1e h; counts equal).\n",
            max(D2$d_mean), max(D2$d_pct), max(D2$d_saved)))
rm(XS); invisible(gc())

# ---------------- 5. the break-even speeds: the 2.5 km/h bracket, then bisection to 1e-6 km/h ----------------
K <- unique(EV[Mode != "Car", .(anchor, Mode, Init)]); K[, `:=`(be = NA_real_, lo0 = NA_real_, hi0 = NA_real_, pct5 = NA_real_, pct80 = NA_real_, crossings = NA_integer_)]
SUB <- list()
DO <- seq_len(nrow(K))
cat(sprintf("   bisection for all %d curves.\n", nrow(K)))
for (i in seq_len(nrow(K))) {
  z <- EV[anchor == K$anchor[i] & Mode == K$Mode[i] & Init == K$Init[i]][order(speed)]
  set(K, i, "pct5", z$pct[z$speed == 5]); set(K, i, "pct80", z$pct[z$speed == 80])
  zf <- z[speed %in% seq(5, 80, 0.25)]; set(K, i, "crossings", as.integer(sum(diff(zf$pct >= 50) != 0, na.rm = TRUE)))   # times the curve crosses 50% on the grid
  zs <- z[speed %in% SPD]; j <- which(zs$pct < 50)[1]; if (is.na(j) || j == 1 || !(i %in% DO)) next
  key <- paste(K$anchor[i], K$Init[i])
  if (is.null(SUB[[key]])) { tr <- TR[anchor == K$anchor[i]]; tr <- copy(tr); tr[, og := as.integer(factor(home))]
    tks <- B$trips[trip %in% tr$trip & how == INITS[[K$Init[i]]] & status == "trip", tk]
    SUB[[key]] <- list(tr = tr, C = mk_codes(tr), F = mk_fast(B, keep_tk = tks), tks = tks) }
  S <- SUB[[key]]; col <- MODES[[K$Mode[i]]]; how <- INITS[[K$Init[i]]]
  pf <- function(s) { X <- at_speed(S$F, s); t <- rep(NA_real_, NT); t[X$trip] <- X[[col]]; t <- t[S$tr$trip] + park_t(K$Init[i]); car <- S$tr$road_km / s * 60 + park_c(K$Init[i])
    re <- !is.na(t) & !is.na(car); 100 * agg2(as.numeric(re & t < car), as.numeric(re), S$tr$og, S$C)$val }
  lo <- zs$speed[j - 1]; hi <- zs$speed[j]; stopifnot(pf(lo) >= 50, pf(hi) < 50)
  while (hi - lo > 1e-6) { m <- (lo + hi) / 2; if (pf(m) >= 50) lo <- m else hi <- m }
  set(K, i, "be", (lo + hi) / 2); set(K, i, "lo0", lo); set(K, i, "hi0", hi) }
cat(sprintf("\n(4) THE BREAK-EVEN SPEEDS: %d curves, %d with a break-even between 5 and 80 km/h. [%s]\n", nrow(K), sum(!is.na(K$be)), el()))
# each break-even's last bracket with trip_time() itself (the target's trips and way; the routes whole)
ok_ref <- logical(0)
for (i in which(!is.na(K$be))) { S <- SUB[[paste(K$anchor[i], K$Init[i])]]
  Bs <- list(trips = B$trips[tk %in% S$tks], options = B$options[tk %in% S$tks], metro_only = B$metro_only[tk %in% S$tks],
             routes = B$routes[S$F$jr], routes_metro = B$routes_metro[S$F$jq], params = P)   # the routes of the target's pairs (route_at() works pair by pair)
  col <- c("Metro-only" = "mo_total", "Multimodal" = "mm_total", "Best mode" = "best_min")[[K$Mode[i]]]
  pr <- function(s) { X <- trip_time(Bs, s, CH = trip_choice(Bs, s, NULL, TOL, RANK == "on")); t <- rep(NA_real_, NT); t[X$trip] <- X[[col]]; t <- t[S$tr$trip] + park_t(K$Init[i]); car <- S$tr$road_km / s * 60 + park_c(K$Init[i])
    re <- !is.na(t) & !is.na(car); 100 * agg2(as.numeric(re & t < car), as.numeric(re), S$tr$og, S$C)$val }
  ok_ref <- c(ok_ref, pr(K$lo0[i]) >= 50 && pr(K$hi0[i]) < 50) }
stopifnot(all(ok_ref))
cat(sprintf("   checked with trip_time() itself: at the low end of each last bracket the share is at least 50%%, at the high end below 50%% (%d of %d). [%s]\n",
            sum(ok_ref), length(ok_ref), el()))
BE <- K[, .(anchor, Mode, Init, be, pct5, pct80, crossings_50_grid_2_5 = crossings)]
fwrite(BE, FN("breakeven_speeds", "csv"))

# ---------------- 6. the results (city-wide, by target) ----------------
LAB <- c(nearest_priv = "nearest private", nearest_pub = "nearest public", median_priv = "median private", median_pub = "median public",
         farthest_priv = "farthest private", farthest_pub = "farthest public", random_priv = "random private", random_pub = "random public")
K[, target := factor(LAB[anchor], levels = LAB)]
W <- dcast(K, target ~ Mode + Init, value.var = "be"); setnames(W, gsub("_car$", " by car", gsub("_walk$", " on foot", names(W))))
cat("\n   the break-even speed (km/h; blank: the share never falls below 50% from 5 to 80, or is below 50% already at 5):\n")
print(W[, lapply(.SD, function(x) if (is.numeric(x)) ifelse(is.na(x), "", sprintf("%.2f", x)) else as.character(x))], row.names = FALSE)
cat("   below 50% already at 5 km/h:", if (any(K$pct5 < 50, na.rm = TRUE)) paste(K[pct5 < 50, paste(target, Mode, Init)], collapse = "; ") else "none", "\n")
cat("   still at least 50% at 80 km/h:", if (any(K$pct80 >= 50, na.rm = TRUE)) paste(K[pct80 >= 50, paste(target, Mode, Init)], collapse = "; ") else "none", "\n")
cat(sprintf("   curves that cross 50%% more than once on the %s km/h grid:", "2.5"), if (any(K$crossings > 1, na.rm = TRUE)) paste(K[crossings > 1, sprintf("%s %s %s (%d)", target, Mode, Init, crossings)], collapse = "; ") else "none", "\n")
for (v in c(24.8, 37.8)) {
  e <- EV[speed == v & Mode != "Car"][, target := factor(LAB[anchor], levels = LAB)]
  cat(sprintf("\n   at %.1f km/h: the share faster than the car (%%), and the mean travel time (min; the car's in the last column):\n", v))
  w <- dcast(e, target ~ Mode + Init, value.var = "pct"); setnames(w, gsub("_car$", " by car", gsub("_walk$", " on foot", names(w))))
  print(w[, lapply(.SD, function(x) if (is.numeric(x)) sprintf("%.1f", x) else as.character(x))], row.names = FALSE)
  m <- dcast(e, target ~ Mode + Init, value.var = "mean_time"); setnames(m, gsub("_car$", " by car", gsub("_walk$", " on foot", names(m))))
  cm <- EV[speed == v & Mode == "Car"]; m[, car := cm$mean_time[match(names(LAB)[match(as.character(target), LAB)], cm$anchor)]]
  print(m[, lapply(.SD, function(x) if (is.numeric(x)) sprintf("%.1f", x) else as.character(x))], row.names = FALSE) }
cat(sprintf("\nWritten (outputs/sensitivity/rows): %s %s, %s %s, %s %s. Run time %s.\n",
            basename(FN("travel_time_curves", "rds")), md5_8(FN("travel_time_curves", "rds")), basename(FN("breakeven_speeds", "csv")), md5_8(FN("breakeven_speeds", "csv")),
            basename(FN("trips_at_24_8_and_37_8", "rds")), md5_8(FN("trips_at_24_8_and_37_8", "rds")), el()))
