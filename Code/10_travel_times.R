# 10_travel_times.R: the travel-time measures at every traffic speed and the break-even speeds.
#
# What it does: each trip's route is the one chosen at that traffic speed (trip_choice(), on the preference weights) and it is timed
#   WITHOUT the weights (trip_time(): leg 1, waits, rides, the walks inside, no minutes for a change, leg 3). The car: the drive on the
#   car network (decimetres; 0 within the same building) at the traffic speed, no parking time.
#   For each target (8: nearest, median, farthest and random, private and public), mode (metro-only, multimodal, best mode) and way to
#   the first stop (by car, "car"; on foot, "walk"), at each speed:
#     mean_time  the mean travel time (min): each home's mean over its trips in the comparison, then the mean over homes (the two-stage
#                mean; random targets: a home's 10 draws);
#     pct        the share faster than the car (%), the same two stages;  saved: the time saved by the trips faster than the car (hours,
#                as the figures), the same two stages over those trips;  n_reach: homes with a trip in the comparison;  n_win: homes
#                with one faster;
#     the car row (Mode "Car"): the two-stage mean drive time.
#   A trip is in the comparison when it has a transit trip of that kind and a drive. Each kind is compared with its own time: metro-only
#   with the metro-only minutes, multimodal with the multimodal minutes, and the best mode with the best mode's (the mode with the lower
#   weighted minutes, as Table 1's best mode, timed unweighted).
#   be: the break-even speed, where pct first falls below 50%: the bracket from the 2.5 km/h grid, then bisection to 1e-6 km/h.
# Speeds: every 0.25 km/h from 5 to 80 (the curves of Figures 2 to 4) plus 24.8 (the evening rush) and 37.8 km/h (the all-day average;
#   both from TomTom's 2024 hourly speeds for Riyadh city, TomTom Traffic Index, reference 20 of the article).
# Speed of the run: the choice and the minutes are rebuilt here (the fast copy below) with trip_choice()'s rules and arithmetic (the
#   weighted totals bit for bit) and trip_time()'s parts; the run stops unless they equal trip_time() for every trip, both ways, at the
#   33 main speeds (5 to 80 by 2.5, 24.8, 37.8) and at 10 speeds drawn at random: the same option, routes and best mode, the same
#   weighted totals, the unweighted minutes within 1e-9. Each break-even is checked with trip_time() itself on both ends of its last
#   bracket. The measures are recomputed a second way (data.table group means) at 3 speeds.
# Serves: main Figures 2 to 4 and Supplementary Appendix Figure 17 (through 12_travel_time_figures.R), the break-even speeds
#   (through 11_breakeven_speeds_in_text.R) and the travel times quoted in the text.
# Inputs: routes_s<n>.rds (the route search's speed routes), car_distances_s<n>.rds (the car distances; same building 0), from outputs/
#   or the data record's checkpoints/ (MD5-checked there).
# Outputs (outputs/): travel_time_curves_s<n>.rds and .csv (the measures at every speed), breakeven_speeds_s<n>.csv,
#   trips_at_24_8_and_37_8_s<n>.rds (trip_time()'s rows at 24.8 and 37.8 km/h, with the drive).
# Run: Rscript Code/10_travel_times.R 1     (the uniform sample; about 55 minutes and up to 4 GB of memory)

source("Code/paths.R")
suppressMessages(library(data.table)); options(warn = 1, width = 250)
ARGS <- commandArgs(TRUE); SAMPLE <- as.integer(ARGS[1]); stopifnot(SAMPLE %in% c(1L, 3L)); RESTRICTED <- SAMPLE == 3L
if (RESTRICTED) options(show.error.messages = FALSE, warning.expression = quote(cat("   (a warning was raised; its message is withheld for sample 3)\n")))   # sample 3 is restricted: no error or warning text, which could hold a value
F50 <- ckpt(sprintf("routes_s%d.rds", SAMPLE), if (SAMPLE == 1L) "566d0220")          # the speed routes (route search)
FAP <- ckpt(sprintf("car_distances_s%d.rds", SAMPLE), if (SAMPLE == 1L) "62866097")   # the car distances, same building 0
FN <- function(part) outp(sprintf(part, SAMPLE))   # the files written
source(file.path(ROOT, "Code", "lib", "trip_time.R"))   # trip_time(), with trip_choice(), route_minutes(), best_mode_c() and the bus ride rule
T00 <- Sys.time(); el <- function() sprintf("%.1f min", as.numeric(difftime(Sys.time(), T00, units = "mins")))
cat(sprintf("Travel times, run %s, sample %d. Inputs: %s %s; %s %s\n\n", format(Sys.time(), "%d %b %Y %H:%M"), SAMPLE, basename(F50), md5_8(F50), basename(FAP), md5_8(FAP)))

# ---------------- 1. the trips, the drives, the homes' groups ----------------
B <- readRDS(F50); P <- B$params; stopifnot(!is.null(P$RIDE_TIMING))   # routes made with the bus ride rule
stopifnot(all(B$trips$how %chin% c("by car", "on foot")), all(B$options$how %chin% c("by car", "on foot")), all(B$metro_only$how %chin% c("by car", "on foot")))
AN <- c("nearest_priv", "nearest_pub", "median_priv", "median_pub", "farthest_priv", "farthest_pub", "random_priv", "random_pub")
TR <- B$trips[how == "by car", .(trip, home, dest_type, k, clinic)][order(trip)]; stopifnot(identical(TR$trip, seq_len(nrow(TR))), all(TR$dest_type %chin% AN))
z <- B$trips[how == "on foot"][order(trip)]; stopifnot(identical(z$trip, TR$trip), identical(z$home, TR$home), identical(z$clinic, TR$clinic), identical(z$dest_type, TR$dest_type)); rm(z)
AP <- readRDS(FAP); hi <- match(TR$home, as.character(AP$homes$id)); ci <- match(TR$clinic, as.character(AP$clinics$id)); stopifnot(!anyNA(hi), !anyNA(ci))
TR[, road_km := AP$car_home_to_clinic[cbind(hi, ci)] / 10 / 1000]; rm(AP, hi, ci); invisible(gc())
TR[, anchor := dest_type]; TR[, og := as.integer(factor(paste(anchor, home, sep = "\r")))]
NT <- nrow(TR)
cat(sprintf("(1) TRIPS: %s (homes %s; 26 a home: 6 nearest, median and farthest, 10 random private and 10 random public); drive 0 (same building) %s; no drive %s.\n",
            format(NT, big.mark = ","), format(uniqueN(TR$home), big.mark = ","), sum(TR$road_km == 0, na.rm = TRUE), sum(is.na(TR$road_km))))
print(B$trips[, .N, keyby = .(how, status)])

# the two-stage aggregation (each home's mean, then the mean over homes)
mk_codes <- function(tr) {
  G <- max(tr$og); oa <- character(G); oa[tr$og] <- tr$anchor
  stopifnot(all(seq_len(G) %in% tr$og))
  ua <- sort(unique(oa)); list(G = G, oa = oa, ua = ua, oai = match(oa, ua))
}
agg2 <- function(numv, denv, og, C) {
  sn <- as.numeric(rowsum(numv, og, reorder = TRUE)); sd <- as.numeric(rowsum(denv, og, reorder = TRUE))
  mu <- ifelse(sd > 0, sn / sd, NA_real_); ok <- is.finite(mu)
  n2 <- as.numeric(rowsum(ifelse(ok, mu, 0), C$oai, reorder = TRUE)); d2 <- as.numeric(rowsum(as.numeric(ok), C$oai, reorder = TRUE))
  data.frame(anchor = C$ua, val = ifelse(d2 > 0, n2 / d2, NA_real_), n_orig = d2, stringsAsFactors = FALSE)
}
C0 <- mk_codes(TR)

# ---------------- 2. the fast choice and minutes (trip_choice()'s rules and arithmetic; trip_time()'s parts) ----------------
KEYS <- list(kR = paste(B$routes$skey, B$routes$ekey, sep = "|"), okR = paste(B$options$skey, B$options$ekey, sep = "|"),
             kM = paste(B$routes_metro$skey, B$routes_metro$ekey, sep = "|"), omK = paste(B$metro_only$skey, B$metro_only$ekey, sep = "|"))
WALK_U <- 60 / 4000   # walking at 4 km/h, 0.015 min a metre (trip_time()'s WALK_MIN_M)
parts_u <- function(R, P) list(w = R$wsum + P$BUS_STOP * R$dwell_bus_n + P$METRO_STOP * R$dwell_met_n + R$met_s / 60 + (R$walk + R$acc + R$ext) * WALK_U,
                               b = 0.06 * (R$std + R$sh), o = 0.06 * (R$bw + R$red))   # unweighted: fixed minutes; x 1/v; x 1/(40 + v/2) (b, o: only for routes made with the ride rule of the article as first published)
hl_of <- function(R) data.table(ri = rep.int(seq_len(nrow(R)), lengths(R$hops)), L = as.numeric(unlist(R$hops, use.names = FALSE)))   # as route_minutes()
sl_of <- function(R) data.table(ri = rep.int(seq_len(nrow(R)), lengths(R$segs)), seg = as.integer(unlist(R$segs, use.names = FALSE)))  #   builds them
mk_fast <- function(B, keep_tk = NULL) {   # keep_tk: only these trips and ways (a target's, for the bisection); the routes of their pairs only
  P <- B$params; WM <- P$WALK_MIN_PER_M; NEW <- !is.null(P$RIDE_TIMING)   # NEW: the bus ride rule (each route's hops and segments)
  io <- if (is.null(keep_tk)) seq_len(nrow(B$options)) else which(B$options$tk %in% keep_tk)
  im <- if (is.null(keep_tk)) seq_len(nrow(B$metro_only)) else which(B$metro_only$tk %in% keep_tk)
  O <- B$options[io]; MO <- B$metro_only[im]; TK <- B$trips[status == "trip"]; if (!is.null(keep_tk)) TK <- TK[tk %in% keep_tk]
  okR <- KEYS$okR[io]; omK <- KEYS$omK[im]
  jr <- if (is.null(keep_tk)) seq_len(nrow(B$routes)) else which(KEYS$kR %chin% okR); R <- B$routes[jr]; kR <- KEYS$kR[jr]
  jq <- if (is.null(keep_tk)) seq_len(nrow(B$routes_metro)) else which(KEYS$kM %chin% omK); RM <- B$routes_metro[jq]; kM <- KEYS$kM[jq]
  ukR <- unique(kR); ukM <- unique(kM)
  stopifnot(!anyNA(O$l1), !anyNA(O$l3), all(O$l1 %chin% c("metro", "bus")), all(O$l3 %chin% c("metro", "bus")), !anyNA(O$tk), !anyNA(O$ord), !anyNA(MO$tk), !anyDuplicated(MO$tk))
  stopifnot(all(O$ord %in% 1:4)); utk <- sort(unique(O$tk)); NTK <- length(utk); pos <- match(O$tk, utk) + (O$ord - 1L) * NTK   # slot = ord
  PL <- NULL
  if ("base" %in% names(O)) {   # the rapid-bus station platforms: one row per platform of an option (as platform_rows() reads them: each option's rows together, the base row first)
    g <- rleid(O$tk, O$ord); first <- !duplicated(g)
    stopifnot(identical(first, O$var == 1L), identical(first, O$base), !anyDuplicated(pos[first]), identical(pos, pos[first][g]))
    fi <- which(first); alt <- which(!first); PL <- list(g = g, fi = fi, gfi = g[fi], alt = alt, base_of = fi[g[alt]], var = O$var)
  } else stopifnot(!anyDuplicated(pos))
  F <- list(P = P, WM = WM, TIE = 0.001 / P$RATE, jr = jr, jq = jq, PL = PL, all_rows = seq_len(nrow(O)), NEW = NEW,
    HR = if (NEW) hl_of(R), SR = if (NEW) sl_of(R), HM = if (NEW) hl_of(RM), SM = if (NEW) sl_of(RM),   # the hops and segments, once
    R = R[, .(A, B, Bo, v_from, v_to, cand)], gR = match(kR, ukR), GR = length(ukR), oiR = match(okR, ukR), uR = parts_u(R, P),
    bsR = !is.na(R$rtf) & R$rtf == "Rapid Transit", beR = !is.na(R$rtl) & R$rtl == "Rapid Transit",
    RM = RM[, .(A, B, Bo, v_from, v_to, cand)], gM = match(kM, ukM), GM = length(ukM), oiM = match(omK, ukM), uM = parts_u(RM, P),
    io = io, tk = O$tk, ord = O$ord, isCar = O$how == "by car", c1 = 0.06 * O$L1, d1 = O$dropw * WM, l1w = O$L1 * WM, l3w = O$L3 * WM,
    l1met = O$l1 == "metro", l1bus = O$l1 == "bus", l3met = O$l3 == "metro", l3bus = O$l3 == "bus",
    u1foot = O$L1 * WALK_U, u1d = O$dropw * WALK_U, u3 = O$L3 * WALK_U,
    misCar = MO$how == "by car", mc1 = 0.06 * MO$L1, ml1w = MO$L1 * WM, ml3w = MO$L3 * WM, mu1foot = MO$L1 * WALK_U, mu3 = MO$L3 * WALK_U,
    TK = TK[, .(tk, trip, how)], maxtk = max(B$trips$tk), NTK = NTK, pos = pos)
  stopifnot(!anyNA(F$oiR), !anyNA(F$oiM))
  F$jm <- match(F$TK$tk, MO$tk); F }
route_at_fast <- function(Rt, g, G, v, P, H = NULL, S = NULL, tol = 1e-9) {   # route_at(): the least minutes at v, then the route whose range holds v, then cand
  if (is.null(P$RIDE_TIMING)) { m <- Rt$A + Rt$B / v + Rt$Bo / (P$OWN_K * P$OWN_TOP + (1 - P$OWN_K) * v); bu <- NULL   # route_minutes(), the ride rule of the article as first published
  } else { br <- bus_ride_min(H, S, nrow(Rt), v, P$RIDE_TIMING$SP, P$RIDE_TIMING$SC, P)   # the bus ride rule: route_minutes(), the same call
    m <- Rt$A + br$weighted; bu <- br$std + br$brt }                                      #   and arithmetic; bu: the bus rides' unweighted minutes (trip_time())
  inr <- !is.na(Rt$v_from) & Rt$v_from <= v + tol & Rt$v_to >= v - tol
  o <- order(g, is.na(m), round(m, 9), !inr, Rt$cand); first <- o[!duplicated(g[o])]
  stopifnot(length(first) == G, all(is.na(m[first]) | inr[first]))   # group j's route is first[j]; the least at v holds v in its range
  list(first = first, m = m, bu = bu) }
plat_fast <- function(PL, tot, TIE) {   # platform_rows(), the same rule: an option takes the platform row with the least total, unless
  t <- tot; t[is.na(t)] <- Inf; a <- PL$alt   # it is not lower than the base row's by more than TIE (then the base row); equal totals among the others: the lower var
  cand <- a[t[a] < t[PL$base_of] - TIE]; if (!length(cand)) return(PL$fi)
  oc <- cand[order(PL$g[cand], t[cand], PL$var[cand])]; win <- oc[!duplicated(PL$g[oc])]
  sort(c(PL$fi[!(PL$gfi %in% PL$g[win])], win)) }   # the rows kept, one per trip, way and option
pick_slots <- function(F, total, prio, kp, tol = 0.10) {   # pick() by slot: within 10% of the least, then priority, total, option order
  N <- F$NTK; ps <- F$pos[kp]; TOT <- matrix(NA_real_, N, 4L); TOT[ps] <- total[kp]; PR <- matrix(NA_real_, N, 4L); PR[ps] <- prio[kp]   # kp: the rows kept
  OPT <- matrix(NA_integer_, N, 4L); OPT[ps] <- kp; stopifnot(!anyDuplicated(ps))   # each trip-way's options in their order, the platform row kept
  lim <- pmin(TOT[, 1], TOT[, 2], TOT[, 3], TOT[, 4], na.rm = TRUE) * (1 + tol)
  best <- rep(NA_integer_, N); bp <- rep(NA_real_, N); bt <- rep(NA_real_, N)
  for (k in 1:4) { tt <- TOT[, k]; pk <- PR[, k]; kept <- !is.na(tt) & tt <= lim   # slots in option order: a full tie keeps the earlier option
    better <- kept & (is.na(best) | pk < bp | (pk == bp & tt < bt)); best[better] <- k; bp[better] <- pk[better]; bt[better] <- tt[better] }
  ok <- which(!is.na(best)); OPT[cbind(ok, best[ok])] }
best_mode_fast <- function(mo, mm, pr, TIE_TOL) {   # best_mode_c() without ifelse: the same result
  N <- length(mo); bm <- rep(NA_character_, N); bt <- rep(NA_real_, N)
  o1 <- is.na(mm) & !is.na(mo); bm[o1] <- "Metro-only"; bt[o1] <- mo[o1]; o2 <- !is.na(mm) & is.na(mo); bm[o2] <- "Multimodal"; bt[o2] <- mm[o2]
  o3 <- which(!is.na(mm) & !is.na(mo)); a <- mo[o3]; b <- mm[o3]; p <- pr[o3]; mn <- pmin(a, b); okmo <- a <= mn * 1.1; okmm <- b <= mn * 1.1
  win <- okmm & (!okmo | (p < 10) | (p == 10 & b < a - TIE_TOL))
  bm[o3[win]] <- "Multimodal"; bm[o3[!win]] <- "Metro-only"; bt[o3[win]] <- b[win]; bt[o3[!win]] <- a[!win]
  list(mode = bm, total = bt) }
at_speed <- function(F, v) {   # every trip and way at traffic speed v: the choice (weighted) and the minutes (unweighted)
  P <- F$P
  rf <- route_at_fast(F$R, F$gR, F$GR, v, P, F$HR, F$SR); ri <- rf$first[F$oiR]
  leg1 <- F$l1w; leg1[F$isCar] <- F$c1[F$isCar] / v + F$d1[F$isCar]
  tot <- leg1 + rf$m[ri] + F$l3w                                                     # trip_choice(): leg1 + mR[ri] + O$L3 * WM
  bs <- F$bsR[ri]; be <- F$beR[ri]; pr <- rep(999, length(tot)); bb <- F$l1bus & F$l3bus   # prio_of(), as assignments (the first that holds wins)
  pr[bb] <- 60; pr[bb & xor(bs, be)] <- 50; pr[bb & bs & be] <- 40
  pr[(F$l1bus & F$l3met & !bs) | (F$l1met & F$l3bus & !be)] <- 30; pr[(F$l1bus & F$l3met & bs) | (F$l1met & F$l3bus & be)] <- 20; pr[F$l1met & F$l3met] <- 10
  kp <- if (is.null(F$PL)) F$all_rows else plat_fast(F$PL, tot, F$TIE)                 # trip_choice(): platform_rows(), then pick() on the rows kept
  ch <- pick_slots(F, tot, pr, kp)
  cho <- integer(F$maxtk); cho[F$tk[ch]] <- ch; r <- cho[F$TK$tk]; r[r == 0L] <- NA_integer_
  rq <- route_at_fast(F$RM, F$gM, F$GM, v, P, F$HM, F$SM); mri <- rq$first[F$oiM]
  mleg <- F$ml1w; mleg[F$misCar] <- F$mc1[F$misCar] / v
  mo_tot <- mleg + rq$m[mri] + F$ml3w                                                # trip_choice(): ifelse(...) + mM[mri] + MO$L3 * WM
  jm <- F$jm; mm <- tot[r]; mo <- mo_tot[jm]; prio <- pr[r]
  bm <- best_mode_fast(mo, mm, prio, F$TIE)                                          # best_mode_c()
  rr <- ri[r]; u1 <- F$u1foot[r]; cr <- F$isCar[r] & !is.na(r); u1[cr] <- F$c1[r][cr] / v + F$u1d[r][cr]
  mq <- mri[jm]; m1 <- F$mu1foot[jm]; cm <- F$misCar[jm] & !is.na(jm); m1[cm] <- F$mc1[jm][cm] / v
  if (F$NEW) {   # the bus ride rule: the fixed minutes + the bus rides' unweighted minutes at v (trip_time()'s leg2_min(): bus_ride_min() std + brt)
    mm_t <- u1 + F$uR$w[rr] + rf$bu[rr] + F$u3[r]; mo_t <- m1 + F$uM$w[mq] + rq$bu[mq] + F$mu3[jm]
  } else { y <- 1 / (P$OWN_K * P$OWN_TOP + (1 - P$OWN_K) * v)   # the ride rule of the article as first published
    mm_t <- u1 + F$uR$w[rr] + F$uR$b[rr] / v + F$uR$o[rr] * y + F$u3[r]; mo_t <- m1 + F$uM$w[mq] + F$uM$b[mq] / v + F$uM$o[mq] * y + F$mu3[jm] }
  mm_t[is.na(mm)] <- NA_real_; mo_t[is.na(mo)] <- NA_real_
  best_t <- rep(NA_real_, length(mo_t)); i1 <- which(bm$mode == "Metro-only"); best_t[i1] <- mo_t[i1]; i2 <- which(bm$mode == "Multimodal"); best_t[i2] <- mm_t[i2]
  list(tk = F$TK$tk, trip = F$TK$trip, how = F$TK$how, orow = F$io[r], ri = F$jr[rr], mri = F$jq[mq], mm_w = mm, mo_w = mo, best = bm$mode, best_w = bm$total,
       mm_t = mm_t, mo_t = mo_t, best_t = best_t) }

# ---------------- 3. the fast copy against trip_time(), every trip, both ways ----------------
SPD <- seq(5, 80, 2.5); V_MAIN <- sort(c(SPD, 24.8, 37.8)); set.seed(20261210); V_RAND <- round(runif(10, 5, 80), 6)
F0 <- mk_fast(B)
cat(sprintf("\n(2) THE FAST COPY AGAINST trip_time(): every trip with a transit trip, both ways (%s), at %d speeds (%d main, %d drawn at random)\n",
            format(nrow(F0$TK), big.mark = ","), length(V_MAIN) + length(V_RAND), length(V_MAIN), length(V_RAND)))
KEEP <- list(); CK <- list()
for (v in c(V_MAIN, V_RAND)) {
  t1 <- Sys.time(); TT <- trip_time(B, v); t2 <- Sys.time(); X <- at_speed(F0, v); t3 <- Sys.time()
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
if (!is.null(F0$PL)) { x <- KEEP[["37.8"]]; oth <- !is.na(x$orow) & !B$options$base[ifelse(is.na(x$orow), 1L, x$orow)]   # the platforms: a count
  cat(sprintf("   the platforms at 37.8 km/h: trips whose chosen option starts or ends at another platform than the nearest one %s (by car %s, on foot %s); option rows %s, of them other platforms %s.\n",
              format(sum(oth), big.mark = ","), format(sum(oth & x$how == "by car"), big.mark = ","), format(sum(oth & x$how == "on foot"), big.mark = ","),
              format(nrow(B$options), big.mark = ","), format(sum(!B$options$base), big.mark = ","))); rm(x, oth) }
TRIPS2 <- rbindlist(lapply(names(KEEP), function(s) { x <- copy(KEEP[[s]]); x[, drive_min := TR$road_km[trip] / v * 60]; x }))   # v: trip_time()'s column (the speed)
saveRDS(TRIPS2, FN("trips_at_24_8_and_37_8_s%d.rds")); rm(KEEP, TRIPS2, TT, X); invisible(gc())
cat(sprintf("   the trips at 24.8 and 37.8 km/h saved (trip_time()'s rows and the drive). [%s]\n", el()))

# ---------------- 4. the measures at every speed (with the best mode) ----------------
MODES <- c("Metro-only" = "mo_t", "Multimodal" = "mm_t", "Best mode" = "best_t"); INITS <- c(car = "by car", walk = "on foot")
times_of <- function(X, col, how, NT) { i <- which(X$how == how); t <- rep(NA_real_, NT); t[X$trip[i]] <- X[[col]][i]; t }
eval_one <- function(t, car, og, C, md, ini, v) {   # one kind and way at a time (the plain form, against which measures_at() is checked)
  re <- !is.na(t) & !is.na(car); win <- re & t < car
  mt <- agg2(ifelse(re, t, 0), as.numeric(re), og, C); pc <- agg2(as.numeric(win), as.numeric(re), og, C); sv <- agg2(ifelse(win, car - t, 0), as.numeric(win), og, C)
  d <- data.frame(anchor = mt$anchor, Mode = md, Init = ini, speed = v, mean_time = mt$val, n_reach = mt$n_orig, stringsAsFactors = FALSE)
  d$pct <- 100 * pc$val[match(d$anchor, pc$anchor)]; d$saved <- sv$val[match(d$anchor, sv$anchor)] / 60
  d$n_win <- sv$n_orig[match(d$anchor, sv$anchor)]; d$n_win[is.na(d$n_win)] <- 0
  d[, c("anchor", "Mode", "Init", "speed", "mean_time", "pct", "saved", "n_reach", "n_win")] }
measures_at <- function(X, v) {   # eval_one() for the 6 kinds and ways at once: agg2's two rowsum stages on one matrix each (the same sums, column by column)
  car <- TR$road_km / v * 60; cols <- vector("list", 24L); k <- 0L; tg <- list()
  for (md in names(MODES)) for (ini in names(INITS)) { t <- times_of(X, MODES[[md]], INITS[[ini]], NT); re <- !is.na(t) & !is.na(car); win <- re & t < car
    cols[[k + 1L]] <- ifelse(re, t, 0); cols[[k + 2L]] <- as.numeric(re); cols[[k + 3L]] <- as.numeric(win); cols[[k + 4L]] <- ifelse(win, car - t, 0); k <- k + 4L
    tg[[length(tg) + 1L]] <- c(md, ini) }
  S <- rowsum(do.call(cbind, cols), TR$og, reorder = TRUE); MU <- matrix(0, nrow(S), 18L); OK <- matrix(0, nrow(S), 18L)
  for (c in 1:6) { b <- 4L * (c - 1L)
    mus <- list(ifelse(S[, b + 2L] > 0, S[, b + 1L] / S[, b + 2L], NA_real_), ifelse(S[, b + 2L] > 0, S[, b + 3L] / S[, b + 2L], NA_real_),
                ifelse(S[, b + 3L] > 0, S[, b + 4L] / S[, b + 3L], NA_real_))   # mean time; share faster; time saved
    for (q in 1:3) { ok <- is.finite(mus[[q]]); MU[, 3L * (c - 1L) + q] <- ifelse(ok, mus[[q]], 0); OK[, 3L * (c - 1L) + q] <- as.numeric(ok) } }
  N2 <- rowsum(MU, C0$oai, reorder = TRUE); D2 <- rowsum(OK, C0$oai, reorder = TRUE); VAL <- ifelse(D2 > 0, N2 / D2, NA_real_)
  out <- list(data.frame(anchor = roadm$anchor, Mode = "Car", Init = "car", speed = v, mean_time = roadm$val / v * 60, pct = NA_real_, saved = NA_real_,
                         n_reach = roadm$n_orig, n_win = NA_real_, stringsAsFactors = FALSE))
  for (c in 1:6) { i <- 3L * (c - 1L)
    out[[c + 1L]] <- data.frame(anchor = C0$ua, Mode = tg[[c]][1], Init = tg[[c]][2], speed = v, mean_time = unname(VAL[, i + 1L]), pct = 100 * unname(VAL[, i + 2L]),
                                saved = unname(VAL[, i + 3L]) / 60, n_reach = unname(D2[, i + 1L]), n_win = unname(D2[, i + 3L]), stringsAsFactors = FALSE) }
  rbindlist(out) }
V_GRID <- sort(unique(c(seq(5, 80, 0.25), 24.8, 37.8)))
roadm <- agg2(TR$road_km, rep(1, NT), TR$og, C0); EV <- vector("list", length(V_GRID)); XS <- list(); SAME1 <- logical(0)
for (j in seq_along(V_GRID)) { v <- V_GRID[j]; X <- at_speed(F0, v); EV[[j]] <- measures_at(X, v)
  if (v %in% c(5, 24.8, 37.8, 80)) {   # the batched measures against eval_one() (one kind at a time): identical
    car <- TR$road_km / v * 60; out <- list(EV[[j]][Mode == "Car"])
    for (md in names(MODES)) for (ini in names(INITS)) out[[length(out) + 1]] <- eval_one(times_of(X, MODES[[md]], INITS[[ini]], NT), car, TR$og, C0, md, ini, v)
    SAME1 <- c(SAME1, isTRUE(all.equal(as.data.frame(rbindlist(out)), as.data.frame(EV[[j]]), tolerance = 0))) }
  if (v %in% c(12.5, 24.8, 37.8)) XS[[sprintf("%.1f", v)]] <- X
  if (j %% 50 == 0) cat(sprintf("   %d of %d speeds [%s]\n", j, length(V_GRID), el())) }
stopifnot(length(SAME1) == 4L, all(SAME1))
EV <- rbindlist(EV); saveRDS(EV, FN("travel_time_curves_s%d.rds")); fwrite(EV, FN("travel_time_curves_s%d.csv"))
cat(sprintf("\n(3) THE MEASURES at %d speeds (every 0.25 km/h from 5 to 80, 24.8, 37.8): %s rows written. [%s]\n", length(V_GRID), format(nrow(EV), big.mark = ","), el()))
cat("   the measures summed all kinds at once equal the same step taken one kind at a time (at 5, 24.8, 37.8 and 80 km/h): identical.\n")

# the measures a second way (data.table group means, not agg2), at 12.5, 24.8 and 37.8 km/h
D2 <- list(); smax <- function(x) if (all(is.na(x))) 0 else max(x, na.rm = TRUE)
for (s in names(XS)) { v <- as.numeric(s); X <- XS[[s]]
  for (md in names(MODES)) for (ini in names(INITS)) {
    d <- data.table(anchor = TR$anchor, home = TR$home, t = times_of(X, MODES[[md]], INITS[[ini]], NT), car = TR$road_km / v * 60)[!is.na(t) & !is.na(car)]
    h <- d[, .(mt = mean(t), pc = mean(t < car), sv = if (any(t < car)) mean((car - t)[t < car]) else NA_real_), by = .(anchor, home)]
    a <- h[, .(mean_time = mean(mt), pct = 100 * mean(pc), saved = mean(sv, na.rm = TRUE) / 60, n_reach = .N, n_win = sum(!is.na(sv))), by = anchor]
    e <- EV[Mode == md & Init == ini & speed == v][match(a$anchor, anchor)]
    D2[[length(D2) + 1]] <- data.table(v = v, Mode = md, Init = ini, d_mean = max(abs(a$mean_time - e$mean_time)), d_pct = max(abs(a$pct - e$pct)),
                                       d_saved = smax(abs(a$saved - e$saved)), d_n = max(abs(a$n_reach - e$n_reach), abs(a$n_win - e$n_win))) } }
D2 <- rbindlist(D2); stopifnot(all(D2$d_mean < 1e-9), all(D2$d_pct < 1e-9), all(D2$d_saved < 1e-9), all(D2$d_n == 0))
cat(sprintf("   the same measures recomputed a second way at 12.5, 24.8 and 37.8 km/h: equal (largest gaps: mean %.1e min, share %.1e points, saved %.1e h; counts equal).\n",
            max(D2$d_mean), max(D2$d_pct), max(D2$d_saved)))
rm(XS); invisible(gc())

# ---------------- 5. the break-even speeds (the 2.5 km/h bracket, then bisection to 1e-6 km/h) ----------------
K <- unique(EV[Mode != "Car", .(anchor, Mode, Init)]); K[, `:=`(be = NA_real_, lo0 = NA_real_, hi0 = NA_real_, pct5 = NA_real_, pct80 = NA_real_, crossings = NA_integer_)]
SUB <- list()
for (i in seq_len(nrow(K))) {
  z <- EV[anchor == K$anchor[i] & Mode == K$Mode[i] & Init == K$Init[i]][order(speed)]
  set(K, i, "pct5", z$pct[z$speed == 5]); set(K, i, "pct80", z$pct[z$speed == 80])
  zf <- z[speed %in% seq(5, 80, 0.25)]; set(K, i, "crossings", as.integer(sum(diff(zf$pct >= 50) != 0, na.rm = TRUE)))   # times the fine curve crosses 50%
  zs <- z[speed %in% SPD]; j <- which(zs$pct < 50)[1]; if (is.na(j) || j == 1) next
  key <- paste(K$anchor[i], K$Init[i])
  if (is.null(SUB[[key]])) { tr <- TR[anchor == K$anchor[i]]; tr <- copy(tr); tr[, og := as.integer(factor(home))]
    tks <- B$trips[trip %in% tr$trip & how == INITS[[K$Init[i]]] & status == "trip", tk]
    SUB[[key]] <- list(tr = tr, C = mk_codes(tr), F = mk_fast(B, keep_tk = tks), tks = tks) }
  S <- SUB[[key]]; col <- MODES[[K$Mode[i]]]; how <- INITS[[K$Init[i]]]
  pf <- function(s) { X <- at_speed(S$F, s); t <- rep(NA_real_, NT); t[X$trip] <- X[[col]]; t <- t[S$tr$trip]; car <- S$tr$road_km / s * 60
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
  pr <- function(s) { X <- trip_time(Bs, s); t <- rep(NA_real_, NT); t[X$trip] <- X[[col]]; t <- t[S$tr$trip]; car <- S$tr$road_km / s * 60
    re <- !is.na(t) & !is.na(car); 100 * agg2(as.numeric(re & t < car), as.numeric(re), S$tr$og, S$C)$val }
  ok_ref <- c(ok_ref, pr(K$lo0[i]) >= 50 && pr(K$hi0[i]) < 50) }
stopifnot(all(ok_ref))
cat(sprintf("   checked with trip_time() itself: at the low end of each last bracket the share is at least 50%%, at the high end below 50%% (%d of %d). [%s]\n",
            sum(ok_ref), length(ok_ref), el()))
fwrite(K[, .(anchor, Mode, Init, be, pct5, pct80, crossings_50_fine_grid = crossings)], FN("breakeven_speeds_s%d.csv"))

# ---------------- 6. the results (city-wide, by target) ----------------
LAB <- c(nearest_priv = "nearest private", nearest_pub = "nearest public", median_priv = "median private", median_pub = "median public",
         farthest_priv = "farthest private", farthest_pub = "farthest public", random_priv = "random private", random_pub = "random public")
K[, target := factor(LAB[anchor], levels = LAB)]
W <- dcast(K, target ~ Mode + Init, value.var = "be"); setnames(W, gsub("_car$", " by car", gsub("_walk$", " on foot", names(W))))
cat("\n   the break-even speed (km/h; blank: the share never falls below 50% from 5 to 80, or is below 50% already at 5):\n")
print(W[, lapply(.SD, function(x) if (is.numeric(x)) ifelse(is.na(x), "", sprintf("%.2f", x)) else as.character(x))], row.names = FALSE)
cat("   below 50% already at 5 km/h:", if (any(K$pct5 < 50, na.rm = TRUE)) paste(K[pct5 < 50, paste(target, Mode, Init)], collapse = "; ") else "none", "\n")
cat("   still at least 50% at 80 km/h:", if (any(K$pct80 >= 50, na.rm = TRUE)) paste(K[pct80 >= 50, paste(target, Mode, Init)], collapse = "; ") else "none", "\n")
cat("   curves that cross 50% more than once on the 0.25 km/h grid:", if (any(K$crossings > 1, na.rm = TRUE)) paste(K[crossings > 1, sprintf("%s %s %s (%d)", target, Mode, Init, crossings)], collapse = "; ") else "none", "\n")
for (v in c(24.8, 37.8)) {
  e <- EV[speed == v & Mode != "Car"][, target := factor(LAB[anchor], levels = LAB)]
  cat(sprintf("\n   at %.1f km/h: the share faster than the car (%%), and the mean travel time (min; the car's in the last column):\n", v))
  w <- dcast(e, target ~ Mode + Init, value.var = "pct"); setnames(w, gsub("_car$", " by car", gsub("_walk$", " on foot", names(w))))
  print(w[, lapply(.SD, function(x) if (is.numeric(x)) sprintf("%.1f", x) else as.character(x))], row.names = FALSE)
  m <- dcast(e, target ~ Mode + Init, value.var = "mean_time"); setnames(m, gsub("_car$", " by car", gsub("_walk$", " on foot", names(m))))
  cm <- EV[speed == v & Mode == "Car"]; m[, car := cm$mean_time[match(names(LAB)[match(as.character(target), LAB)], cm$anchor)]]
  print(m[, lapply(.SD, function(x) if (is.numeric(x)) sprintf("%.1f", x) else as.character(x))], row.names = FALSE) }
cat(sprintf("\nWritten (%s): %s and .csv %s, %s %s, %s %s. Run time %s.\n", OUTR,
            basename(FN("travel_time_curves_s%d.rds")), md5_8(FN("travel_time_curves_s%d.rds")), basename(FN("breakeven_speeds_s%d.csv")), md5_8(FN("breakeven_speeds_s%d.csv")),
            basename(FN("trips_at_24_8_and_37_8_s%d.rds")), md5_8(FN("trips_at_24_8_and_37_8_s%d.rds")), el()))
