# sensitivity_rows.R: the shared part of the sensitivity rows and the hour-of-the-week step (sourced, never run alone).
#   For one route search (the main analysis's or a sensitivity row's) and one set of settings, it reads the trips, the drives and the
#   homes' groups, and defines the fast copy of the whole-trip choice and the trip minutes: the same rules and arithmetic as
#   Code/lib/trip_choice.R and Code/lib/trip_time.R, written to time every trip at one traffic speed in a few seconds. Each script that
#   uses it checks the fast copy against trip_time() itself before it relies on it.
#   The scripts that source it: Code/sensitivity/01_row_travel_times.R, 02_together_grids.R, 04_together_bisect.R, 05_restrictions.R and
#   Code/hour_of_week/01_hour_of_week.R. Sourced after Code/paths.R, in the global environment.
# The options, read from the calling script's own arguments (every default is the main analysis's value):
#   <sample> (first argument)            the sample (1: the uniform sample)
#   --routes <label>                     the route search (the label table below; default main, the main analysis's routes)
#   --tag <name>                         the name in the outputs' file names (default: the routes' label)
#   --walk-kmh 4                         the walking speed of the trip minutes (km/h)
#   --park-station 0                     minutes to park at the station, on every transit trip started by car
#   --park-clinic-car 0                  minutes to park at the clinic, added to the drive when it is compared with transit started by car
#   --park-clinic-walk 0                 the same, when the drive is compared with transit started on foot
#   --tol 0.10                           the pick's margin (an option within 10% of the least total can be picked by its priority)
#   --rank on                            the priority ranking of the route types in the pick (off: every priority 0)
#   --car-distances <name>               the drives (default car_distances_s<n>.rds; the shortest-car row:
#                                        sensitivity/car_distances_shortest_s<n>.rds), read from outputs/ or the data record's checkpoints
suppressMessages(library(data.table)); options(warn = 1, width = 250)

# ---------------- the label table: each route search of the sensitivity analysis ----------------
# A row with its own route search has a label; its routes file is outputs/sensitivity/routes_<label>_s<n>.rds (or the copy in the data
# record's checkpoints/sensitivity/); the main analysis's routes are routes_s<n>.rds. Each route search changes some of the main rule's
# values (the route search's params, written into its file); every run checks that the file it reads holds exactly the row's values.
#   nowt: every preference weight 1; wbest, wworst: the waits of each line's best or worst hour of the week; missed3: three departures
#   missed on the metro and the rapid bus (the wait plus three gaps); stop0.25, stop1: 0.25 or 1 minute at each stop and station a ride
#   passes; redv: cars in the rapid buses' red lanes (the red-lane pieces at the traffic speed); walk6, walk18: the walking weight 6 or 18
#   (half or 1.5 times 12); chg2, chg10: 2 or 10 minutes a change; carshort: the main rule on the shortest drives (every road weight 1);
#   T<walk>-<change> and C<walk>-<change> ('n': no preference weights): the all-together row's ends, transit's best case (best-hour waits,
#   0.25 min at a stop) and the car's best case (worst-hour waits with three missed, 1 min at a stop, cars in the red lanes).
MAIN_RULE <- list(BUS_STOP = 0.5, METRO_STOP = 0.5, W_MET = 0.9, W_STD = 1.1, W_OWN = 1, W_SH = 1.1, WALK_W = 12, CHANGE_MIN = 5,
                  WAITS = "wait_week", RED_AT_V = FALSE)
ROUTE_SEARCHES <- local({
  R <- list(main = list(), nowt = list(W_MET = 1, W_STD = 1, W_OWN = 1, W_SH = 1), wbest = list(WAITS = "wait_best"),
            wworst = list(WAITS = "wait_worst"), missed3 = list(WAITS = "wait_missed3"), stop0.25 = list(BUS_STOP = 0.25, METRO_STOP = 0.25),
            stop1 = list(BUS_STOP = 1, METRO_STOP = 1), redv = list(RED_AT_V = TRUE), walk6 = list(WALK_W = 6), walk18 = list(WALK_W = 18),
            chg2 = list(CHANGE_MIN = 2), chg10 = list(CHANGE_MIN = 10), carshort = list())
  for (e in c("T", "C")) for (n in c(FALSE, TRUE)) for (w in c(6, 18)) for (cg in c(2, 10))
    R[[sprintf("%s%d-%d%s", e, w, cg, if (n) "n" else "")]] <- c(
      if (e == "T") list(WAITS = "wait_best", BUS_STOP = 0.25, METRO_STOP = 0.25) else list(WAITS = "wait_worst_missed3", BUS_STOP = 1, METRO_STOP = 1, RED_AT_V = TRUE),
      list(WALK_W = w, CHANGE_MIN = cg), if (n) list(W_MET = 1, W_STD = 1, W_OWN = 1, W_SH = 1))
  R })
rule_is <- function(P, label) {   # the routes file holds this row's route search: the rule's values as the table says
  x <- modifyList(MAIN_RULE, ROUTE_SEARCHES[[label]])
  all(vapply(names(x), function(k) identical(P[[k]], x[[k]]), NA)) && (if (label == "carshort") identical(P$CAR$set, "shortest") else is.null(P$CAR)) }
source(file.path(ROOT, "Code", "lib", "sensitivity_checkpoints.R"))   # ckpt(): outputs/ first, then the deposited copy (MD5 checked)
routes_file <- function(label, sample) ckpt(if (label == "main") sprintf("routes_s%d.rds", sample) else sprintf("sensitivity/routes_%s_s%d.rds", label, sample))

# ---------------- the options ----------------
ARGS <- commandArgs(TRUE); SAMPLE <- as.integer(ARGS[1]); stopifnot(!is.na(SAMPLE))
arg <- function(k, d) if (k %in% ARGS) ARGS[which(ARGS == k) + 1L] else d
ROWF <- arg("--routes", "main"); TAG <- arg("--tag", ROWF); stopifnot(ROWF %in% names(ROUTE_SEARCHES))   # the row's route search and the outputs' tag
WALK_KMH <- as.numeric(arg("--walk-kmh", "4")); PARK_ST <- as.numeric(arg("--park-station", "0"))   # walking speed; parking (min)
PARK_CC <- as.numeric(arg("--park-clinic-car", "0")); PARK_CW <- as.numeric(arg("--park-clinic-walk", "0"))
TOL <- as.numeric(arg("--tol", "0.10")); RANK <- arg("--rank", "on"); stopifnot(RANK %in% c("on", "off"))   # trip_choice(tol, rank)
FAPX <- arg("--car-distances", "")
stopifnot(is.finite(WALK_KMH), WALK_KMH > 0, is.finite(PARK_ST), is.finite(PARK_CC), is.finite(PARK_CW), is.finite(TOL), TOL >= 0)
F50 <- routes_file(ROWF, SAMPLE)
FAP <- ckpt(if (nzchar(FAPX)) FAPX else sprintf("car_distances_s%d.rds", SAMPLE))
source(file.path(ROOT, "Code", "lib", "trip_time.R"))   # trip_choice(), route_minutes(), best_mode_c(), trip_time() and the bus ride rule
WALK_MIN_M <- 60 / (WALK_KMH * 1000)   # trip_time()'s walking minutes a metre, read when it is called: the row's walking speed (4 km/h: 60 / 4000)
ANY_RANGE <- FALSE   # FALSE: route_at_fast() checks that the least route at v was found at v (the hour-of-the-week step relaxes it)
T00 <- Sys.time(); el <- function() sprintf("%.1f min", as.numeric(difftime(Sys.time(), T00, units = "mins")))
cat(sprintf("Sample %d; routes %s (%s, MD5 %s); drives %s (MD5 %s).\n", SAMPLE, ROWF, basename(F50), md5_8(F50), basename(FAP), md5_8(FAP)))
cat(sprintf("Settings: routes %s, tag %s; walking %s km/h; parking: at the station %s min (transit started by car), at the clinic %s min (the drive, against transit started by car) and %s min (against transit started on foot); pick margin %s; mode ranking %s.\n\n",
            ROWF, TAG, format(WALK_KMH), format(PARK_ST), format(PARK_CC), format(PARK_CW), format(TOL), RANK))

# ---------------- 1. the trips, the drives, the homes' groups ----------------
B <- readRDS(F50); P <- B$params; stopifnot(rule_is(P, ROWF), !is.null(P$RIDE_TIMING))   # the row's rule, with the bus ride rule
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

# the two-stage aggregation of the article's analysis: each home's mean over its trips of a comparison, then the mean over the homes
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
WALK_U <- 60 / (WALK_KMH * 1000)   # walking at the row's speed (4 km/h: 60 / 4000)
park_t <- function(ini) if (ini == "car") PARK_ST else 0        # parking at the station, on every transit trip started by car
park_c <- function(ini) if (ini == "car") PARK_CC else PARK_CW  # parking at the clinic, on the drive (against transit by car; on foot)
parts_u <- function(R, P) list(w = R$wsum + P$BUS_STOP * R$dwell_bus_n + P$METRO_STOP * R$dwell_met_n + R$met_s / 60 + (R$walk + R$acc + R$ext) * WALK_U,
                               b = 0.06 * (R$std + R$sh), o = 0.06 * (R$bw + R$red))   # unweighted: fixed minutes; x 1/v; x 1/(40 + v/2) (b, o: the published rule only)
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
  if ("base" %in% names(O)) {   # the platforms: one row per platform of an option (as platform_rows() asks: each option's rows together, the base row first)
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
  if (is.null(P$RIDE_TIMING)) { m <- Rt$A + Rt$B / v + Rt$Bo / (P$OWN_K * P$OWN_TOP + (1 - P$OWN_K) * v); bu <- NULL   # route_minutes(), the same arithmetic
  } else { br <- bus_ride_min(H, S, nrow(Rt), v, P$RIDE_TIMING$SP, P$RIDE_TIMING$SC, P)   # the bus ride rule: route_minutes(), the same call
    m <- Rt$A + br$weighted; bu <- br$std + br$brt }                                      #   and arithmetic; bu: the bus rides' unweighted minutes (trip_time())
  inr <- !is.na(Rt$v_from) & Rt$v_from <= v + tol & Rt$v_to >= v - tol
  o <- order(g, is.na(m), round(m, 9), !inr, Rt$cand); first <- o[!duplicated(g[o])]
  stopifnot(length(first) == G, ANY_RANGE || all(is.na(m[first]) | inr[first]))   # group j's route is first[j]; the least at v holds v in its range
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
  kp <- if (is.null(F$PL)) F$all_rows else plat_fast(F$PL, tot, F$TIE)                 # platform_rows(), then pick() on the rows kept
  ch <- pick_slots(F, tot, if (RANK == "on") pr else rep(0, length(pr)), kp, tol = TOL)   # trip_choice(tol, rank): rank off, every priority 0 in the pick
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
  } else { y <- 1 / (P$OWN_K * P$OWN_TOP + (1 - P$OWN_K) * v)   # the published rule
    mm_t <- u1 + F$uR$w[rr] + F$uR$b[rr] / v + F$uR$o[rr] * y + F$u3[r]; mo_t <- m1 + F$uM$w[mq] + F$uM$b[mq] / v + F$uM$o[mq] * y + F$mu3[jm] }
  mm_t[is.na(mm)] <- NA_real_; mo_t[is.na(mo)] <- NA_real_
  best_t <- rep(NA_real_, length(mo_t)); i1 <- which(bm$mode == "Metro-only"); best_t[i1] <- mo_t[i1]; i2 <- which(bm$mode == "Multimodal"); best_t[i2] <- mm_t[i2]
  list(tk = F$TK$tk, trip = F$TK$trip, how = F$TK$how, orow = F$io[r], ri = F$jr[rr], mri = F$jq[mq], mm_w = mm, mo_w = mo, best = bm$mode, best_w = bm$total,
       mm_t = mm_t, mo_t = mo_t, best_t = best_t) }
