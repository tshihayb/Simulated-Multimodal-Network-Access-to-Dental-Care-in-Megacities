# 02_together_grids.R: the "all together" row of the break-even sensitivity analysis (Supplementary Appendix Figure 21), step 1 of 3:
#   the grids of one route search.
# The all-together row's ends are the lowest and the highest break-even speed over 96 combinations: 16 route searches (transit's best
#   case T and the car's best case C, each with the walking weight 6 or 18, the change penalty 2 or 10 min, and the preference weights on
#   or off; see the label table in Code/lib/sensitivity_rows.R) x the pick's margin 5, 10 or 30% x the priority ranking on or off (the 6
#   "re-picks"). The walking speed and the parking minutes go with the end: transit's best case walks at 6 km/h and parks 15 min at the
#   clinic, the car's best case walks at 2 km/h and parks 15 min at the station (the options below).
# For one route search, the measures at the 33 speeds of the 2.5 km/h grid with 24.8 and 37.8 km/h, for each re-pick, exactly as
#   01_row_travel_times.R computes them, with two changes that keep every value: the routes and the totals at a speed, which no re-pick
#   changes, are worked out once a speed (at_routes()) and shared by the six re-picks (at_speed() takes them and the re-pick as arguments);
#   and in measures_at() the ifelse() calls become plain assignments with the same values.
# Checks (the run stops unless each holds): each re-pick against trip_time() itself at 24.8 km/h (every trip, both ways: the same option,
#   routes and best mode, the same weighted totals, the unweighted minutes within 1e-9); the measures summed all kinds at once against the
#   step taken one kind at a time at 24.8 km/h, for each re-pick. Run on the main routes (--routes main), the re-picks t10on, t05on, t30on
#   and t10off must give exactly the rows main, tol05, tol30 and rankoff of 01_row_travel_times.R (check_together_grids.R).
# No break-evens here: a combination's break-even lies inside its bracket (the 2.5 km/h step where its share first falls below 50%), so
#   the row's ends can only come from the combinations with the lowest or highest bracket (03_together_ends.R pick); those alone are
#   bisected (04_together_bisect.R).
# Writes (outputs/sensitivity/together/): travel_time_curves_<tag>_<re-pick>_s<n>.rds and .csv, and brackets_<tag>_s<n>.csv (each curve's
#   bracket for each re-pick).
# Usage, from the repository's top folder:
#   Rscript Code/sensitivity/02_together_grids.R 1 --routes T6-2 --walk-kmh 6 --park-clinic-car 15 --park-clinic-walk 15
#   Rscript Code/sensitivity/02_together_grids.R 1 --routes C6-2 --walk-kmh 2 --park-station 15
#   Rscript Code/sensitivity/02_together_grids.R 1 --routes main          (the check run on the main routes)
#   [--repicks t05on,t10on,t30on,t05off,t10off,t30off]   (the default: all six)
# About 6 to 8 minutes a route search.
source("Code/paths.R")
cat("Break-even sensitivity analysis, all together: the grids of one route search.\n")
source(file.path(ROOT, "Code", "lib", "sensitivity_rows.R"))   # the options, the trips, the drives, the homes' groups and the fast copy
RPA <- strsplit(arg("--repicks", "t05on,t10on,t30on,t05off,t10off,t30off"), ",", fixed = TRUE)[[1]]
stopifnot(length(RPA) >= 1L, !anyDuplicated(RPA), all(grepl("^t(05|10|30)(on|off)$", RPA)))
RPS <- setNames(lapply(RPA, function(q) list(tol = as.numeric(paste0("0.", substr(q, 2, 3))), rank = sub("^t[0-9]{2}", "", q))), RPA)   # "0.05", as --tol 0.05 is read

# the routes and totals at v, shared by the re-picks: at_speed()'s lines that the re-pick does not change, unchanged and in the same order
at_routes <- function(F, v) {
  P <- F$P
  rf <- route_at_fast(F$R, F$gR, F$GR, v, P, F$HR, F$SR); ri <- rf$first[F$oiR]
  leg1 <- F$l1w; leg1[F$isCar] <- F$c1[F$isCar] / v + F$d1[F$isCar]
  tot <- leg1 + rf$m[ri] + F$l3w                                                     # trip_choice(): leg1 + mR[ri] + O$L3 * WM
  bs <- F$bsR[ri]; be <- F$beR[ri]; pr <- rep(999, length(tot)); bb <- F$l1bus & F$l3bus   # prio_of(), as assignments (the first that holds wins)
  pr[bb] <- 60; pr[bb & xor(bs, be)] <- 50; pr[bb & bs & be] <- 40
  pr[(F$l1bus & F$l3met & !bs) | (F$l1met & F$l3bus & !be)] <- 30; pr[(F$l1bus & F$l3met & bs) | (F$l1met & F$l3bus & be)] <- 20; pr[F$l1met & F$l3met] <- 10
  kp <- if (is.null(F$PL)) F$all_rows else plat_fast(F$PL, tot, F$TIE)                 # platform_rows(), then pick() on the rows kept
  rq <- route_at_fast(F$RM, F$gM, F$GM, v, P, F$HM, F$SM); mri <- rq$first[F$oiM]
  mleg <- F$ml1w; mleg[F$misCar] <- F$mc1[F$misCar] / v
  mo_tot <- mleg + rq$m[mri] + F$ml3w                                                # trip_choice(): ifelse(...) + mM[mri] + MO$L3 * WM
  list(rf = rf, ri = ri, tot = tot, pr = pr, kp = kp, rq = rq, mri = mri, mo_tot = mo_tot) }
# at_speed() of Code/lib/sensitivity_rows.R with the shared part (at_routes()) and the re-pick (margin, ranking) as arguments
at_speed <- function(F, v, RQ = at_routes(F, v), tol = TOL, rank = RANK) {
  P <- F$P
  rf <- RQ$rf; ri <- RQ$ri; tot <- RQ$tot; pr <- RQ$pr; kp <- RQ$kp; rq <- RQ$rq; mri <- RQ$mri; mo_tot <- RQ$mo_tot
  ch <- pick_slots(F, tot, if (rank == "on") pr else rep(0, length(pr)), kp, tol = tol)   # trip_choice(tol, rank): rank off, every priority 0 in the pick
  cho <- integer(F$maxtk); cho[F$tk[ch]] <- ch; r <- cho[F$TK$tk]; r[r == 0L] <- NA_integer_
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

source(file.path(ROOT, "Code", "lib", "sensitivity_measures.R"))   # MODES, INITS, times_of(), eval_one(), measures_at()
dv <- function(n, d) { x <- n / d; x[!(d > 0)] <- NA_real_; x }   # = ifelse(d > 0, n / d, NA_real_) (the sums are never NA)
measures_at <- function(X, v) {   # measures_at() of Code/lib/sensitivity_measures.R, its ifelse() calls as assignments with the same values
  car0 <- TR$road_km / v * 60; cols <- vector("list", 24L); k <- 0L; tg <- list()
  for (md in names(MODES)) for (ini in names(INITS)) { t <- times_of(X, MODES[[md]], INITS[[ini]], NT) + park_t(ini); car <- car0 + park_c(ini); re <- !is.na(t) & !is.na(car); win <- re & t < car
    x1 <- t; x1[!re] <- 0; x4 <- car - t; x4[!win] <- 0; cols[[k + 1L]] <- x1; cols[[k + 2L]] <- as.numeric(re); cols[[k + 3L]] <- as.numeric(win); cols[[k + 4L]] <- x4; k <- k + 4L
    tg[[length(tg) + 1L]] <- c(md, ini) }
  S <- rowsum(do.call(cbind, cols), TR$og, reorder = TRUE); MU <- matrix(0, nrow(S), 18L); OK <- matrix(0, nrow(S), 18L)
  for (c in 1:6) { b <- 4L * (c - 1L)
    mus <- list(dv(S[, b + 1L], S[, b + 2L]), dv(S[, b + 3L], S[, b + 2L]),
                dv(S[, b + 4L], S[, b + 3L]))   # mean time; share faster; time saved
    for (q in 1:3) { ok <- is.finite(mus[[q]]); y <- mus[[q]]; y[!ok] <- 0; MU[, 3L * (c - 1L) + q] <- y; OK[, 3L * (c - 1L) + q] <- as.numeric(ok) } }
  N2 <- rowsum(MU, C0$oai, reorder = TRUE); D2 <- rowsum(OK, C0$oai, reorder = TRUE); VAL <- ifelse(D2 > 0, N2 / D2, NA_real_)
  out <- list(data.frame(anchor = roadm$anchor, Mode = "Car", Init = "car", speed = v, mean_time = roadm$val / v * 60, pct = NA_real_, saved = NA_real_,
                         n_reach = roadm$n_orig, n_win = NA_real_, stringsAsFactors = FALSE))
  for (c in 1:6) { i <- 3L * (c - 1L)
    out[[c + 1L]] <- data.frame(anchor = C0$ua, Mode = tg[[c]][1], Init = tg[[c]][2], speed = v, mean_time = unname(VAL[, i + 1L]), pct = 100 * unname(VAL[, i + 2L]),
                                saved = unname(VAL[, i + 3L]) / 60, n_reach = unname(D2[, i + 1L]), n_win = unname(D2[, i + 3L]), stringsAsFactors = FALSE) }
  rbindlist(out) }
roadm <- agg2(TR$road_km, rep(1, NT), TR$og, C0)                                     # as in 01_row_travel_times.R
FN16 <- function(q, ext) outp("sensitivity", "together", sprintf("travel_time_curves_%s_%s_s%d.%s", TAG, q, SAMPLE, ext))
SPD <- seq(5, 80, 2.5); V_GRID <- sort(c(SPD, 24.8, 37.8))                           # the 2.5 km/h grid with 24.8 and 37.8 km/h
cat(sprintf("\nre-picks (%d): %s\n", length(RPS), paste(sprintf("%s (tolerance %s, ranking %s)", names(RPS), vapply(RPS, function(z) format(z$tol), ""), vapply(RPS, `[[`, "", "rank")), collapse = "; ")))

# ---- the checks: each re-pick against trip_time() at 24.8 km/h, every trip, both ways ----
F0 <- mk_fast(B); CK <- list()
for (q in names(RPS)) { v <- 24.8; tl <- RPS[[q]]$tol; rk <- RPS[[q]]$rank
  t1 <- Sys.time(); TT <- trip_time(B, v, CH = trip_choice(B, v, NULL, tl, rk == "on")); t2 <- Sys.time(); X <- at_speed(F0, v, tol = tl, rank = rk); t3 <- Sys.time()
  stopifnot(identical(TT$tk, X$tk))
  same <- identical(TT$orow, X$orow) && identical(TT$ri, X$ri) && identical(TT$mri, X$mri) && identical(TT$best, X$best) &&
          identical(TT$mm_w, X$mm_w) && identical(TT$mo_w, X$mo_w) && identical(TT$best_w, X$best_w) &&
          identical(is.na(TT$mm_total), is.na(X$mm_t)) && identical(is.na(TT$mo_total), is.na(X$mo_t)) && identical(is.na(TT$best_min), is.na(X$best_t))
  dmx <- max(abs(TT$mm_total - X$mm_t), abs(TT$mo_total - X$mo_t), abs(TT$best_min - X$best_t), na.rm = TRUE)
  CK[[q]] <- data.table(repick = q, v = v, same_choice = same, max_minutes_diff = dmx, ref_s = as.numeric(difftime(t2, t1, units = "secs")), fast_s = as.numeric(difftime(t3, t2, units = "secs")))
  if (!same || dmx > 1e-9) { print(rbindlist(CK)); stop(sprintf("the fast copy differs from trip_time() for re-pick %s at 24.8 km/h", q)) } }
CK <- rbindlist(CK); rm(TT, X); invisible(gc())
cat(sprintf("(2) THE FAST COPY AGAINST trip_time() at 24.8 km/h, every trip with a transit trip, both ways (%s), each re-pick: ALL EQUAL (the same option, routes, best mode and weighted totals; the largest gap in the unweighted minutes %.1e min). trip_time() %.1f s, the fast copy %.2f s. [%s]\n",
            format(nrow(F0$TK), big.mark = ","), max(CK$max_minutes_diff), mean(CK$ref_s), mean(CK$fast_s), el()))

# ---- the grid: the routes at each speed once, then each re-pick's choice, minutes and measures ----
EVR <- lapply(RPS, function(z) vector("list", length(V_GRID))); SAME1 <- logical(0); TR_ <- 0; TC_ <- 0
for (j in seq_along(V_GRID)) { v <- V_GRID[j]; t1 <- Sys.time(); RQ <- at_routes(F0, v); t2 <- Sys.time(); TR_ <- TR_ + as.numeric(difftime(t2, t1, units = "secs"))
  for (q in names(RPS)) { X <- at_speed(F0, v, RQ, RPS[[q]]$tol, RPS[[q]]$rank); EVR[[q]][[j]] <- measures_at(X, v)
    if (v == 24.8) {   # the batched measures against eval_one() (the step taken one kind at a time): identical
      car <- TR$road_km / v * 60; out <- list(EVR[[q]][[j]][Mode == "Car"])
      for (md in names(MODES)) for (ini in names(INITS)) out[[length(out) + 1]] <- eval_one(times_of(X, MODES[[md]], INITS[[ini]], NT) + park_t(ini), car + park_c(ini), TR$og, C0, md, ini, v)
      SAME1 <- c(SAME1, isTRUE(all.equal(as.data.frame(rbindlist(out)), as.data.frame(EVR[[q]][[j]]), tolerance = 0))) } }
  TC_ <- TC_ + as.numeric(difftime(Sys.time(), t2, units = "secs"))
  if (j %% 11 == 0) cat(sprintf("   %d of %d speeds [%s]\n", j, length(V_GRID), el())) }
stopifnot(length(SAME1) == length(RPS), all(SAME1)); rm(RQ, X); invisible(gc())
cat(sprintf("(3) THE MEASURES at %d speeds (the 2.5 km/h grid, 24.8, 37.8) for %d re-picks; at 24.8 km/h equal to the step one kind at a time for each. A speed: the shared part %.2f s once, the re-picks %.2f s together. [%s]\n",
            length(V_GRID), length(RPS), TR_ / length(V_GRID), TC_ / length(V_GRID), el()))

# ---- per re-pick: the measures, and each curve's bracket (the 2.5 km/h step where the share first falls below 50%) ----
BR <- list()
for (q in names(RPS)) { EV <- rbindlist(EVR[[q]]); saveRDS(EV, FN16(q, "rds")); fwrite(EV, FN16(q, "csv"))
  K <- unique(EV[Mode != "Car", .(anchor, Mode, Init)])
  for (i in seq_len(nrow(K))) { z <- EV[anchor == K$anchor[i] & Mode == K$Mode[i] & Init == K$Init[i]][order(speed)]; zs <- z[speed %in% SPD]; jj <- which(zs$pct < 50)[1]
    BR[[length(BR) + 1L]] <- data.table(repick = q, tol = RPS[[q]]$tol, rank = RPS[[q]]$rank, anchor = K$anchor[i], Mode = K$Mode[i], Init = K$Init[i],
      pct5 = z$pct[z$speed == 5], pct80 = z$pct[z$speed == 80], lo = if (is.na(jj) || jj == 1L) NA_real_ else zs$speed[jj - 1L], hi = if (is.na(jj) || jj == 1L) NA_real_ else zs$speed[jj],
      status = if (is.na(jj)) "at least 50% at every grid speed" else if (jj == 1L) "below 50% at 5 km/h" else "bracket") } }
FBR <- outp("sensitivity", "together", sprintf("brackets_%s_s%d.csv", TAG, SAMPLE))
BR <- rbindlist(BR); fwrite(BR, FBR)
cat(sprintf("(4) BRACKETS: %d curves x %d re-picks; with a bracket %d, below 50%% at 5 km/h %d, at least 50%% at every grid speed %d.\n",
            uniqueN(BR[, .(anchor, Mode, Init)]), length(RPS), sum(BR$status == "bracket"), sum(BR$status == "below 50% at 5 km/h"), sum(BR$status == "at least 50% at every grid speed")))
cat(sprintf("\nWritten (outputs/sensitivity/together): %s; %s %s. Run time %s.\n",
            paste(vapply(names(RPS), function(q) sprintf("%s %s", basename(FN16(q, "rds")), md5_8(FN16(q, "rds"))), ""), collapse = ", "),
            basename(FBR), md5_8(FBR), el()))
