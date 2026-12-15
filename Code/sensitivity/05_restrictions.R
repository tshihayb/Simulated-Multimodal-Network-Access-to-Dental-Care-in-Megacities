# 05_restrictions.R: the restriction analysis of the break-even sensitivity analysis (the numbers in the text). From the main analysis's
#   travel times (the main routes; walking 4 km/h, no parking, the pick's margin 10%, the ranking on), every curve's break-even (target x
#   transit kind x way) with some trips set aside, against the main break-even:
#   - a clinic a short walk away: the home's walk to the clinic on the walking network at most 167, 333, 500, 667, 1,000 or 1,500 m (5, 10 and
#     15 minutes at 2, 4 and 6 km/h: km/h x 1000 / 60 x minutes; six distances for the nine combinations), whether or not walking is quicker;
#     the same trips at every speed;
#   - quicker on foot: that walk at most 333, 667 or 1,000 m (5, 10 and 15 minutes at 4 km/h) and walking all the way at 4 km/h quicker than
#     the car, than transit started by car and than transit started on foot at the speed; each transit kind with its own times (the metro-only
#     curves with the metro-only times, multimodal with the multimodal, best mode with the best mode's), so the kinds may set aside different
#     trips. A way with no transit time (no transit trip: the same building, or the same stop and station) does not stop walking from being
#     quicker; the trips this decides are counted in the printout.
#   Homes with no walk on the network stay in. A trip set aside leaves the share (its numerator and denominator; the two-stage mean), and a
#   home whose trips of a target are all set aside leaves that target.
# The break-evens as 01_row_travel_times.R's section 5: the 2.5 km/h bracket from the grid, then bisection to 1e-6 on the target's trips and
#   way (the same arithmetic, the trips set aside taken out); each checked with trip_time() itself at both ends of its last bracket.
#   With nothing set aside, the grid's shares must equal the main row of 01_row_travel_times.R (its travel_time_curves file) and every
#   break-even its breakeven_speeds file: both checked here.
#   The walk: the network walk between the home's and the clinic's walking joins (walk_distances_s<n>.rds, decimetres) + the home's step to
#   its join + the clinic's join walk.
# Writes (outputs/sensitivity/restrictions/): grid_s<n>.csv (each version, curve and grid speed: the share quicker by transit, the share of
#   the compared trips set aside), breakeven_speeds_s<n>.csv (each version and curve: the break-even and its status, the main break-even and
#   the change, the share set aside at the break-even), trip_walks_s<n>.rds (each trip's walk, metres), walk_shares_s<n>.csv (the share of
#   each target's trips within each distance, as printed).
# Usage, from the repository's top folder: Rscript Code/sensitivity/05_restrictions.R 1      About 40 minutes.
source("Code/paths.R")
cat("Break-even sensitivity analysis: the restriction analysis.\n")
source(file.path(ROOT, "Code", "lib", "sensitivity_rows.R"))   # the main routes and settings (no option but the sample)
source(file.path(ROOT, "Code", "lib", "sensitivity_measures.R"))   # MODES, INITS, times_of()
stopifnot(ROWF == "main", WALK_KMH == 4, PARK_ST == 0, PARK_CC == 0, PARK_CW == 0, TOL == 0.10, RANK == "on")   # the main travel times only
SPD <- seq(5, 80, 2.5)
TCOL <- c("Metro-only" = "mo_total", "Multimodal" = "mm_total", "Best mode" = "best_min")   # trip_time()'s columns
stopifnot(identical(names(TCOL), names(MODES)))

# ---------------- the walks and the versions ----------------
FW <- ckpt(sprintf("walk_distances_s%d.rds", SAMPLE))
W <- readRDS(FW); hw <- match(TR$home, W$homes$id); fw <- match(as.integer(TR$clinic), W$facilities$id); stopifnot(!anyNA(hw), !anyNA(fw))
TR[, walk_m := W$walk_home_facility_dm[cbind(hw, fw)] / 10 + W$homes$step_m[hw] + W$facilities$join_m[fw]]   # the walk, metres
TR[, walk_min := walk_m * WALK_MIN_M]                                                                        # at 4 km/h: the travel times' minutes a metre
rm(W, hw, fw); invisible(gc())
FWALK <- outp("sensitivity", "restrictions", sprintf("trip_walks_s%d.rds", SAMPLE)); saveRDS(TR[, .(trip, walk_m)], FWALK)
cat(sprintf("\n(W) THE WALKS (%s %s): %s trips; with no walk on the network %s trips (%d homes), staying in.\n", basename(FW), md5_8(FW),
            format(NT, big.mark = ","), format(sum(is.na(TR$walk_m)), big.mark = ","), uniqueN(TR[is.na(walk_m), home])))
LIM <- c(500, 1000, 1500, 2000, 3000, 4500) / 3                                 # 166.67, 333.33, 500, 666.67, 1,000 and 1,500 m
VS <- data.table(version = c("none", paste0("short_", c(167, 333, 500, 667, 1000, 1500)), paste0("quicker_", c(333, 667, 1000))),
                 kind = c("none", rep("short", 6L), rep("quicker", 3L)), limit_m = c(NA, LIM, LIM[c(2L, 4L, 5L)]))
NV <- nrow(VS)
CB <- CJ(kmh = c(2, 4, 6), minutes = c(5, 10, 15)); CB[, metres := kmh * 1000 / 60 * minutes]
CB[, version := VS$version[2:7][vapply(metres, function(m) which.min(abs(LIM - m)), 1L)]]; stopifnot(max(abs(CB$metres - VS$limit_m[match(CB$version, VS$version)])) < 1e-9)
cat("   the short walk's nine combinations and their six distances:\n"); print(CB[, .(kmh, minutes, metres = round(metres, 1), version)])
cat("   the plain share of each clinic type's trips within each distance (no walk: not within; every way and speed, before any comparison):\n")
WS <- TR[, c(list(trips = .N), setNames(lapply(LIM, function(d) round(100 * mean(!is.na(walk_m) & walk_m <= d), 2)), paste0("pct_", c(167, 333, 500, 667, 1000, 1500)))), keyby = anchor]
print(WS); FWS <- outp("sensitivity", "restrictions", sprintf("walk_shares_s%d.csv", SAMPLE)); fwrite(WS, FWS)
setaside <- function(k, wm, wn, car, tc, tf) {   # version k: which trips leave (wm walk metres, wn walk minutes, car minutes, tc / tf this kind's transit minutes by car / on foot)
  if (VS$kind[k] == "none") return(rep(FALSE, length(wm)))
  near <- !is.na(wm) & wm <= VS$limit_m[k]
  if (VS$kind[k] == "short") return(near)
  near & !is.na(car) & wn < car & (is.na(tc) | wn < tc) & (is.na(tf) | wn < tf) }

# ---------------- the grid: every version, curve and grid speed (the full fast copy, as 01_row_travel_times.R's section 4) ----------------
F0 <- mk_fast(B); G <- list(); NAQ <- list()
for (v in SPD) { X <- at_speed(F0, v); car0 <- TR$road_km / v * 60
  for (md in names(MODES)) { tc <- times_of(X, MODES[[md]], "by car", NT); tf <- times_of(X, MODES[[md]], "on foot", NT)
    for (k in seq_len(NV)) { sa <- setaside(k, TR$walk_m, TR$walk_min, car0, tc, tf)
      if (VS$kind[k] == "quicker") NAQ[[length(NAQ) + 1L]] <- data.table(version = VS$version[k], Mode = md, speed = v, n_set_aside = sum(sa), n_by_no_transit_time = sum(sa & (is.na(tc) | is.na(tf))))
      for (ini in names(INITS)) { t <- (if (ini == "car") tc else tf) + park_t(ini); car <- car0 + park_c(ini); re0 <- !is.na(t) & !is.na(car); re <- re0 & !sa
        p <- agg2(as.numeric(re & t < car), as.numeric(re), TR$og, C0); s <- agg2(as.numeric(re0 & sa), as.numeric(re0), TR$og, C0)
        G[[length(G) + 1L]] <- data.table(version = VS$version[k], anchor = p$anchor, Mode = md, Init = ini, speed = v, pct = 100 * p$val, set_aside_pct = 100 * s$val[match(p$anchor, s$anchor)]) } } } }
G <- rbindlist(G); setorder(G, version, anchor, Mode, Init, speed); NAQ <- rbindlist(NAQ); rm(F0, X); invisible(gc())
EVF <- ckpt(sprintf("sensitivity/rows/travel_time_curves_main_s%d.rds", SAMPLE)); EV0 <- readRDS(EVF)[Mode != "Car" & speed %in% SPD]
a <- G[version == "none"][EV0[, .(anchor, Mode, Init, speed, pct0 = pct)], on = .(anchor, Mode, Init, speed)]
stopifnot(nrow(G[version == "none"]) == nrow(EV0), nrow(a) == nrow(EV0), identical(a$pct, a$pct0))
cat(sprintf("\n(G) THE GRID: %d versions x %d curves x %d speeds; with nothing set aside, every share equals the main row (%s %s): yes. [%s]\n",
            NV, uniqueN(G[, .(anchor, Mode, Init)]), length(SPD), basename(EVF), md5_8(EVF), el()))
cat("   the quicker test: trips set aside (all clinic types, the most at any grid speed) and of them, those decided by a way with no transit time:\n")
print(NAQ[, .(most_set_aside = max(n_set_aside), at_speed = speed[which.max(n_set_aside)], most_by_no_transit_time = max(n_by_no_transit_time)), keyby = .(version, Mode)])
BRK <- G[, { j <- which(pct < 50)[1]   # the bracket: the first grid speed where the share is below 50%
  list(lo = if (is.na(j) || j == 1L) NA_real_ else speed[j - 1L], hi = if (is.na(j) || j == 1L) NA_real_ else speed[j],
       status = if (is.na(j)) "at least 50% at every grid speed" else if (j == 1L) "below 50% at 5 km/h" else "bracket") }, by = .(version, anchor, Mode, Init)]

# ---------------- the break-evens: section 5 of 01_row_travel_times.R for each target and way, every version and kind sharing the speeds evaluated ----------------
RES <- list(); OKR <- logical(0); NEV <- 0L
for (an in AN) for (ini in names(INITS)) {
  todo <- BRK[anchor == an & Init == ini & status == "bracket"]; if (!nrow(todo)) next
  tr <- copy(TR[anchor == an]); tr[, og := as.integer(factor(home))]; C <- mk_codes(tr)            # the target's trips, as in 01_row_travel_times.R
  tks <- B$trips[trip %in% tr$trip & how == INITS[[ini]] & status == "trip", tk]; F1 <- mk_fast(B, keep_tk = tks)
  cand <- tr[!is.na(walk_m) & walk_m <= max(VS$limit_m[VS$kind == "quicker"]) & walk_min < road_km / 5 * 60, trip]   # every trip the quicker test can set aside from 5 km/h up
  tkc <- B$trips[trip %in% cand & status == "trip", tk]; Fc <- if (length(tkc)) mk_fast(B, keep_tk = tkc) else NULL  # both ways: each way's transit time for the test
  qt <- function(Y, col) { tc <- tf <- rep(NA_real_, NT); if (!is.null(Y)) { i <- which(Y$how == "by car"); tc[Y$trip[i]] <- Y[[col]][i]; i <- which(Y$how == "on foot"); tf[Y$trip[i]] <- Y[[col]][i] }
    list(tc = tc[tr$trip], tf = tf[tr$trip]) }
  CA <- new.env(hash = TRUE)
  ev <- function(s, shares = FALSE) {   # the share quicker by transit (or, with shares = TRUE, the share set aside) at speed s: every version x kind
    key <- sprintf("%.17g/%d", s, shares); m <- CA[[key]]; if (!is.null(m)) return(m)
    X <- at_speed(F1, s); Xc <- if (!is.null(Fc)) at_speed(Fc, s) else NULL; car <- tr$road_km / s * 60 + park_c(ini)
    m <- matrix(NA_real_, NV, length(MODES))
    for (mc in seq_along(MODES)) { col <- MODES[[mc]]
      t <- rep(NA_real_, NT); t[X$trip] <- X[[col]]; t <- t[tr$trip] + park_t(ini); re0 <- !is.na(t) & !is.na(car)   # the bisection's share, exactly
      q <- qt(Xc, col)
      for (k in seq_len(NV)) { sa <- setaside(k, tr$walk_m, tr$walk_min, car, q$tc, q$tf); re <- re0 & !sa
        m[k, mc] <- if (!shares) 100 * agg2(as.numeric(re & t < car), as.numeric(re), tr$og, C)$val else 100 * agg2(as.numeric(re0 & sa), as.numeric(re0), tr$og, C)$val } }
    NEV <<- NEV + 1L; assign(key, m, envir = CA); m }
  Bs1 <- list(trips = B$trips[tk %in% tks], options = B$options[tk %in% tks], metro_only = B$metro_only[tk %in% tks],
              routes = B$routes[F1$jr], routes_metro = B$routes_metro[F1$jq], params = P)                     # as the check in 01_row_travel_times.R
  Bsc <- if (length(tkc)) list(trips = B$trips[tk %in% tkc], options = B$options[tk %in% tkc], metro_only = B$metro_only[tk %in% tkc],
                               routes = B$routes[Fc$jr], routes_metro = B$routes_metro[Fc$jq], params = P) else NULL
  RF <- new.env(hash = TRUE)
  rft <- function(Bx, s, tag) { key <- sprintf("%s/%.17g", tag, s); y <- RF[[key]]; if (!is.null(y)) return(y)
    y <- trip_time(Bx, s, CH = trip_choice(Bx, s, NULL, TOL, RANK == "on")); y <- y[, c("trip", "how", unname(TCOL)), with = FALSE]; assign(key, y, envir = RF); y }
  ref <- function(s, k, mc) {   # the same share with trip_time() itself (the target's way; both ways of the quicker test's trips)
    col <- TCOL[[mc]]; X <- rft(Bs1, s, "own"); t <- rep(NA_real_, NT); t[X$trip] <- X[[col]]; t <- t[tr$trip] + park_t(ini); car <- tr$road_km / s * 60 + park_c(ini)
    q <- qt(if (VS$kind[k] == "quicker" && !is.null(Bsc)) rft(Bsc, s, "cand") else NULL, col)
    sa <- setaside(k, tr$walk_m, tr$walk_min, car, q$tc, q$tf); re <- !is.na(t) & !is.na(car) & !sa
    100 * agg2(as.numeric(re & t < car), as.numeric(re), tr$og, C)$val }
  for (r in seq_len(nrow(todo))) { k <- match(todo$version[r], VS$version); mc <- match(todo$Mode[r], names(MODES))
    lo <- todo$lo[r]; hi <- todo$hi[r]; stopifnot(ev(lo)[k, mc] >= 50, ev(hi)[k, mc] < 50)
    while (hi - lo > 1e-6) { m <- (lo + hi) / 2; if (ev(m)[k, mc] >= 50) lo <- m else hi <- m }   # the bisection
    be <- (lo + hi) / 2
    OKR <- c(OKR, ref(lo, k, mc) >= 50 && ref(hi, k, mc) < 50)
    RES[[length(RES) + 1L]] <- data.table(version = VS$version[k], anchor = an, Mode = names(MODES)[mc], Init = ini, be = be, lo0 = lo, hi0 = hi, set_aside_pct_at_be = ev(be, shares = TRUE)[k, mc]) }
  rm(F1, Fc, Bs1, Bsc, CA, RF); invisible(gc())
  cat(sprintf("   %s, %s: %d break-evens [%s]\n", an, INITS[[ini]], nrow(todo), el())) }
stopifnot(all(OKR)); RES <- rbindlist(RES)
cat(sprintf("\n(B) THE BREAK-EVENS: %d (speeds evaluated %s); checked with trip_time() itself: at the low end of each last bracket the share is at least 50%%, at the high end below 50%% (%d of %d). [%s]\n",
            nrow(RES), format(NEV, big.mark = ","), sum(OKR), length(OKR), el()))
BE <- merge(BRK, RES, by = c("version", "anchor", "Mode", "Init"), all.x = TRUE)
BE <- BE[VS[, .(version, kind, limit_m)], on = "version"]
MN <- BE[version == "none", .(anchor, Mode, Init, be_main = be, status_main = status)]; BE <- MN[BE, on = .(anchor, Mode, Init)]; BE[, change := be - be_main]
setcolorder(BE, c("version", "kind", "limit_m", "anchor", "Mode", "Init", "status", "be", "lo0", "hi0", "status_main", "be_main", "change", "set_aside_pct_at_be"))
setorder(BE, version, anchor, Mode, Init)
B15F <- ckpt(sprintf("sensitivity/rows/breakeven_speeds_main_s%d.csv", SAMPLE)); tmp <- tempfile(fileext = ".csv"); fwrite(BE[version == "none", .(anchor, Mode, Init, be)], tmp)
cmp <- merge(fread(tmp), fread(B15F)[, .(anchor, Mode, Init, be15 = be)], by = c("anchor", "Mode", "Init"), all = TRUE); unlink(tmp)
stopifnot(nrow(cmp) == nrow(BE[version == "none"]), identical(cmp$be, cmp$be15))
cat(sprintf("   with nothing set aside, every break-even (as written, 15 significant digits) equals the main row (%s %s): yes, %d curves, %d with a break-even.\n",
            basename(B15F), md5_8(B15F), nrow(cmp), sum(!is.na(cmp$be))))
FG <- outp("sensitivity", "restrictions", sprintf("grid_s%d.csv", SAMPLE)); FB <- outp("sensitivity", "restrictions", sprintf("breakeven_speeds_s%d.csv", SAMPLE)); fwrite(G, FG); fwrite(BE, FB)

# ---------------- the results (city-wide, by clinic type) ----------------
cat("\n(R) EACH VERSION, BY WAY: over the clinic types and kinds with a break-even both with and without the trips set aside, the largest change of the break-even (km/h)\n")
cat("    and where; the share of the compared trips set aside at the break-even (lowest to highest); curves gaining or losing a break-even.\n")
SM <- BE[version != "none", {
  f <- !is.na(be) & !is.na(be_main); j <- if (any(f)) which(f)[which.max(abs(change[f]))] else NA_integer_
  list(curves_both = sum(f), largest_change = if (is.na(j)) NA_real_ else round(change[j], 2), where = if (is.na(j)) "" else paste(anchor[j], Mode[j]),
       set_aside_pct_lowest = if (any(f)) round(min(set_aside_pct_at_be[f]), 2) else NA_real_, set_aside_pct_highest = if (any(f)) round(max(set_aside_pct_at_be[f]), 2) else NA_real_,
       gain = sum(!is.na(be) & is.na(be_main)), lose = sum(is.na(be) & !is.na(be_main))) }, keyby = .(version, Init)]
print(SM[order(match(version, VS$version), Init)])
cat("\n   by clinic type (all three kinds): the largest change (km/h) for each version and way:\n")
LC <- BE[version != "none" & !is.na(be) & !is.na(be_main), .(ch = round(change[which.max(abs(change))], 2)), by = .(version, anchor, Init)]
LC[, vf := factor(version, levels = VS$version[-1L])]; print(dcast(LC, anchor + Init ~ vf, value.var = "ch"))
cat(sprintf("\nWritten (outputs/sensitivity/restrictions): %s %s, %s %s, %s %s, %s %s. Run time %s.\n",
            basename(FG), md5_8(FG), basename(FB), md5_8(FB), basename(FWALK), md5_8(FWALK), basename(FWS), md5_8(FWS), el()))
