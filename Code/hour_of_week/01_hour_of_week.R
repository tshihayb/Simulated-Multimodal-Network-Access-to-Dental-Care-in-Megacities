# 01_hour_of_week.R: the runs of Supplementary Appendix Figure 23 (the share of trips faster by transit than by car in each hour of the week).
#   Every trip of the main analysis timed in each of the week's 119 hours (6 am to 11 pm, Sunday to Saturday; an hour counts by the hour it
#   starts), with only two inputs changed: the traffic speed (TomTom's 2024 city speed in that hour) and each line's wait (the timetable's mean
#   wait in that hour; for the metro and the rapid bus plus the crowding delay, in step with how busy the stations are). Everything else is the
#   main analysis's: its routes, legs, walking, whole-trip choice and measures (Code/lib/sensitivity_rows.R and sensitivity_measures.R, with the
#   main settings).
#   NO NEW ROUTE SEARCH: each start and end pair keeps the routes the main search found (each the least somewhere from 5 to 80 km/h with the
#   week's waits). In each hour the least of them at that hour's speed with that hour's waits is taken, by the main analysis's own rule
#   (route_at(): equal minutes, the route found at that speed, then the lower candidate number); only its check that the least route was found
#   at that speed is relaxed for the hour's waits (another stored route can then be the least; such picks are counted in the printout).
#   A route's waits move by that hour's change in each line it boards: the route search's seq lists the lines ridden, in order, one a boarding,
#   except that a loop's next run (the same line boarded again at its end) is written once; those repeats are found from the route search's
#   own counts (H2; check 1).
#   A line with no departure in the hour cannot be boarded: its routes are out for that hour, and a trip left with no transit then counts as NOT
#   faster than the car (it stays in the comparison, so every hour compares the same trips; the counts are kept: trips, trips_no_service).
#   Three layers (the figure's part c): traffic (the main waits at the hour's speed), timetable (the hour's waits, no crowding), full (with
#   crowding; part b). Runs: full at all 119 hours; traffic and timetable at Sunday to Thursday's 85 hours.
#   The measures are measures_at(): pct (the two-stage share faster than the car) is the figure's number; in an hour where some trips have no
#   transit, mean_time and n_reach count only the homes whose trips all have transit then (measures_at() drops a home whose mean is not finite).
# Checks (the run stops unless each holds): (1) the week's waits summed over seq = the route search's wsum, every route and metro route; (2) with
#   the main waits and the main range check on, the hour code gives exactly the main analysis's measures at 24.8 and 37.8 km/h and at the hour
#   speeds on its 0.25 km/h grid; (3) at Tuesday 11 am, Tuesday 5 pm and Friday 8 pm (full), the fast copy equals trip_time() on the routes
#   with that hour's waits (every route's range opened to 5 to 80 km/h on both sides: route_at() stops where the least route lies outside
#   it): the same option, routes, best mode and weighted totals, the minutes within 1e-9; the run's own picks (the main ranges for equal
#   minutes) are set beside it and the trips that differ counted; (4) at Tuesday 5 pm (full) the shares recomputed a second way.
# Inputs: the main routes and drives (Code/lib/sensitivity_rows.R), Data/waits_by_line.csv (the week's waits), Data/waits_by_line_and_hour.csv
#   (each line's wait and crowding delay in each hour), the main analysis's travel_time_curves_s<n>.rds (check 2), and TomTom's table of the
#   2024 city speed by hour and weekday (TomTom Traffic Index, Riyadh), which is not shared: supply it as Data/tomtom_hourly_speeds.csv, or
#   give its place with --tomtom <file> or the environment variable CDOE_TOMTOM_HOURLY. Its columns: day (Sunday ... Saturday), hour (0 to 23,
#   the hour starting then), speed_kmh; with columns year and area, the rows of year 2024 and area City are used.
# Writes (outputs/hour_of_week/): hours_s<n>.rds and .csv (the measures of every run), diag_s<n>.csv (each run's counts), part_b_s<n>.csv
#   (the figure's part b counts, as printed under H6). With --try: 4 hours (Tuesday 11 am and 5 pm, Friday 6 am and 8 pm), written as
#   hours_try_s<n>.csv and diag_try_s<n>.csv.
# Usage, from the repository's top folder: Rscript Code/hour_of_week/01_hour_of_week.R 1 [--try] [--tomtom <file>]
#   About 25 minutes (--try: about 5 minutes) and up to about 3 GB of memory.
source("Code/paths.R")
cat("Supplementary Appendix Figure 23: every trip timed in each hour of the week.\n")
A04 <- commandArgs(TRUE); TRY <- "--try" %in% A04
stopifnot(!any(c("--routes", "--tag", "--walk-kmh", "--park-station", "--park-clinic-car", "--park-clinic-walk", "--tol", "--rank", "--car-distances") %in% A04))   # the main routes and settings only
stopifnot(!(TRY && A04[1] != "1"))
source(file.path(ROOT, "Code", "lib", "sensitivity_rows.R"))       # the set-up, the trips, the drives, the homes' groups and the fast copy
source(file.path(ROOT, "Code", "lib", "sensitivity_measures.R"))   # the measures (MODES, INITS, times_of(), eval_one(), measures_at())
roadm <- agg2(TR$road_km, rep(1, NT), TR$og, C0)   # the car's two-stage mean distance (measures_at() reads it)
stopifnot(TOL == 0.10, RANK == "on", WALK_KMH == 4, PARK_ST == 0, PARK_CC == 0, PARK_CW == 0, ROWF == "main")
pn <- function(x) prettyNum(x, big.mark = ",")

# ---------------- H1. the inputs: each hour's speed and each line's waits ----------------
F02 <- need(dat("waits_by_line_and_hour.csv"), "72812d6d"); HW <- fread(F02, colClasses = list(character = "key"))
FTT <- Sys.getenv("CDOE_TOMTOM_HOURLY", dat("tomtom_hourly_speeds.csv")); if ("--tomtom" %in% A04) FTT <- A04[which(A04 == "--tomtom") + 1L]
if (!file.exists(FTT)) stop("TomTom's table of the city speed by hour and weekday is needed (it is not shared with this code): put it at Data/tomtom_hourly_speeds.csv or give its place with --tomtom", call. = FALSE)
F20 <- need(dat("waits_by_line.csv"), "7c102b09"); RW <- fread(F20, colClasses = list(character = "key"))
DAYS <- c("Sunday", "Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday"); HRS <- 6:22
TT <- fread(FTT); if ("year" %in% names(TT)) TT <- TT[year == 2024]; if ("area" %in% names(TT)) TT <- TT[area == "City"]
SPH <- TT[hour %in% HRS, .(day, hour = as.integer(hour), v = as.numeric(speed_kmh))][order(match(day, DAYS), hour)]; rm(TT)   # the 2024 city speed in each hour
stopifnot(nrow(SPH) == 119L, setequal(SPH$day, DAYS), setequal(SPH$hour, HRS), !anyDuplicated(SPH[, .(day, hour)]), all(SPH$v >= 5 & SPH$v <= 80))
stopifnot(nrow(RW) == 118L, !anyDuplicated(RW$key), setequal(HW$key, RW$key), nrow(HW) == 118L * 119L, !anyDuplicated(HW[, .(key, day, hour_start_24h)]),
          all(HW$service %chin% c("yes", "no")), !anyNA(HW[service == "yes", .(wait_min, wait_crowd_min)]), all(HW[service == "yes", wait_crowd_min >= wait_min]))
wk <- function(d, h, crowd) {   # each line's wait (min) in that hour, in RW's key order; NA: no departure in the hour
  x <- HW[day == d & hour_start_24h == h]; stopifnot(nrow(x) == 118L); w <- if (crowd) x$wait_crowd_min else x$wait_min; w[x$service != "yes"] <- NA_real_
  w[match(RW$key, x$key)] }
cat(sprintf("\n(H1) THE HOURS: %d (6 am to 11 pm, %s); traffic speed TomTom 2024, city (%s %s): %.1f to %.1f km/h; the waits by line and hour %s (%d lines, %d line-hours with no departure); the week's waits %s.\n",
            nrow(SPH), paste(substr(DAYS, 1, 3), collapse = ", "), basename(FTT), md5_8(FTT), min(SPH$v), max(SPH$v), md5_8(F02), nrow(RW), sum(HW$service != "yes"), md5_8(F20)))

# ---------------- H2. each route's boardings (the route search's seq) and the check of its waits ----------------
tok <- function(R) { s <- R$seq; stopifnot(!is.null(s)); s[is.na(s)] <- ""; t <- strsplit(s, ">", fixed = TRUE)
  ri <- rep.int(seq_along(t), lengths(t)); key <- unlist(t, use.names = FALSE); k <- nzchar(key); list(ri = ri[k], key = key[k], n = length(t), wt = rep(1, sum(k))) }
dsum <- function(T, kidx, dk) { x <- numeric(T$n); if (length(T$ri)) { s <- rowsum(dk[kidx] * T$wt, T$ri, reorder = TRUE); x[as.integer(rownames(s))] <- s[, 1] }; x }   # NA if any boarding's is NA
TKR <- tok(B$routes); TKM <- tok(B$routes_metro); kR <- match(TKR$key, RW$key); kM <- match(TKM$key, RW$key)
if (anyNA(kR) || anyNA(kM)) stop(sprintf("lines in seq not among the waits' keys: %s", paste(head(unique(c(TKR$key[is.na(kR)], TKM$key[is.na(kM)])), 10), collapse = ", ")))
okR <- !is.na(B$routes$A); okM <- !is.na(B$routes_metro$A)
# THE LOOP'S NEXT RUN (each loop's next run has its own wait in wsum): a rider staying on a loop route past its end boards its next run, a new
#   boarding of the same line, which seq (rle) writes once. Each such route's repeated boardings are found from the route search's own counts:
#   bb + bm boardings (more than the lines in seq, and no more than its nl loop links) and wsum (the missing minutes = the repeated lines' week
#   waits): the lines of the route whose week waits make up the missing minutes. Where two answers fit (two lines with the same week wait), the
#   repeated boarding's hourly wait is the mean of theirs (the same week wait, so checks 1 and 2 stay exact); the printout reports how many and how far apart.
hv_of <- function(col) { x <- dcast(HW[, .(key, dh = sprintf("%s_%02d", day, hour_start_24h), w = fifelse(service == "yes", get(col), NA_real_))], key ~ dh, value.var = "w")
  m <- as.matrix(x[, -1, with = FALSE]); rownames(m) <- x$key; m[RW$key, , drop = FALSE] }
HV <- cbind(hv_of("wait_min"), hv_of("wait_crowd_min")); stopifnot(nrow(HV) == 118L, ncol(HV) == 238L)
fold <- function(T, kidx, R, tag) {
  nb <- R$bb + R$bm; ntok <- tabulate(T$ri, T$n); ws <- dsum(T, kidx, RW$wait_week); bad <- which(!is.na(R$A) & abs(ws - R$wsum) >= 1e-9)
  if (!length(bad)) return(list(T = T, kidx = kidx, n = 0L, extra = 0L, two = 0L, mixed = 0L, gap = 0))
  e <- nb[bad] - ntok[bad]; M <- R$wsum[bad] - ws[bad]
  if (!all(e >= 1 & e <= R$nl[bad])) stop(sprintf("%s: %d routes whose waits differ without a repeated boarding on a loop", tag, sum(!(e >= 1 & e <= R$nl[bad]))))
  ii <- which(T$ri %in% bad); sp <- split(kidx[ii], T$ri[ii]); xr <- xk <- xw <- vector("list", length(bad)); none <- 0L; two <- 0L; mixed <- 0L; gap <- 0
  for (q in seq_along(bad)) { u <- unique(sp[[as.character(bad[q])]])
    G <- as.matrix(expand.grid(rep(list(seq_along(u)), e[q]))); G <- G[apply(G, 1, function(z) !is.unsorted(z)), , drop = FALSE]
    hit <- which(abs(rowSums(matrix(RW$wait_week[u][G], nrow(G))) - M[q]) < 1e-9)
    if (!length(hit)) { none <- none + 1L; next }
    sols <- lapply(hit, function(i) u[G[i, ]]); ns <- length(sols)
    if (ns > 1L) { two <- two + 1L; hv <- lapply(sols, function(s) colSums(HV[s, , drop = FALSE]))
      if (!all(vapply(hv, identical, TRUE, hv[[1]]))) {   # different hourly waits: the mean of the answers (each a weight of 1 / their number)
        mixed <- mixed + 1L; gap <- max(gap, max(abs(sweep(do.call(rbind, hv), 2L, hv[[1]])), na.rm = TRUE))
        xr[[q]] <- rep(bad[q], e[q] * ns); xk[[q]] <- unlist(sols); xw[[q]] <- rep(1 / ns, e[q] * ns); next } }
    xr[[q]] <- rep(bad[q], e[q]); xk[[q]] <- sols[[1]]; xw[[q]] <- rep(1, e[q]) }
  if (none) stop(sprintf("%s: %d routes whose missing waits no line of the route makes up", tag, none))
  list(T = list(ri = c(T$ri, unlist(xr)), key = c(T$key, RW$key[unlist(xk)]), n = T$n, wt = c(T$wt, unlist(xw))), kidx = c(kidx, unlist(xk)),
       n = length(bad), extra = sum(e), two = two, mixed = mixed, gap = gap) }
FR <- fold(TKR, kR, B$routes, "routes"); FM <- fold(TKM, kM, B$routes_metro, "metro-alone routes")
TKR <- FR$T; kR <- FR$kidx; TKM <- FM$T; kM <- FM$kidx
wsR <- dsum(TKR, kR, RW$wait_week); wsM <- dsum(TKM, kM, RW$wait_week)
g1 <- max(abs(wsR[okR] - B$routes$wsum[okR])); g2 <- max(abs(wsM[okM] - B$routes_metro$wsum[okM]))
nbR <- dsum(TKR, kR, rep(1, nrow(RW))); nbM <- dsum(TKM, kM, rep(1, nrow(RW)))   # boardings counted here (the mean answers weighted)
cat(sprintf("\n(H2) THE BOARDINGS: routes %s (with a route %s; boardings %s; with a route and no boarding %s), metro-alone routes %s (%s; boardings %s); lines boarded: %d of %d.\n",
            pn(TKR$n), pn(sum(okR)), pn(round(sum(nbR))), pn(sum(nbR == 0 & okR)), pn(TKM$n), pn(sum(okM)), pn(round(sum(nbM))), length(unique(c(kR, kM))), nrow(RW)))
if (!(g1 < 1e-9 && g2 < 1e-9)) {
  bad <- which(okR & abs(wsR - B$routes$wsum) >= 1e-9)
  cat(sprintf("   NOT EQUAL: %d routes, largest gap %.4f min (metro-alone %.4f); of them, boardings in seq equal to bb + bm: %d\n", length(bad), g1, g2, sum(abs(nbR[bad] - (B$routes$bb + B$routes$bm)[bad]) < 1e-9)))
  stop("the week's waits summed over seq differ from the route search's wsum") }
cat(sprintf("   the loop's next run: %s routes board a loop line again after its end (%s boardings that seq writes once; metro-alone routes %s), found from the route search's own boarding counts and waits; two lines fit (the same week wait) on %s routes: the same waits in every hour on %s, different on %s (the mean of the two used; they differ by up to %.2f min in an hour)\n",
            pn(FR$n), pn(FR$extra), pn(FM$n), pn(FR$two + FM$two), pn(FR$two + FM$two - FR$mixed - FM$mixed), pn(FR$mixed + FM$mixed), max(FR$gap, FM$gap)))
cat(sprintf("   CHECK 1: the week's waits summed over each route's boardings equal the route search's wsum: routes largest gap %.1e min, metro-alone routes %.1e min.\n", g1, g2))
cat(sprintf("   boardings counted here equal to bb + bm: routes %s of %s, metro-alone %s of %s.\n", pn(sum((abs(nbR - (B$routes$bb + B$routes$bm)) < 1e-9)[okR])), pn(sum(okR)),
            pn(sum((abs(nbM - (B$routes_metro$bb + B$routes_metro$bm)) < 1e-9)[okM])), pn(sum(okM))))

# ---------------- H3. the hour machinery; check 2: the main waits give the main analysis's measures ----------------
F0 <- mk_fast(B); stopifnot(identical(F0$jr, seq_len(nrow(B$routes))), identical(F0$jq, seq_len(nrow(B$routes_metro))))
A0R <- copy(F0$R$A); W0R <- copy(F0$uR$w); A0M <- copy(F0$RM$A); W0M <- copy(F0$uM$w)
RNG <- list(R = copy(F0$R[, .(v_from, v_to)]), RM = copy(F0$RM[, .(v_from, v_to)]))   # the main search's speed ranges
set_hour <- function(dR, dM) {   # each route's waits moved by the hour's change (the weighted fixed minutes A and the unweighted ones alike)
  set(F0$R, j = "A", value = A0R + dR); F0$uR$w <<- W0R + dR; set(F0$RM, j = "A", value = A0M + dM); F0$uM$w <<- W0M + dM
  stopifnot(identical(F0$R$A, A0R + dR), identical(F0$RM$A, A0M + dM), identical(F0$uR$w, W0R + dR), identical(F0$uM$w, W0M + dM)); invisible(NULL) }
set_wide <- function(wide) { for (z in c("R", "RM")) { n <- nrow(F0[[z]])   # wide: every range 5 to 80 km/h (check 3); else the main search's
  set(F0[[z]], j = "v_from", value = if (wide) rep(5, n) else copy(RNG[[z]]$v_from)); set(F0[[z]], j = "v_to", value = if (wide) rep(80, n) else copy(RNG[[z]]$v_to)) }
  invisible(NULL) }
deltas <- function(d, h, layer) { dk <- if (layer == "traffic") numeric(nrow(RW)) else wk(d, h, layer == "full") - RW$wait_week
  list(dR = dsum(TKR, kR, dk), dM = dsum(TKM, kM, dk)) }
set_hour(numeric(TKR$n), numeric(TKM$n)); X <- at_speed(F0, 37.8); TKX <- X$tk
AV <- list(mo_t = !is.na(X$mo_t), mm_t = !is.na(X$mm_t), best_t = !is.na(X$best_t)); rm(X)   # a transit trip with the main waits (the same at every speed)
no_service <- function(X) { dr <- !is.na(TR$road_km); out <- list()   # by target, kind and way: trips in the comparison with the main waits, and of them with no transit now
  for (md in names(MODES)) for (ini in names(INITS)) { col <- MODES[[md]]; i <- which(X$how == INITS[[ini]]); a <- logical(NT); l <- logical(NT)
    a[X$trip[i]] <- AV[[col]][i]; l[X$trip[i]] <- AV[[col]][i] & is.na(X[[col]][i]); s <- rowsum(cbind(as.numeric(a & dr), as.numeric(l & dr)), TR$anchor)
    out[[length(out) + 1L]] <- data.table(anchor = rownames(s), Mode = md, Init = ini, trips = s[, 1], trips_no_service = s[, 2]) }
  rbindlist(out) }
one_hour <- function(d, h, v, layer) { D <- deltas(d, h, layer); set_hour(D$dR, D$dM); X <- at_speed(F0, v); stopifnot(identical(X$tk, TKX))
  ns <- no_service(X); Y <- X
  for (z in c("mo_t", "mm_t", "best_t")) { k <- is.na(Y[[z]]) & AV[[z]]; Y[[z]][k] <- Inf }   # no transit in that hour: in the comparison, not faster
  e <- measures_at(Y, v); e[ns, on = c("anchor", "Mode", "Init"), `:=`(trips = i.trips, trips_no_service = i.trips_no_service)]; e[, `:=`(layer = layer, day = d, hour = h)]
  ri <- X$ri; oor <- !is.na(ri) & !(RNG$R$v_from[ri] <= v + 1e-9 & RNG$R$v_to[ri] >= v - 1e-9)   # chosen routes outside the main search's range at v
  list(e = e, X = X, diag = data.table(layer = layer, day = d, hour = h, v = v, routes_out = sum(is.na(D$dR) & okR), metro_routes_out = sum(is.na(D$dM) & okM),
       no_service_mo = sum(is.na(X$mo_t) & AV$mo_t), no_service_mm = sum(is.na(X$mm_t) & AV$mm_t), no_service_best = sum(is.na(X$best_t) & AV$best_t),
       chosen_outside_range = sum(oor, na.rm = TRUE))) }
F13 <- ckpt(sprintf("travel_time_curves_s%d.rds", SAMPLE))   # the main analysis's measures (Code/10_travel_times.R)
E13 <- readRDS(F13); setDT(E13); K6 <- c("anchor", "Mode", "Init"); C9 <- c("anchor", "Mode", "Init", "speed", "mean_time", "pct", "saved", "n_reach", "n_win")
stopifnot(identical(names(E13), C9))
eq13 <- function(e, v) { a <- E13[abs(speed - v) < 1e-9]; e <- copy(e)[, ..C9]; setorderv(e, K6); setorderv(a, K6)
  nrow(a) == nrow(e) && nrow(a) > 0L && isTRUE(all.equal(as.data.frame(e), as.data.frame(a), tolerance = 0, check.attributes = FALSE)) }
VG <- SPH[abs(v * 4 - round(v * 4)) < 1e-9][, .SD[1], by = v]   # one hour for each hour speed on the main analysis's 0.25 km/h grid
# 24.8 and 37.8 km/h: the evening rush-hour and all-day average speeds (TomTom's 2024 hourly speeds for Riyadh city, reference 20)
same2 <- c(eq13(measures_at(at_speed(F0, 24.8), 24.8), 24.8), eq13(measures_at(at_speed(F0, 37.8), 37.8), 37.8)); z2 <- 0
for (q in seq_len(nrow(VG))) { r <- one_hour(VG$day[q], VG$hour[q], VG$v[q], "traffic"); same2 <- c(same2, eq13(r$e, VG$v[q]))
  z2 <- z2 + sum(r$e$trips_no_service, na.rm = TRUE) + r$diag$chosen_outside_range + r$diag$routes_out }
rm(r); invisible(gc())
if (!all(same2) || z2 != 0) { cat(sprintf("   NOT THE SAME at %s km/h (no-service and outside-range counts %s)\n", paste(c(24.8, 37.8, VG$v)[!same2], collapse = ", "), z2)); stop("the main waits do not reproduce the main analysis") }
cat(sprintf("\n(H3) CHECK 2: with the main waits and the main range check, the measures equal the main analysis's (%s %s) exactly at %d speeds (%s km/h; the hour speeds through the hour code): every target, kind and way.\n",
            basename(F13), md5_8(F13), length(same2), paste(c(24.8, 37.8, VG$v), collapse = ", ")))
cat(sprintf("   trip-ways with a transit trip (each hour compares these): metro-only %s, multimodal %s, best mode %s of %s. [%s]\n",
            pn(sum(AV$mo_t)), pn(sum(AV$mm_t)), pn(sum(AV$best_t)), pn(length(AV$mo_t)), el()))

# ---------------- H4. check 3: trip_time() on the routes with the hour's waits; check 4: the shares a second way ----------------
ANY_RANGE <- TRUE   # from here on: the least route at the hour's speed with the hour's waits, wherever the main search found it
CH3 <- data.table(day = c("Tuesday", "Tuesday", "Friday"), hour = c(11L, 17L, 20L))
BK <- lapply(c(routes = "routes", routes_metro = "routes_metro"), function(z) list(A = copy(B[[z]]$A), wsum = copy(B[[z]]$wsum), v_from = copy(B[[z]]$v_from), v_to = copy(B[[z]]$v_to)))
same_tt <- function(TT, X) identical(TT$orow, X$orow) && identical(TT$ri, X$ri) && identical(TT$mri, X$mri) && identical(TT$best, X$best) &&
  identical(TT$mm_w, X$mm_w) && identical(TT$mo_w, X$mo_w) && identical(TT$best_w, X$best_w) &&
  identical(is.na(TT$mm_total), is.na(X$mm_t)) && identical(is.na(TT$mo_total), is.na(X$mo_t)) && identical(is.na(TT$best_min), is.na(X$best_t))
gap_tt <- function(TT, X) max(abs(TT$mm_total - X$mm_t), abs(TT$mo_total - X$mo_t), abs(TT$best_min - X$best_t), na.rm = TRUE)
eqv <- function(a, b) (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & a == b)
CK <- list()
for (q in seq_len(nrow(CH3))) { d <- CH3$day[q]; h <- CH3$hour[q]; v <- SPH[day == d & hour == h, v]; D <- deltas(d, h, "full")
  for (z in names(BK)) { dd <- if (z == "routes") D$dR else D$dM; n <- nrow(B[[z]])
    set(B[[z]], j = "A", value = BK[[z]]$A + dd); set(B[[z]], j = "wsum", value = BK[[z]]$wsum + dd); set(B[[z]], j = "v_from", value = rep(5, n)); set(B[[z]], j = "v_to", value = rep(80, n))
    stopifnot(identical(B[[z]]$A, BK[[z]]$A + dd), identical(B[[z]]$wsum, BK[[z]]$wsum + dd), all(B[[z]]$v_from == 5), all(B[[z]]$v_to == 80)) }
  t1 <- Sys.time(); TT <- trip_time(B, v, CH = trip_choice(B, v, NULL, TOL, TRUE)); t2 <- Sys.time()
  set_hour(D$dR, D$dM); set_wide(TRUE); Xw <- at_speed(F0, v); set_wide(FALSE); stopifnot(identical(TT$tk, Xw$tk))
  same <- same_tt(TT, Xw); dmx <- gap_tt(TT, Xw)
  r <- one_hour(d, h, v, "full"); Xp <- r$X   # the run's own picks (the main search's ranges for equal minutes)
  dif <- !(eqv(TT$orow, Xp$orow) & eqv(TT$ri, Xp$ri) & eqv(TT$mri, Xp$mri) & eqv(TT$best, Xp$best))
  CK[[q]] <- data.table(day = d, hour = h, v = v, routes_moved = sum(D$dR != 0, na.rm = TRUE), routes_out = sum(is.na(D$dR) & okR), same_choice = same, max_minutes_diff = dmx,
                        run_picks_differ = sum(dif), run_max_minutes_diff = gap_tt(TT, Xp), ref_s = as.numeric(difftime(t2, t1, units = "secs")))
  if (!same || dmx > 1e-9) { print(rbindlist(CK)); stop(sprintf("the fast copy differs from trip_time() at %s %d:00", d, h)) }
  if (h == 17L) {   # check 4: the shares a second way (data.table), the trips with no transit in the hour counted as not faster
    E2 <- list()
    for (md in names(MODES)) for (ini in names(INITS)) { col <- MODES[[md]]; i <- which(Xp$how == INITS[[ini]] & AV[[col]])
      tt <- Xp[[col]][i]; tt[is.na(tt)] <- Inf; t <- rep(NA_real_, NT); t[Xp$trip[i]] <- tt
      z <- data.table(anchor = TR$anchor, home = TR$home, t = t, car = TR$road_km / v * 60)[!is.na(t) & !is.na(car)]
      hh <- z[, .(pc = mean(t < car), fin = all(is.finite(t))), by = .(anchor, home)][, .(pct = 100 * mean(pc), n_reach = sum(fin)), by = anchor]
      e <- r$e[Mode == md & Init == ini][match(hh$anchor, anchor)]
      E2[[length(E2) + 1L]] <- data.table(d_pct = max(abs(hh$pct - e$pct)), d_n = max(abs(hh$n_reach - e$n_reach)), lost = sum(is.infinite(z$t))) }
    E2 <- rbindlist(E2); stopifnot(all(E2$d_pct < 1e-9), all(E2$d_n == 0)); D4 <- max(E2$d_pct); L4 <- sum(E2$lost) } }
for (z in names(BK)) for (cc in names(BK[[z]])) set(B[[z]], j = cc, value = copy(BK[[z]][[cc]]))
stopifnot(identical(B$routes$A, BK$routes$A), identical(B$routes_metro$wsum, BK$routes_metro$wsum))
CK <- rbindlist(CK); rm(BK, TT, Xw, Xp, r, B); invisible(gc())
cat(sprintf("\n(H4) CHECK 3: at Tuesday 11 am, Tuesday 5 pm and Friday 8 pm (full), the fast copy equals trip_time() on the routes with that hour's waits (every range 5 to 80 km/h on both sides): the same option, routes, best mode and weighted totals for every trip-way; the largest gap in the minutes %.1e min (trip_time() %.0f s an hour).\n",
            max(CK$max_minutes_diff), mean(CK$ref_s)))
for (q in seq_len(nrow(CK))) cat(sprintf("   %s %d:00 at %.1f km/h: waits moved on %s routes, %s routes out (a line with no departure); the run's own picks (the main ranges for equal minutes) differ from trip_time()'s on %s trip-ways (largest gap in the minutes %.1e)\n",
                                     CK$day[q], CK$hour[q], CK$v[q], pn(CK$routes_moved[q]), pn(CK$routes_out[q]), pn(CK$run_picks_differ[q]), CK$run_max_minutes_diff[q]))
cat(sprintf("   CHECK 4: at Tuesday 5 pm the shares recomputed a second way (data.table) are equal (largest gap %.1e points; homes counted equal; trips with no transit that hour, counted not faster: %s). [%s]\n", D4, pn(L4), el()))

# ---------------- H5. the runs: full at every hour; traffic and timetable Sunday to Thursday ----------------
RUNS <- rbind(SPH[, .(day, hour, v, layer = "traffic")][day %chin% DAYS[1:5]], SPH[, .(day, hour, v, layer = "timetable")][day %chin% DAYS[1:5]], SPH[, .(day, hour, v, layer = "full")])
RUNS[, `:=`(di = match(day, DAYS), li = match(layer, c("traffic", "timetable", "full")))]; setorder(RUNS, di, hour, li)
if (TRY) RUNS <- RUNS[(day == "Tuesday" & hour %in% c(11L, 17L)) | (day == "Friday" & hour %in% c(6L, 20L))]
EVH <- vector("list", nrow(RUNS)); DG <- vector("list", nrow(RUNS)); prevX <- NULL
for (j in seq_len(nrow(RUNS))) { u <- RUNS[j]; r <- one_hour(u$day, u$hour, u$v, u$layer); EVH[[j]] <- r$e
  if (u$layer == "traffic") prevX <- r$X
  ch <- if (u$layer == "full" && !is.null(prevX)) sum(!(eqv(r$X$orow, prevX$orow) & eqv(r$X$ri, prevX$ri))) else NA_integer_
  DG[[j]] <- r$diag[, changed_vs_traffic := ch]; if (u$layer == "full") prevX <- NULL
  if (j %% 40 == 0) cat(sprintf("   %d of %d runs [%s]\n", j, nrow(RUNS), el())) }
rm(r, prevX); EVH <- rbindlist(EVH); DG <- rbindlist(DG); setcolorder(EVH, c("layer", "day", "hour", "speed"))
cat(sprintf("\n(H5) THE RUNS: %d (full %d, timetable %d, traffic %d); %s rows of measures. [%s]\n", nrow(RUNS), sum(RUNS$layer == "full"), sum(RUNS$layer == "timetable"),
            sum(RUNS$layer == "traffic"), pn(nrow(EVH)), el()))
z <- DG[layer == "full"]
cat(sprintf("   full: hours with a route out (a line with no departure) %d of %d; trip-ways left with no transit in an hour: metro-only up to %s, multimodal up to %s, best mode up to %s (counted not faster)\n",
            sum(z$routes_out + z$metro_routes_out > 0), nrow(z), pn(max(z$no_service_mo)), pn(max(z$no_service_mm)), pn(max(z$no_service_best))))
nsx <- EVH[layer == "full" & Mode %chin% c("Metro-only", "Multimodal") & trips > 0, .(share = 100 * max(trips_no_service / trips)), by = .(Mode, day, hour)]
for (md in c("Metro-only", "Multimodal")) { y <- nsx[Mode == md & share > 0]
  cat(sprintf("   %s: hours with some trips without transit %d of %d (largest share for one target and way %.1f%%)%s\n", md, nrow(y), nrow(nsx[Mode == md]), if (nrow(y)) max(y$share) else 0,
              if (nrow(y[share >= 1])) paste0("; 1% or more: ", paste(y[share >= 1, sprintf("%s %d:00 %.0f%%", substr(day, 1, 3), hour, share)], collapse = ", ")) else "")) }
cat(sprintf("   chosen routes outside the main search's range at the hour's speed: traffic layer %s in all (0 expected: the main waits pick as the main analysis); full layer: median %s, largest %s an hour (of %s trip-ways)\n",
            pn(sum(DG[layer == "traffic", chosen_outside_range])), pn(median(z$chosen_outside_range)), pn(max(z$chosen_outside_range)), pn(length(TKX))))
if (any(!is.na(z$changed_vs_traffic))) cat(sprintf("   Sunday to Thursday: trip-ways whose option or route differs from the traffic layer's (the hour's waits and crowding): median %s, largest %s an hour\n",
            pn(median(z$changed_vs_traffic, na.rm = TRUE)), pn(max(z$changed_vs_traffic, na.rm = TRUE))))

# ---------------- H6. the figure's numbers (city-wide) ----------------
OPEN_PRIV <- function(d, h) fifelse(d %chin% DAYS[1:5], h >= 8 & h < 22, fifelse(d == "Friday", h >= 16 & h < 22, h >= 10 & h < 22))
OPEN_PUB <- function(d, h) d %chin% DAYS[1:5] & h >= 8 & h < 16; EVE_PUB <- function(d, h) d %chin% DAYS[1:5] & h >= 16 & h < 22
f <- EVH[layer == "full" & Mode %chin% c("Metro-only", "Multimodal") & grepl("^(nearest|random)_", anchor)]
f[, sector := sub("^.*_", "", anchor)][, open := fifelse(sector == "priv", OPEN_PRIV(day, hour), OPEN_PUB(day, hour))][, eve := sector == "pub" & EVE_PUB(day, hour)]
P16 <- f[, .(open_h = sum(open), win_open = sum(open & pct >= 50, na.rm = TRUE), eve_h = sum(eve), win_eve = sum(eve & pct >= 50, na.rm = TRUE), win_all = sum(pct >= 50, na.rm = TRUE),
             max_pct = max(pct, na.rm = TRUE), at = { i <- which.max(pct); sprintf("%s %d:00", substr(day[i], 1, 3), hour[i]) }), by = .(anchor, Mode, Init)]
setorderv(P16, c("anchor", "Mode", "Init"))
cat("\n(H6) PART b (full): hours with transit faster for most trips (50% or more), of the clinics' open hours (public: + the assumed evening shift), and the highest share\n")
PB <- P16[, .(target = anchor, mode = Mode, start = Init, open_hours = open_h, faster_open = win_open, evening_hours = eve_h, faster_evening = win_eve,
              faster_any_hour = win_all, highest_pct = sprintf("%.1f", max_pct), at)]
print(PB, row.names = FALSE)
cat("\n   the share faster (%) at a few hours (full):\n")
sh <- f[(day == "Tuesday" & hour %in% c(8L, 11L, 17L, 21L)) | (day == "Friday" & hour %in% c(8L, 20L)), .(anchor, Mode, Init, when = sprintf("%s %02d:00", substr(day, 1, 3), hour), pct)]
print(dcast(sh, anchor + Mode + Init ~ when, value.var = "pct", fun.aggregate = function(x) round(x, 1)), row.names = FALSE)
if (!TRY) {
  c3 <- EVH[day %chin% DAYS[1:5] & grepl("^random_", anchor) & Mode %chin% c("Metro-only", "Multimodal"), .(pct = mean(pct)), by = .(layer, anchor, Mode, Init, hour)]
  cat("\n   PART c: random targets, Sunday to Thursday, the mean share faster (%) by hour and layer (traffic / timetable / full), at 8 am, 11 am, 5 pm, 9 pm:\n")
  print(dcast(c3[hour %in% c(8L, 11L, 17L, 21L)], anchor + Mode + Init + hour ~ layer, value.var = "pct", fun.aggregate = function(x) round(x, 1)), row.names = FALSE) }

# ---------------- H7. written ----------------
fo <- function(x) outp("hour_of_week", sprintf("%s_s%d.%s", if (TRY) paste0(sub("[.].*$", "", x), "_try") else sub("[.].*$", "", x), SAMPLE, sub("^.*[.]", "", x)))
if (!TRY) { saveRDS(EVH, fo("hours.rds")); fwrite(EVH, fo("hours.csv")); fwrite(DG, fo("diag.csv")); fwrite(PB, fo("part_b.csv")); W <- c(fo("hours.rds"), fo("hours.csv"), fo("diag.csv"), fo("part_b.csv"))
} else { fwrite(EVH, fo("hours.csv")); fwrite(DG, fo("diag.csv")); W <- c(fo("hours.csv"), fo("diag.csv")) }
cat(sprintf("\nWritten (outputs/hour_of_week): %s. Run time %s.\n", paste(sprintf("%s %s", basename(W), vapply(W, md5_8, "")), collapse = ", "), el()))
