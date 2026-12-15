# 01_car_distances.R: the car distances of the model, on the final car network.
#
# What it computes (every distance by car road, and the straight lines beside them):
#   - every home of the sample to every dental facility (clinic) and back;
#   - every home and every clinic to every bus stop's drop-off point and every metro entrance's drop-off point, and back;
#   - for the 100 stops with two drop-off points (rapid-bus stops in the road's median, one on each side), the car distance to and
#     from each of the two (the stop's own car distance is the nearer one);
#   - each home's and each clinic's road join point (where its car trip starts) and every drop-off point as the car reaches it.
# These tables feed the route search (the car trip to the first stop, the trip by car alone), Table 1 and the appendix tables of
# distances; the step after this one (03_same_building.R) sets the drive between a home and a clinic in the same building to 0.
#
# How a car trip is measured:
#   - The network is OpenStreetMap's streets (data record, networks/car/), corrected by hand where the map was wrong: 25 street
#     pieces of four stretches mapped one-way are two-way (their numbers are listed below and checked), 73 pieces are added (the
#     added stretch of Abdulrahman Bin Owf at An Naseem and the hand corrections; car_extra_pieces.csv), and the access roads drawn
#     by hand for homes far from any mapped street are part of it (car_drawn_roads.csv), joined to each other where their ends touch
#     (split points: car_drawn_road_splits.csv). These are the 501 roads of the uniform sample: the Supplementary Appendix (Box 2, section
#     2.3) counts 513, and the other 12 serve only homes of the population-weighted sample, which are not shared. A street piece split by a joining road
#     keeps its own edge; the split points are
#     extra points on the piece, so a car may also leave or arrive there.
#   - A trip leaves its point's street piece forwards (or backwards on a two-way piece) to the piece's next point, and arrives at a
#     point of the destination's piece and drives forwards to the destination; on the same piece it is the direct drive.
#   - Roads closed to through traffic may be used only at a trip's start or end: the search runs on three copies of the network
#     (closed roads at the start, then open roads, then closed roads at the end).
#   - The route is the least counted length (each edge's length divided by its road class's weight); its real length is kept.
#   - Searches use dodgr's exact search (heap = "set"); every call asks for its first target twice, which makes every search
#     complete, so a distance never depends on which other points are searched in the same call.
#   - Homes are placed at their street join point (the nearest street piece to the home's road join); a home more than 400 m
#     from its street and nearer a drawn access road is placed on that road. Clinics are placed at the point of the nearest street
#     open to cars (not removed, not bus-only) nearest their building centre. Stops and metro entrances are reached at their
#     drop-off points (networks/car/car_end_points.csv).
#   - The straight lines run from the home's building point or the clinic's building centre to the stop's own point, the
#     entrance's own point or the clinic's building centre.
#
# Inputs (data record unless said otherwise):
#   networks/car/car_pieces.csv, car_extra_pieces.csv, car_edges.csv, car_drawn_roads.csv, car_drawn_road_splits.csv
#   networks/car/busway_list.csv and bus_named_ways.csv (the ways open to buses only)
#   networks/car/car_end_points.csv (the drop-off point of every stop and metro entrance)
#   points/homes_uniform_s1.csv and networks/car/home_road_joins_s1.csv (sample 1's homes and their road join points)
#   points/facility_centres.csv (the 766 clinics at their building centres)
#   Data/metro-stations-in-riyadh-by-metro-line-and-station-type-2024.geojson (this repository; the 94 station records)
# Outputs (output folder):
#   car_distances_before_same_building_s1.rds   every pair, by car and by straight line (decimetres; its 'about' says what each table is)
#   car_stop_ends_s1.rds                        road join points, drop-off points, and the car distances to and from each drop-off
#                                               point of the stops with two
# Run from the repository's top folder:
#   Rscript Code/01_car_distances.R 1                  (sample 1; about 25 minutes and several GB of memory)
#   Rscript Code/01_car_distances.R 1 --homes 200      (a test on 200 homes spread over the sample; every clinic, stop and entrance)
#   Rscript Code/01_car_distances.R 1 --shortest       (the shortest drives of the sensitivity analysis: every road weight 1, so each car
#                                                       route is the shortest by length; written to outputs/sensitivity/ as
#                                                       car_distances_shortest_before_same_building_s1.rds and car_stop_ends_shortest_s1.rds)
# Another sample of homes can be run with its number, from points/homes_s<n>.csv (id, x, y in UTM zone 38N) and
# networks/car/home_road_joins_s<n>.csv (sample, id, d_new, jx_new, jy_new: the distance to and the point of its street join).
source("Code/paths.R")
suppressMessages({ library(data.table); library(jsonlite); library(matrixStats) }); options(warn = 1, width = 250, scipen = 100)
ARGS <- commandArgs(trailingOnly = TRUE); SAMPLE <- if (length(ARGS) && !startsWith(ARGS[1], "--")) as.integer(ARGS[1]) else 1L
NHOMES <- if ("--homes" %in% ARGS) as.integer(ARGS[match("--homes", ARGS) + 1L]) else NA_integer_; stopifnot(!is.na(SAMPLE), is.na(NHOMES) || NHOMES >= 1L)
SHORTEST <- "--shortest" %in% ARGS   # every road weight 1: the sensitivity analysis's shortest drives
F_ALL <- if (SHORTEST) outp("sensitivity", sprintf("car_distances_shortest_before_same_building_s%d.rds", SAMPLE)) else outp(sprintf("car_distances_before_same_building_s%d.rds", SAMPLE))
F_SE <- if (SHORTEST) outp("sensitivity", sprintf("car_stop_ends_shortest_s%d.rds", SAMPLE)) else outp(sprintf("car_stop_ends_s%d.rds", SAMPLE))
F_HOMES <- if (SAMPLE == 1L) drec("points", "homes_uniform_s1.csv") else drec("points", sprintf("homes_s%d.csv", SAMPLE))
F_JOINS <- drec("networks", "car", sprintf("home_road_joins_s%d.csv", SAMPLE))
f0 <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
utm38 <- function(lat, lon) {   # latitude and longitude to UTM zone 38N, by the Krueger series
  a <- 6378137; f <- 1 / 298.257223563; k0 <- 0.9996; n <- f / (2 - f); A_ <- a / (1 + n) * (1 + n^2 / 4 + n^4 / 64)
  al <- c(n / 2 - 2 * n^2 / 3 + 5 * n^3 / 16, 13 * n^2 / 48 - 3 * n^3 / 5, 61 * n^3 / 240); e <- sqrt(f * (2 - f))
  phi <- lat * pi / 180; lam <- (lon - 45) * pi / 180; t <- sinh(atanh(sin(phi)) - e * atanh(e * sin(phi)))
  xi_ <- atan2(t, cos(lam)); eta_ <- atanh(sin(lam) / sqrt(1 + t * t)); xi <- xi_; eta <- eta_
  for (j in 1:3) { xi <- xi + al[j] * sin(2 * j * xi_) * cosh(2 * j * eta_); eta <- eta + al[j] * cos(2 * j * xi_) * sinh(2 * j * eta_) }
  list(x = 500000 + k0 * A_ * eta, y = k0 * A_ * xi) }
pseg_t <- function(px, py, x1, y1, x2, y2) { dx <- x2 - x1; dy <- y2 - y1; L2 <- dx * dx + dy * dy; t <- ((px - x1) * dx + (py - y1) * dy) / L2
  t[!is.finite(t)] <- 0; t <- pmin(1, pmax(0, t)); list(t = t, d = sqrt((x1 + t * dx - px)^2 + (y1 + t * dy - py)^2)) }
pseg <- function(px, py, x1, y1, x2, y2) pseg_t(px, py, x1, y1, x2, y2)$d
STEP <- "start"; CELLS <- 8e6
T0 <- Sys.time()
cat("01_car_distances.R sample", SAMPLE, if (!is.na(NHOMES)) sprintf("(test: %d homes)", NHOMES), if (SHORTEST) "--shortest (every road weight 1)", "run at", format(T0), "\n")

run <- function() {
  suppressMessages(library(dodgr)); dodgr_cache_off(); RcppParallel::setThreadOptions(numThreads = 10)
  cat("dodgr", as.character(packageVersion("dodgr")), "; exact search heap = \"set\"; 10 threads; cells per call", f0(CELLS), "\n")
  # ---------------- pieces, drawn roads, bus-only ways ----------------
  STEP <<- "pieces"
  PC <- fread(need(drec("networks", "car", "car_pieces.csv"), "1247f004"), colClasses = list(character = "way")); setnames(PC, "by", "byy")
  stopifnot(nrow(PC) == 496746, identical(PC$i, seq_len(nrow(PC)) - 1L))
  # the corrections: the 25 street pieces of four stretches mapped one-way are two-way in the pieces file (and in the edges)
  flip <- c(232418:232437, 306801L, 408684:408686, 487018L); stopifnot(length(flip) == 25L, all(PC$oneway[flip + 1L] == 0L))
  cat(sprintf("street pieces of four stretches mapped one-way, two-way in the network: %d: %s\n", length(flip), paste(flip, collapse = " ")))
  XP <- fread(need(drec("networks", "car", "car_extra_pieces.csv"), "1a8de8b4"), colClasses = list(character = "way")); setnames(XP, "by", "byy")
  stopifnot(identical(XP$i, 496746L + 0:72))
  cat(sprintf("extra pieces %d (the An Naseem stretch's 6, then the hand corrections' %d, %.1f m)\n", nrow(XP), nrow(XP) - 6L, sum(XP$m[-(1:6)])))
  BUS115 <- fread(need(drec("networks", "car", "busway_list.csv"), "aa000b67"), colClasses = list(character = "way"))[final == "bus-only", way]
  BUSN <- fread(need(drec("networks", "car", "bus_named_ways.csv"), "f37d5585"), colClasses = list(character = "way"))[decision == "bus-only", way]
  stopifnot(length(unique(BUS115)) == 115, length(unique(BUSN)) == 19); PC[, busonly := way %in% c(BUS115, BUSN)]
  RD <- fread(need(drec("networks", "car", "car_drawn_roads.csv"), "295e0978"))
  DSX <- fread(need(drec("networks", "car", "car_drawn_road_splits.csv"), "d94daeea"))   # the split points on drawn roads where another drawn road's end touches them
  stopifnot(identical(names(DSX), c("j", "X", "s", "x", "y", "L")), all(DSX$j %in% RD$j), !anyDuplicated(DSX$X), all(DSX$s > 0), all(DSX$s < DSX$L))
  RD[, len := sqrt((x2 - x1)^2 + (y2 - y1)^2)]; RD[, cum0 := cumsum(len) - len, by = j]; RDL <- RD[, .(L = sum(len), E0 = E0[1], E1 = E1[1]), by = j]
  # ---------------- nearest piece (grid index) ----------------
  CELL <- 250
  gx0 <- floor(pmin(PC$ax, PC$bx) / CELL); gx1 <- floor(pmax(PC$ax, PC$bx) / CELL); gy0 <- floor(pmin(PC$ay, PC$byy) / CELL); gy1 <- floor(pmax(PC$ay, PC$byy) / CELL)
  nx <- gx1 - gx0 + 1; nc <- nx * (gy1 - gy0 + 1); cc <- sequence(nc) - 1
  GENV <- list2env(split(rep(PC$i, nc), paste(rep(gx0, nc) + cc %% rep(nx, nc), rep(gy0, nc) + cc %/% rep(nx, nc))), envir = new.env(hash = TRUE, size = 500000L))
  rm(gx0, gx1, gy0, gy1, nx, nc, cc)
  nearest_piece <- function(x, y, ok) {
    cx <- floor(x / CELL); cy <- floor(y / CELL)
    for (k in 1:60) { keys <- paste(rep((cx - k):(cx + k), times = 2 * k + 1), rep((cy - k):(cy + k), each = 2 * k + 1))
      c <- sort(unique(unlist(mget(keys, envir = GENV, ifnotfound = list(NULL)), use.names = FALSE))); c <- c[ok[c + 1]]
      if (length(c)) { d <- pseg(x, y, PC$ax[c + 1], PC$ay[c + 1], PC$bx[c + 1], PC$byy[c + 1]); m <- which.min(d); if (d[m] <= k * CELL) return(c(c[m], d[m])) } }
    c(NA_real_, NA_real_) }
  ok_any <- rep(TRUE, nrow(PC)); ok_car <- PC$removed == 0 & !PC$busonly
  on_piece <- function(PCX, pid, x, y) { ix <- match(pid, PCX$i); stopifnot(!anyNA(ix)); r <- PCX[ix]; z <- pseg_t(x, y, r$ax, r$ay, r$bx, r$byy); z$t * r$m }   # metres from the piece's start
  pt_on_piece <- function(PCX, pid, x, y) { ix <- match(pid, PCX$i); stopifnot(!anyNA(ix)); r <- PCX[ix]; z <- pseg_t(x, y, r$ax, r$ay, r$bx, r$byy)   # the point itself
    list(x = r$ax + z$t * (r$bx - r$ax), y = r$ay + z$t * (r$byy - r$ay)) }

  # ---------------- homes, with their position on the street piece or drawn road ----------------
  place_homes <- function(H, J) {
    n <- nrow(H); via <- rep("street", n); piece <- rep(NA_integer_, n); road <- rep(NA_integer_, n); rrow <- rep(NA_integer_, n)
    dn <- as.numeric(J$d_new); jx <- as.numeric(J$jx_new); jy <- as.numeric(J$jy_new)
    for (h in seq_len(n)) { p <- nearest_piece(jx[h], jy[h], ok_any); piece[h] <- p[1]
      if (dn[h] > 400) { dr <- pseg(H$x[h], H$y[h], RD$x1, RD$y1, RD$x2, RD$y2); mr <- which.min(dr)   # far from its street: a drawn road nearer than the street
        if (dn[h] > dr[mr]) { via[h] <- "drawn road"; road[h] <- RD$j[mr]; rrow[h] <- mr } } }
    P <- data.table(id = H$id, x = H$x, y = H$y, via, piece, road, s = NA_real_, rx = NA_real_, ry = NA_real_)   # rx, ry: the road join point
    k <- via == "street"; P$s[k] <- on_piece(PC, piece[k], jx[k], jy[k]); q <- pt_on_piece(PC, piece[k], jx[k], jy[k]); P$rx[k] <- q$x; P$ry[k] <- q$y
    k <- via == "drawn road"; z <- pseg_t(H$x[k], H$y[k], RD$x1[rrow[k]], RD$y1[rrow[k]], RD$x2[rrow[k]], RD$y2[rrow[k]]); P$s[k] <- RD$cum0[rrow[k]] + z$t * RD$len[rrow[k]]
    P$rx[k] <- RD$x1[rrow[k]] + z$t * (RD$x2[rrow[k]] - RD$x1[rrow[k]]); P$ry[k] <- RD$y1[rrow[k]] + z$t * (RD$y2[rrow[k]] - RD$y1[rrow[k]])
    stopifnot(!anyNA(P$rx), !anyNA(P$ry))
    P }
  STEP <<- "homes"
  H <- fread(need(F_HOMES, if (SAMPLE == 1L) "2609d250"), colClasses = c(id = "character"))
  J <- fread(need(F_JOINS, if (SAMPLE == 1L) "53faf51c"), colClasses = "character")[sample == as.character(SAMPLE)]; J <- J[match(H$id, id)]; stopifnot(!anyNA(J$d_new))
  if (!is.na(NHOMES)) { keep <- unique(round(seq(1, nrow(H), length.out = min(NHOMES, nrow(H))))); H <- H[keep]; J <- J[keep] }   # a test on part of the homes
  HP <- place_homes(H, J)
  cat(sprintf("sample %d homes %s: street %s, drawn road %s\n", SAMPLE, f0(nrow(HP)), f0(sum(HP$via == "street")), f0(sum(HP$via == "drawn road"))))
  # ---------------- clinics, stops, stations, end points ----------------
  STEP <<- "clinics, stops, stations"
  FC <- fread(need(drec("points", "facility_centres.csv"), "cf5353ce")); stopifnot(nrow(FC) == 766)
  FC$piece <- vapply(seq_len(nrow(FC)), function(k) nearest_piece(FC$centre_x[k], FC$centre_y[k], ok_car)[1], 0); FC$s <- on_piece(PC, FC$piece, FC$centre_x, FC$centre_y)
  q <- pt_on_piece(PC, FC$piece, FC$centre_x, FC$centre_y); FC$rx <- q$x; FC$ry <- q$y   # the clinic's road join point
  rm(GENV, H, J); invisible(gc())   # the grid index and the home files are not needed again
  CEP <- fread(need(drec("networks", "car", "car_end_points.csv"), "01c3643d"), colClasses = list(character = c("code", "end_piece", "before_piece")))
  stopifnot(nrow(CEP) == 2996)
  ST <- unique(CEP[kind != "metro entrance", .(code, kind, name, slat = stop_lat, slon = stop_lon)]); stopifnot(nrow(ST) == 2624, !anyDuplicated(ST$code))
  u <- utm38(ST$slat, ST$slon); ST[, `:=`(x = u$x, y = u$y)]
  sj <- fromJSON(need(dat("metro-stations-in-riyadh-by-metro-line-and-station-type-2024.geojson"), "dc96595e"), simplifyVector = FALSE)$features
  MS <- data.table(name = vapply(sj, function(z) z$properties$metrostationname, ""), lon = vapply(sj, function(z) as.numeric(z$geometry$coordinates[[1]]), 0),
                   lat = vapply(sj, function(z) as.numeric(z$geometry$coordinates[[2]]), 0)); stopifnot(nrow(MS) == 94)
  u <- utm38(MS$lat, MS$lon); MS[, `:=`(x = u$x, y = u$y)]
  EN <- CEP[kind == "metro entrance", .(code, name, station, lat = stop_lat, lon = stop_lon)]; stopifnot(nrow(EN) == 272, !anyDuplicated(EN$code))
  u <- utm38(EN$lat, EN$lon); EN[, `:=`(x = u$x, y = u$y)]
  EP <- CEP[!is.na(end_lat) | !is.na(before_lat)]; stopifnot(nrow(EP) == 2990, all(!is.na(EP$end_lat) & !is.na(EP$before_lat)))
  EP[, ep := .I]; EP[, grp := ifelse(kind == "metro entrance", paste("station", station), paste("stop", code))]
  stopifnot(setequal(unique(EP[kind == "metro entrance", station]), MS$name))
  EP[, end_i := as.integer(end_piece)]
  PCA <- rbind(PC[, .(i, a, b, ax, ay, bx, byy, m, oneway)], XP[, .(i, a, b, ax, ay, bx, byy, m, oneway)])
  u <- utm38(EP$end_lat, EP$end_lon); EP[, end_s := on_piece(PCA, end_i, u$x, u$y)]
  q <- pt_on_piece(PCA, EP$end_i, u$x, u$y); EP[, `:=`(ex = q$x, ey = q$y, e_gap = sqrt((q$x - u$x)^2 + (q$y - u$y)^2))]   # the drop-off point as the car reaches it
  nn <- function(px, py, qx, qy) vapply(seq_along(px), function(k) which.min((qx - px[k])^2 + (qy - py[k])^2), 0L)
  HP[, stop_code := ST$code[nn(x, y, ST$x, ST$y)]]; HP[, station := MS$name[nn(x, y, MS$x, MS$y)]]   # the stop and station nearest in a straight line
  FC[, stop_code := ST$code[nn(centre_x, centre_y, ST$x, ST$y)]]; FC[, station := MS$name[nn(centre_x, centre_y, MS$x, MS$y)]]
  HP[, sgrp := paste("stop", stop_code)]; HP[, mgrp := paste("station", station)]; FC[, sgrp := paste("stop", stop_code)]; FC[, mgrp := paste("station", station)]
  HJ <- HP[, .(id, via, rx, ry)]   # every home's road join point
  cat(sprintf("points: homes %s; clinics %d; stops %d (BRT %d); stations %d; drop-off points %s\n",
              f0(nrow(HP)), nrow(FC), nrow(ST), sum(ST$kind == "BRT stop"), nrow(MS), f0(nrow(EP))))

  # ---------------- the network: graph, split points, options, searches ----------------
  results <- list()
  STEP <<- "network"
  EPX <- EP   # every drop-off point is searched
  E <- fread(need(drec("networks", "car", "car_edges.csv"), "9294f873")); CLE <- E$closed == 1
  DSPL <- DSX[, .(j, X, s)]   # split points on drawn roads, for the homes on them
  stopifnot(all(DSPL$X %in% E$from), all(DSPL$X %in% E$to), !anyDuplicated(DSPL$X))
  cat(sprintf("   split points on drawn roads %s; homes on a road with one: %s\n", f0(nrow(DSPL)), f0(sum(HP$via != "street" & HP$road %in% DSPL$j))))
  cat(sprintf("\nNETWORK: car_edges.csv (%s directed edges, %s closed)\n", f0(nrow(E)), f0(sum(CLE))))
  # each piece's own edge, each way it may be driven: the street (or added) edge between its two points with its length (0.01 m)
  SFE <- E[, .(from, to, d, kind, k = .I)][kind %in% c("street", "fix")]
  PCX <- PCA[, .(i, a, b, m, oneway)]
  own_edge <- function(P, x, y) { Z <- merge(P[, .(i, x = get(x), y = get(y), m)], SFE, by.x = c("x", "y"), by.y = c("from", "to"), allow.cartesian = TRUE)[abs(d - m) < 0.01]
    setorder(Z, i, k); Z[, .(k = k[which.min(abs(d - m))], n = .N), by = i] }
  FW <- own_edge(PCX, "a", "b"); BW <- own_edge(PCX[oneway == 0], "b", "a")
  PCX[, kab := FW$k[match(i, FW$i)]]; PCX[, kba := BW$k[match(i, BW$i)]]
  used_i <- unique(c(HP$piece[HP$via == "street"], FC$piece, EPX$end_i))
  stopifnot(!anyNA(PCX$kab[match(used_i, PCX$i)]), all(PCX[match(used_i, i)][oneway == 0, !is.na(kba)]))
  cat(sprintf("   pieces with a second edge of the same points and length (another way drawn alike): %d; in use %d\n", sum(FW$n > 1) + sum(BW$n > 1),
              sum(FW$n[match(used_i, FW$i)] > 1, na.rm = TRUE)))
  PCX[, `:=`(cab = CLE[kab], cba = CLE[kba])]
  # split points: a new point X (id >= n0) with street edges u -> X and X -> v whose lengths add up to a piece's length
  n0 <- min(RD$E0) + 2L * uniqueN(RD$j); stopifnot(n0 == 398776L)
  SE <- SFE[kind == "street"]
  IN <- SE[to >= n0 & from < n0, .(u = from, X = to, d1 = d, k1 = k)]; OUT <- SE[from >= n0 & to < n0, .(X = from, v = to, d2 = d, k2 = k)]
  SP <- merge(IN, OUT, by = "X", allow.cartesian = TRUE)[u != v]
  PK <- PCX[, .(i, a, b, m, oneway)]
  SPF <- merge(SP, PK, by.x = c("u", "v"), by.y = c("a", "b"), allow.cartesian = TRUE)[abs(m - d1 - d2) < 0.01, .(i, X, sX = d1, k_in = k1, k_out = k2)]
  SPB <- merge(SP, PK[oneway == 0], by.x = c("v", "u"), by.y = c("a", "b"), allow.cartesian = TRUE)[abs(m - d1 - d2) < 0.01, .(i, X, k_in = k1, k_out = k2)]
  stopifnot(!anyDuplicated(SPF$X), !anyDuplicated(SPB$X), all(paste(SPB$i, SPB$X) %in% paste(SPF$i, SPF$X)))
  SPL <- merge(SPF[, .(i, X, sX, cl_aX = CLE[k_in], cl_Xb = CLE[k_out])], SPB[, .(i, X, cl_bX = CLE[k_in], cl_Xa = CLE[k_out])], by = c("i", "X"), all.x = TRUE)
  cat(sprintf("   street pieces split by a joining road: %s (split points %s; new points with street edges %s)\n", f0(uniqueN(SPL$i)), f0(nrow(SPL)), f0(uniqueN(c(IN$X, OUT$X)))))
  DRW <- E[, .(from, to, kind, k = .I)][kind == "drawn"]; dcl <- function(a, b) CLE[DRW$k[match(paste(a, b), paste(DRW$from, DRW$to))]]
  g <- data.frame(from_id = as.character(E$from), to_id = as.character(E$to), d = E$d, d_weighted = if (SHORTEST) E$d else E$d / E$wt, stringsAsFactors = FALSE)
  o <- g[!CLE, ]; k <- g[CLE, ]; rm(g)
  mk <- function(x, a, b) { if (!nrow(x)) return(x); x$from_id <- paste0(x$from_id, "#", a); x$to_id <- paste0(x$to_id, "#", b); x }
  gP <- rbind(mk(o, 1, 2), mk(o, 2, 2), mk(k, 1, 1), mk(k, 2, 3), mk(k, 3, 3)); gP$edge_id <- seq_len(nrow(gP)); rm(o, k)   # the three phases
  VID <- unique(c(gP$from_id, gP$to_id))
  cat(sprintf("   three-phase graph: %s edges, %s phased points\n", f0(nrow(gP)), f0(length(VID))))
  # options of points on street pieces: leaving (pt, node, ph, m) and arriving (pt, node, mp, m)
  piece_opts <- function(pt, pid, s) {
    ix <- match(pid, PCX$i); stopifnot(!anyNA(ix)); B <- data.table(pt, i = pid, s); B <- cbind(B, PCX[ix, .(a, b, m, oneway, cab, cba)])
    LV <- rbind(B[, .(pt, node = b, ph = ifelse(cab, 1L, 2L), m = m - s)], B[oneway == 0, .(pt, node = a, ph = ifelse(cba, 1L, 2L), m = s)])
    AR <- rbind(B[, .(pt, node = a, mp = ifelse(cab, 3L, 2L), m = s)], B[oneway == 0, .(pt, node = b, mp = ifelse(cba, 3L, 2L), m = m - s)])
    S2 <- merge(B[, .(pt, i, s, oneway)], SPL, by = "i", allow.cartesian = TRUE)
    if (nrow(S2)) {
      LV <- rbind(LV, S2[sX >= s, .(pt, node = X, ph = ifelse(cl_aX, 1L, 2L), m = sX - s)], S2[oneway == 0 & sX < s, .(pt, node = X, ph = ifelse(cl_bX, 1L, 2L), m = s - sX)])
      AR <- rbind(AR, S2[sX <= s, .(pt, node = X, mp = ifelse(cl_Xb, 3L, 2L), m = s - sX)], S2[oneway == 0 & sX >= s, .(pt, node = X, mp = ifelse(cl_Xa, 3L, 2L), m = sX - s)]) }
    list(LV = LV, AR = AR) }
  road_opts <- function(pt, j, s) {   # drawn roads: two-way, joined at their two ends and at their split points (closed flags as their edges carry them)
    B <- data.table(pt, j, s, L = RDL$L[match(j, RDL$j)], E0 = RDL$E0[match(j, RDL$j)], E1 = RDL$E1[match(j, RDL$j)])
    B[, `:=`(c01 = dcl(E0, E1), c10 = dcl(E1, E0))]; stopifnot(!anyNA(B$c01), !anyNA(B$c10))
    LV <- rbind(B[, .(pt, node = E1, ph = ifelse(c01, 1L, 2L), m = L - s)], B[, .(pt, node = E0, ph = ifelse(c10, 1L, 2L), m = s)])
    AR <- rbind(B[, .(pt, node = E0, mp = ifelse(c01, 3L, 2L), m = s)], B[, .(pt, node = E1, mp = ifelse(c10, 3L, 2L), m = L - s)])
    S2 <- merge(B[, .(pt, j, s, c01, c10)], DSPL[, .(j, X, sX = s)], by = "j", allow.cartesian = TRUE)   # the road's split points, as a street piece's
    if (nrow(S2)) {
      LV <- rbind(LV, S2[sX >= s, .(pt, node = X, ph = ifelse(c01, 1L, 2L), m = sX - s)], S2[sX < s, .(pt, node = X, ph = ifelse(c10, 1L, 2L), m = s - sX)])
      AR <- rbind(AR, S2[sX <= s, .(pt, node = X, mp = ifelse(c01, 3L, 2L), m = s - sX)], S2[sX > s, .(pt, node = X, mp = ifelse(c10, 3L, 2L), m = sX - s)]) }
    list(LV = LV, AR = AR) }
  # every point of this run: homes (h), clinics (c), end points (e)
  hs <- HP$via == "street"; ho1 <- piece_opts(which(hs), HP$piece[hs], HP$s[hs]); ho2 <- road_opts(which(!hs), HP$road[!hs], HP$s[!hs])
  HO <- list(LV = rbind(ho1$LV, ho2$LV), AR = rbind(ho1$AR, ho2$AR)); rm(ho1, ho2)
  CO <- piece_opts(seq_len(nrow(FC)), FC$piece, FC$s)
  EO <- piece_opts(EPX$ep, EPX$end_i, EPX$end_s)
  addsrc <- function(Z) { L <- copy(Z$LV); L[, src := paste0(node, "#", ph)]; Z$LV <- L[src %in% VID]; Z }
  HO <- addsrc(HO); CO <- addsrc(CO); EO <- addsrc(EO)
  rm(SFE, SE, IN, OUT, SP, SPF, SPB, PK, FW, BW, DRW, E); invisible(gc())
  cat(sprintf("   options: homes %s leaving, %s arriving; clinics %s, %s; end points %s, %s; homes with no way to leave %d, to arrive %d\n",
              f0(nrow(HO$LV)), f0(nrow(HO$AR)), f0(nrow(CO$LV)), f0(nrow(CO$AR)), f0(nrow(EO$LV)), f0(nrow(EO$AR)),
              sum(!seq_len(nrow(HP)) %in% HO$LV$pt), sum(!seq_len(nrow(HP)) %in% HO$AR$pt)))
  piece_of <- list(h = ifelse(hs, HP$piece, -1 - HP$road), c = FC$piece, e = EPX$end_i)
  pos_of <- list(h = HP$s, c = FC$s, e = EPX$end_s)
  ow_of <- function(i) PCX$oneway[match(i, PCX$i)]
  # the arriving phased columns of a set of arriving options
  ar_cols <- function(AR) { out <- unique(unlist(lapply(1:3, function(p) paste0(AR$node[AR$mp >= p], "#", p)))); intersect(out, VID) }
  # distances from a block of origin points to destination points: M (rows: leaving names; columns: phased arriving names)
  od <- function(M, LV, AR, no, nd, oi, di) {   # LV, AR: options with pt renumbered 1..no and 1..nd; returns no x nd (Inf: no route)
    LV <- LV[src %in% rownames(M)]; out <- matrix(Inf, no, nd); if (!nrow(LV) || !nrow(AR)) return(out)
    r <- match(LV$src, rownames(M)); c1 <- match(paste0(AR$node, "#1"), colnames(M)); c2 <- match(paste0(AR$node, "#2"), colnames(M)); c3 <- match(paste0(AR$node, "#3"), colnames(M)); c3[AR$mp < 3] <- NA
    NET <- pmin(M[r, c1, drop = FALSE], M[r, c2, drop = FALSE], M[r, c3, drop = FALSE], na.rm = TRUE); NET[is.na(NET)] <- Inf
    TOT <- NET + LV$m; TOT <- TOT + rep(AR$m, each = nrow(TOT)); rm(NET)
    RO <- split(seq_len(nrow(LV)), LV$pt); kr <- max(lengths(RO)); IR <- vapply(1:kr, function(q) vapply(RO, function(v) if (length(v) >= q) v[q] else NA_integer_, 0L), integer(length(RO)))
    if (!is.matrix(IR)) IR <- matrix(IR, nrow = length(RO))
    A1 <- TOT[IR[, 1], , drop = FALSE]; if (kr > 1) for (q in 2:kr) { x <- TOT[IR[, q], , drop = FALSE]; x[is.na(x)] <- Inf; A1 <- pmin(A1, x) }
    CO_ <- split(seq_len(nrow(AR)), AR$pt); kc <- max(lengths(CO_)); IC <- vapply(1:kc, function(q) vapply(CO_, function(v) if (length(v) >= q) v[q] else NA_integer_, 0L), integer(length(CO_)))
    if (!is.matrix(IC)) IC <- matrix(IC, nrow = length(CO_))
    A2 <- A1[, IC[, 1], drop = FALSE]; if (kc > 1) for (q in 2:kc) { x <- A1[, IC[, q], drop = FALSE]; x[is.na(x)] <- Inf; A2 <- pmin(A2, x) }
    out[as.integer(names(RO)), as.integer(names(CO_))] <- A2
    # the direct drive on the same piece (oi, di: the points' pieces and positions; one-way pieces forwards only)
    po <- oi$piece; pd <- di$piece; same <- which(outer(po, pd, "==") & outer(po >= 0, pd >= 0, "&"), arr.ind = TRUE)
    if (nrow(same)) { so <- oi$s[same[, 1]]; sd <- di$s[same[, 2]]; ow <- ow_of(po[same[, 1]])
      dirv <- ifelse(sd >= so, sd - so, ifelse(ow == 0, so - sd, Inf)); out[same] <- pmin(out[same], dirv) }
    out }
  renum <- function(X, keep) { Y <- X[pt %in% keep]; Y[, pt := match(pt, keep)]; Y }
  dists <- function(from, to) dodgr_dists(gP, from = from, to = c(to, to[1]), heap = "set")   # the first target asked twice (complete searches); match() reads the first
  # every stop end and every entrance end with a car end
  SG <- sort(unique(EPX$grp[startsWith(EPX$grp, "stop ")])); GS <- split(seq_len(nrow(EPX)), factor(EPX$grp, levels = SG))
  MEI <- which(startsWith(EPX$grp, "station ")); stopifnot(length(SG) == nrow(ST), all(lengths(GS) >= 1L), length(MEI) == 266L)
  EAR <- renum(EO$AR, EPX$ep); eall <- list(piece = piece_of$e, s = pos_of$e)
  gmin <- function(D, G) { out <- matrix(Inf, nrow(D), length(G)); for (q in seq_along(G)) { ix <- G[[q]]; out[, q] <- if (length(ix) == 1L) D[, ix] else rowMins(D[, ix, drop = FALSE]) }; out }
  toint <- function(x) { y <- round(x * 10); y[!is.finite(y)] <- NA; storage.mode(y) <- "integer"; y }   # decimetres; NA: no route
  HSall <- matrix(NA_integer_, nrow(HP), length(SG)); SHall <- matrix(NA_integer_, length(SG), nrow(HP))   # homes to every stop; every stop to the homes
  HEall <- matrix(NA_integer_, nrow(HP), length(MEI)); EHall <- matrix(NA_integer_, length(MEI), nrow(HP))   # the same for every entrance end
  CSall <- matrix(NA_integer_, nrow(FC), length(SG)); SCall <- matrix(NA_integer_, length(SG), nrow(FC)); CEall <- matrix(NA_integer_, nrow(FC), length(MEI)); ECall <- matrix(NA_integer_, length(MEI), nrow(FC))
  # each drop-off point of the stops with two (rows of EPX, in the order of SG)
  TWO <- unlist(GS[lengths(GS) >= 2L], use.names = FALSE); stopifnot(all(lengths(GS) <= 2L), length(TWO) == 200L)
  HTW <- matrix(NA_integer_, nrow(HP), length(TWO)); TWH <- matrix(NA_integer_, length(TWO), nrow(HP)); CTW <- matrix(NA_integer_, nrow(FC), length(TWO)); TWC <- matrix(NA_integer_, length(TWO), nrow(FC))
  cat(sprintf("   every drop-off point searched (%s stop ends of %s stops; %d entrance ends of %d stations)\n", f0(nrow(EPX) - length(MEI)), f0(length(SG)), length(MEI), uniqueN(EPX$station[MEI])))
  # ---- forward: homes to every clinic, to their stop's ends and to their station's entrance ends, and to every drop-off point ----
  STEP <<- "forward"
  TGT <- ar_cols(rbind(CO$AR, EO$AR)); per <- max(20L, floor(CELLS / length(TGT)))
  ord <- order(vapply(split(HO$LV$src, HO$LV$pt), `[`, "", 1)[as.character(seq_len(nrow(HP)))], na.last = TRUE)
  HC <- matrix(Inf, nrow(HP), nrow(FC)); HS <- rep(Inf, nrow(HP)); HM <- rep(Inf, nrow(HP)); t0 <- Sys.time(); nsrc <- 0
  blocks <- split(ord, ceiling(seq_along(ord) / max(1L, floor(per / 1.3))))
  for (b in seq_along(blocks)) {
    bk <- blocks[[b]]
    if (b %% 5 == 0) cat(sprintf("      forward: call %d of %d, %.1f min\n", b, length(blocks), as.numeric(Sys.time() - t0, units = "mins")))
    src <- unique(HO$LV[pt %in% bk, src]); if (!length(src)) next; nsrc <- nsrc + length(src); M <- dists(src, TGT)
    oi <- list(piece = piece_of$h[bk], s = pos_of$h[bk])
    HC[bk, ] <- od(M, renum(HO$LV, bk), renum(CO$AR, seq_len(nrow(FC))), length(bk), nrow(FC), oi, list(piece = piece_of$c, s = pos_of$c))
    eps <- EPX[grp %in% c(HP$sgrp[bk], HP$mgrp[bk]), ep]; eloc <- match(eps, EPX$ep)
    DE <- od(M, renum(HO$LV, bk), renum(EO$AR, eps), length(bk), length(eps), oi, list(piece = piece_of$e[eloc], s = pos_of$e[eloc]))
    g_e <- EPX$grp[eloc]
    HS[bk] <- vapply(seq_along(bk), function(q) min(DE[q, g_e == HP$sgrp[bk[q]]], Inf), 0); HM[bk] <- vapply(seq_along(bk), function(q) min(DE[q, g_e == HP$mgrp[bk[q]]], Inf), 0)
    DA <- od(M, renum(HO$LV, bk), EAR, length(bk), nrow(EPX), oi, eall); HSall[bk, ] <- toint(gmin(DA, GS)); HEall[bk, ] <- toint(DA[, MEI, drop = FALSE])
    HTW[bk, ] <- toint(DA[, TWO, drop = FALSE]); rm(DA)
    rm(M, DE); invisible(gc()) }
  cat(sprintf("   forward (homes to clinics, stops, stations): %s sources in %d calls, %.1f min\n", f0(nsrc), length(blocks), as.numeric(Sys.time() - t0, units = "mins")))
  # ---- back: clinics to every home; end points to the homes and clinics; clinics to their stop's and station's ends ----
  STEP <<- "back"
  TGT <- ar_cols(rbind(HO$AR, CO$AR, EO$AR)); per <- max(10L, floor(CELLS / length(TGT)))
  CH <- matrix(Inf, nrow(FC), nrow(HP)); SH <- rep(Inf, nrow(HP)); MH <- rep(Inf, nrow(HP)); CS <- rep(Inf, nrow(FC)); CM <- rep(Inf, nrow(FC)); SC <- rep(Inf, nrow(FC)); MC <- rep(Inf, nrow(FC))
  t0 <- Sys.time(); nsrc <- 0; ncall <- 0
  cb <- split(seq_len(nrow(FC)), ceiling(seq_len(nrow(FC)) / max(1L, floor(per / 1.5))))
  for (bk in cb) {
    src <- unique(CO$LV[pt %in% bk, src]); if (!length(src)) next; nsrc <- nsrc + length(src); ncall <- ncall + 1; M <- dists(src, TGT)
    oi <- list(piece = piece_of$c[bk], s = pos_of$c[bk])
    CH[bk, ] <- od(M, renum(CO$LV, bk), renum(HO$AR, seq_len(nrow(HP))), length(bk), nrow(HP), oi, list(piece = piece_of$h, s = pos_of$h))
    eps <- EPX[grp %in% c(FC$sgrp[bk], FC$mgrp[bk]), ep]; eloc <- match(eps, EPX$ep)
    DE <- od(M, renum(CO$LV, bk), renum(EO$AR, eps), length(bk), length(eps), oi, list(piece = piece_of$e[eloc], s = pos_of$e[eloc])); g_e <- EPX$grp[eloc]
    CS[bk] <- vapply(seq_along(bk), function(q) min(DE[q, g_e == FC$sgrp[bk[q]]], Inf), 0); CM[bk] <- vapply(seq_along(bk), function(q) min(DE[q, g_e == FC$mgrp[bk[q]]], Inf), 0)
    DA <- od(M, renum(CO$LV, bk), EAR, length(bk), nrow(EPX), oi, eall); CSall[bk, ] <- toint(gmin(DA, GS)); CEall[bk, ] <- toint(DA[, MEI, drop = FALSE])
    CTW[bk, ] <- toint(DA[, TWO, drop = FALSE]); rm(DA)
    rm(M, DE); invisible(gc()) }
  GR <- split(seq_len(nrow(EPX)), EPX$grp); gsz <- vapply(GR, function(v) length(unique(EO$LV[pt %in% EPX$ep[v], src])), 0L)
  gb <- list(); cur <- integer(0); tot <- 0
  for (gname in names(GR)) { if (tot + gsz[gname] > per && length(cur)) { gb[[length(gb) + 1]] <- cur; cur <- integer(0); tot <- 0 }; cur <- c(cur, GR[[gname]]); tot <- tot + gsz[gname] }
  if (length(cur)) gb[[length(gb) + 1]] <- cur
  cat(sprintf("      back: clinics done (%d calls), %.1f min; end points next (%d calls)\n", ncall, as.numeric(Sys.time() - t0, units = "mins"), length(gb)))
  for (bk in gb) {
    eps <- EPX$ep[bk]; src <- unique(EO$LV[pt %in% eps, src]); if (!length(src)) next; nsrc <- nsrc + length(src); ncall <- ncall + 1; M <- dists(src, TGT)
    grs <- unique(EPX$grp[bk]); hh <- which(HP$sgrp %in% grs | HP$mgrp %in% grs); cc <- which(FC$sgrp %in% grs | FC$mgrp %in% grs)
    oi <- list(piece = piece_of$e[bk], s = pos_of$e[bk]); g_e <- EPX$grp[bk]
    if (length(hh)) { DH <- od(M, renum(EO$LV, eps), renum(HO$AR, hh), length(eps), length(hh), oi, list(piece = piece_of$h[hh], s = pos_of$h[hh]))
      SH[hh] <- pmin(SH[hh], vapply(seq_along(hh), function(q) min(DH[g_e == HP$sgrp[hh[q]], q], Inf), 0))
      MH[hh] <- pmin(MH[hh], vapply(seq_along(hh), function(q) min(DH[g_e == HP$mgrp[hh[q]], q], Inf), 0)) }
    if (length(cc)) { DC <- od(M, renum(EO$LV, eps), renum(CO$AR, cc), length(eps), length(cc), oi, list(piece = piece_of$c[cc], s = pos_of$c[cc]))
      SC[cc] <- pmin(SC[cc], vapply(seq_along(cc), function(q) min(DC[g_e == FC$sgrp[cc[q]], q], Inf), 0))
      MC[cc] <- pmin(MC[cc], vapply(seq_along(cc), function(q) min(DC[g_e == FC$mgrp[cc[q]], q], Inf), 0)) }
    lg <- split(seq_along(bk), EPX$grp[bk]); sl <- names(lg)[startsWith(names(lg), "stop ")]
    DH <- od(M, renum(EO$LV, eps), renum(HO$AR, seq_len(nrow(HP))), length(eps), nrow(HP), oi, list(piece = piece_of$h, s = pos_of$h))
    DC <- od(M, renum(EO$LV, eps), renum(CO$AR, seq_len(nrow(FC))), length(eps), nrow(FC), oi, list(piece = piece_of$c, s = pos_of$c))
    for (g in sl) { ix <- lg[[g]]; gi <- match(g, SG)
      SHall[gi, ] <- toint(if (length(ix) == 1L) DH[ix, ] else colMins(DH[ix, , drop = FALSE])); SCall[gi, ] <- toint(if (length(ix) == 1L) DC[ix, ] else colMins(DC[ix, , drop = FALSE])) }
    mi <- match(bk, MEI); k <- which(!is.na(mi)); if (length(k)) { EHall[mi[k], ] <- toint(DH[k, , drop = FALSE]); ECall[mi[k], ] <- toint(DC[k, , drop = FALSE]) }
    m2 <- match(bk, TWO); k2 <- which(!is.na(m2)); if (length(k2)) { TWH[m2[k2], ] <- toint(DH[k2, , drop = FALSE]); TWC[m2[k2], ] <- toint(DC[k2, , drop = FALSE]) }
    rm(DH, DC); if (ncall %% 10 == 0) cat(sprintf("      back: end point call %d, %.1f min\n", ncall, as.numeric(Sys.time() - t0, units = "mins")))
    rm(M); invisible(gc()) }
  cat(sprintf("   back (clinics and end points to homes; clinics to and from their stop and station): %s sources in %d calls, %.1f min\n", f0(nsrc), ncall, as.numeric(Sys.time() - t0, units = "mins")))
  Aft <- list(HC = HC, CH = CH, HS = HS, SH = SH, HM = HM, MH = MH, CS = CS, SC = SC, CM = CM, MC = MC)
  NR <- list(SG = SG, MEI = MEI, EPX = EPX[, .(ep, kind, code, name, station, grp)], HSall = HSall, SHall = SHall, HEall = HEall, EHall = EHall,
             CSall = CSall, SCall = SCall, CEall = CEall, ECall = ECall, TWO = TWO, HTW = HTW, TWH = TWH, CTW = CTW, TWC = TWC)
  rm(HSall, SHall, HEall, EHall, CSall, SCall, CEall, ECall, HTW, TWH, CTW, TWC, gP, VID, HO, CO, EO, HC, CH); invisible(gc())

  # ---------------- check: the trips to and from each point's straight-line stop and station, found again in the searches of every drop-off point ----------------
  STEP <<- "check"
  SG <- NR$SG; MEI <- NR$MEI; ent <- NR$EPX[MEI]
  scode <- sub("^stop ", "", SG); skind <- ST$kind[match(scode, ST$code)]; sname <- ST$name[match(scode, ST$code)]
  MSN <- sort(unique(ent$station)); stopifnot(length(MSN) == 83L, !anyNA(skind)); GM <- split(seq_along(MEI), factor(ent$station, levels = MSN))
  toi <- function(x) { y <- round(x * 10); y[!is.finite(y)] <- NA; storage.mode(y) <- "integer"; y }
  at_r <- function(D, k) { v <- rep(NA_real_, length(k)); ok <- !is.na(k); v[ok] <- D[cbind(which(ok), k[ok])] / 10; v }   # D[i, k[i]], metres
  at_c <- function(D, k) { v <- rep(NA_real_, length(k)); ok <- !is.na(k); v[ok] <- D[cbind(k[ok], which(ok))] / 10; v }   # D[k[i], i], metres
  st_r <- function(E) { X <- E / 10; X[is.na(X)] <- Inf; toi(matrix(vapply(GM, function(ix) if (length(ix) == 1L) X[, ix] else rowMins(X[, ix, drop = FALSE]), numeric(nrow(X))), nrow(X))) }
  st_c <- function(E) { X <- E / 10; X[is.na(X)] <- Inf; toi(t(matrix(vapply(GM, function(ix) if (length(ix) == 1L) X[ix, ] else colMins(X[ix, , drop = FALSE]), numeric(ncol(X))), ncol(X)))) }
  cons <- function(a, b) sum(is.finite(a) != !is.na(b) | (is.finite(a) & !is.na(b) & abs(a - b) > 0.051))
  line_trips <- function(stop_code, station, A, Bc, EA, EB) { ss <- match(paste("stop", stop_code), SG); sm <- match(station, MSN); stopifnot(!anyNA(ss), !anyNA(sm))
    list(to_stop = at_r(A, ss), from_stop = at_c(Bc, ss), to_station = at_r(st_r(EA), sm), from_station = at_c(st_c(EB), sm)) }
  LH <- line_trips(HP$stop_code, HP$station, NR$HSall, NR$SHall, NR$HEall, NR$EHall)
  LC <- line_trips(FC$stop_code, FC$station, NR$CSall, NR$SCall, NR$CEall, NR$ECall)
  ck <- c(cons(Aft$HS, LH$to_stop), cons(Aft$SH, LH$from_stop), cons(Aft$HM, LH$to_station), cons(Aft$MH, LH$from_station),
          cons(Aft$CS, LC$to_stop), cons(Aft$SC, LC$from_stop), cons(Aft$CM, LC$to_station), cons(Aft$MC, LC$from_station))
  cat(sprintf("\nCHECK: the trips to the straight-line stop and station found again in the searches of every drop-off point (mismatches, expect 0): homes to the stop %d, from it %d, to the station %d, from it %d; clinics %d, %d, %d, %d\n",
              ck[1], ck[2], ck[3], ck[4], ck[5], ck[6], ck[7], ck[8]))
  stopifnot(all(ck == 0L)); rm(LH, LC)

  # ---------------- every pair, by car and by straight line ----------------
  STEP <<- "save every pair"
  sl_int <- function(ax, ay, bx, by) { out <- matrix(NA_integer_, length(ax), length(bx))
    for (ch in split(seq_along(ax), ceiling(seq_along(ax) / 500))) out[ch, ] <- as.integer(round(sqrt(outer(ax[ch], bx, "-")^2 + outer(ay[ch], by, "-")^2) * 10)); out }
  toi2 <- function(x) { y <- round(x * 10); y[!is.finite(y)] <- NA; storage.mode(y) <- "integer"; y }
  SP <- data.table(code = scode, name = sname, kind = skind, x = ST$x[match(scode, ST$code)], y = ST$y[match(scode, ST$code)]); stopifnot(!anyNA(SP$x))
  ALL <- list(
    about = c(sprintf("Sample %d homes and the 766 clinics: every pair by car on the final car network and by straight line.", SAMPLE),
              "Car: on the final car network (OpenStreetMap's streets corrected by hand where the map was wrong, the added stretch at An Naseem and the access roads drawn by hand), with each stop's and entrance's drop-off point, by the model's route rule (least counted length, its real length kept).",
              if (SHORTEST) "Shortest drives (--shortest): every road weight set to 1, so each car route is the shortest by length; for the sensitivity analysis.",
              "All distances are in decimetres as whole numbers (divide by 10 for metres). NA: no car route.",
              "Rows and columns follow the tables homes, clinics, stops (all 2,624: 2,509 standard, 115 BRT), entrance_ends (the 266 entrances with a drop-off point) and entrances (all 272).",
              "car_X_to_Y: from X to Y; car_Y_to_X: back. A stop with two drop-off points (a BRT stop in the median) counts the nearer one. An entrance's car distance ends at its drop-off point.",
              "line_X_Y: the straight line from the home's building point or the clinic's building centre to the stop's own point, the entrance's own point or the clinic's building centre.",
              "x and y: UTM zone 38N, metres."),
    homes = HP[, .(id, x, y)], clinics = FC[, .(id, x = centre_x, y = centre_y)], stops = SP,
    entrance_ends = ent[, .(code, name, station)], entrances = EN[, .(code, name, station, x, y)],
    car_home_to_stop = NR$HSall, car_stop_to_home = NR$SHall, car_home_to_entrance = NR$HEall, car_entrance_to_home = NR$EHall,
    car_clinic_to_stop = NR$CSall, car_stop_to_clinic = NR$SCall, car_clinic_to_entrance = NR$CEall, car_entrance_to_clinic = NR$ECall,
    car_home_to_clinic = toi2(Aft$HC), car_clinic_to_home = toi2(Aft$CH),
    line_home_stop = sl_int(HP$x, HP$y, SP$x, SP$y), line_home_entrance = sl_int(HP$x, HP$y, EN$x, EN$y), line_home_clinic = sl_int(HP$x, HP$y, FC$centre_x, FC$centre_y),
    line_clinic_stop = sl_int(FC$centre_x, FC$centre_y, SP$x, SP$y), line_clinic_entrance = sl_int(FC$centre_x, FC$centre_y, EN$x, EN$y))
  f <- F_ALL; saveRDS(ALL, f)
  cat(sprintf("\nwritten: %s (%.0f MB, MD5 %s): every pair, by car and by straight line (%s car pairs, %s straight-line pairs)\n",
              basename(f), file.size(f) / 2^20, md5_8(f), f0(sum(vapply(ALL[startsWith(names(ALL), "car_")], length, 0))), f0(sum(vapply(ALL[startsWith(names(ALL), "line_")], length, 0)))))
  rm(ALL)
  # ---------------- road join points, drop-off points, and the car distance to and from each drop-off point of the stops with two ----------------
  STEP <<- "stop ends"
  TWO <- NR$TWO; stopifnot(identical(NR$EPX$ep, EP$ep)); s2 <- match(EP$grp[TWO], SG); stopifnot(!anyNA(s2))
  neq <- function(a, b) sum(is.na(a) != is.na(b) | (!is.na(a) & !is.na(b) & a != b))
  pr <- split(seq_along(TWO), s2); sc <- as.integer(names(pr)); stopifnot(length(pr) == 100L, all(lengths(pr) == 2L))
  chk1 <- c(home_to = sum(vapply(seq_along(pr), function(q) neq(pmin(NR$HTW[, pr[[q]][1]], NR$HTW[, pr[[q]][2]], na.rm = TRUE), NR$HSall[, sc[q]]), 0)),
            home_back = sum(vapply(seq_along(pr), function(q) neq(pmin(NR$TWH[pr[[q]][1], ], NR$TWH[pr[[q]][2], ], na.rm = TRUE), NR$SHall[sc[q], ]), 0)),
            clinic_to = sum(vapply(seq_along(pr), function(q) neq(pmin(NR$CTW[, pr[[q]][1]], NR$CTW[, pr[[q]][2]], na.rm = TRUE), NR$CSall[, sc[q]]), 0)),
            clinic_back = sum(vapply(seq_along(pr), function(q) neq(pmin(NR$TWC[pr[[q]][1], ], NR$TWC[pr[[q]][2], ], na.rm = TRUE), NR$SCall[sc[q], ]), 0)))
  cat(sprintf("\nSTOP ENDS: the nearer of each stop's two drop-off points gives the stop's car distance (cells differing, expect 0): homes to it %s, back %s; clinics to it %s, back %s\n",
              f0(chk1[1]), f0(chk1[2]), f0(chk1[3]), f0(chk1[4])))
  fA <- F_ALL; A1 <- readRDS(fA)
  same2 <- c(homes = identical(as.character(A1$homes$id), as.character(HP$id)), clinics = identical(as.character(A1$clinics$id), as.character(FC$id)),
             car_home_to_stop = identical(A1$car_home_to_stop, NR$HSall), car_stop_to_home = identical(A1$car_stop_to_home, NR$SHall),
             car_home_to_entrance = identical(A1$car_home_to_entrance, NR$HEall), car_entrance_to_home = identical(A1$car_entrance_to_home, NR$EHall),
             car_clinic_to_stop = identical(A1$car_clinic_to_stop, NR$CSall), car_stop_to_clinic = identical(A1$car_stop_to_clinic, NR$SCall),
             car_clinic_to_entrance = identical(A1$car_clinic_to_entrance, NR$CEall), car_entrance_to_clinic = identical(A1$car_entrance_to_clinic, NR$ECall),
             car_home_to_clinic = identical(A1$car_home_to_clinic, toi(Aft$HC)), car_clinic_to_home = identical(A1$car_clinic_to_home, toi(Aft$CH)))
  rm(A1); invisible(gc())
  cat(sprintf("this run's car tables against the file written above (%s, read back): %s\n", basename(fA), paste(sprintf("%s %s", names(same2), ifelse(same2, "same", "DIFFERENT")), collapse = "; ")))
  cat(sprintf("drop-off points: %s (stops %s, of which %d stops with two; metro entrances %d); largest gap between the decided point and the point on its road piece %.3f m\n",
              f0(nrow(EP)), f0(sum(EP$kind != "metro entrance")), length(pr), sum(EP$kind == "metro entrance"), max(EP$e_gap)))
  dc <- sqrt((FC$rx - FC$centre_x)^2 + (FC$ry - FC$centre_y)^2)
  cat(sprintf("road join points: clinics %d, building centre to its join median %.1f m, 90th percentile %.1f m, largest %.1f m\n", nrow(FC), median(dc), quantile(dc, 0.9, names = FALSE), max(dc)))
  dh <- sqrt((HJ$rx - HP$x[match(HJ$id, HP$id)])^2 + (HJ$ry - HP$y[match(HJ$id, HP$id)])^2)
  cat(sprintf("   homes %s (street %s, drawn road %s): home to its join median %.1f m, 90th percentile %.1f m, largest %.1f m\n", f0(nrow(HJ)), f0(sum(HJ$via == "street")),
              f0(sum(HJ$via == "drawn road")), median(dh), quantile(dh, 0.9, names = FALSE), max(dh)))
  SE <- list(
    about = c("Road join points and drop-off points of the car trips: the straight line runs from where the home or clinic joins the road to where passengers are dropped, and the car trip goes to that same drop-off point.",
              if (SHORTEST) "Shortest drives (--shortest): every road weight set to 1; for the sensitivity analysis.",
              "home_joins: every home's road join point (rx, ry), where its car trip starts: the point on its street piece, or on the drawn road it is placed on (via).",
              "clinic_joins: every clinic's road join point (rx, ry): the point of the nearest street open to cars nearest its building centre, where its car trip starts.",
              "drop_offs: every drop-off point: 2,724 of the 2,624 stops (100 stops, BRT stops in the median, have two) and 266 of the 272 metro entrances (6 have none), as the car reaches it (ex, ey: the point on its road piece); grp: the stop or station; col2: its column in the tables *_end2 (stops with two only).",
              "car_home_to_end2, car_clinic_to_end2: rows the homes or clinics (in the order of the car distance file), columns the 200 drop-off points of the 100 stops with two (drop_offs$col2); car_end2_to_home, car_end2_to_clinic: the trips back (rows the 200 points). Decimetres as whole numbers; NA: no car route.",
              "A stop with one drop-off point: its car distances are in the car distance file (car_home_to_stop and the rest); an entrance: car_home_to_entrance and the rest (columns: entrance_ends).",
              "x and y: UTM zone 38N, metres."),
    home_joins = HJ, clinic_joins = FC[, .(id, rx, ry)],
    drop_offs = cbind(EP[, .(ep, kind, code, end_no, name, station, grp, ex, ey)], col2 = match(seq_len(nrow(EP)), TWO)),
    car_home_to_end2 = NR$HTW, car_end2_to_home = NR$TWH, car_clinic_to_end2 = NR$CTW, car_end2_to_clinic = NR$TWC)
  fS <- F_SE; saveRDS(SE, fS)
  B2 <- readRDS(fS); rb <- identical(B2$car_home_to_end2, SE$car_home_to_end2) && identical(B2$car_end2_to_home, SE$car_end2_to_home) &&
    identical(B2$car_clinic_to_end2, SE$car_clinic_to_end2) && identical(B2$car_end2_to_clinic, SE$car_end2_to_clinic) && isTRUE(all.equal(B2$home_joins, SE$home_joins, check.attributes = FALSE)); rm(B2)
  cat(sprintf("written: %s (%.1f MB, MD5 %s); read back: %s\n", basename(fS), file.size(fS) / 2^20, md5_8(fS), if (rb) "the same" else "DIFFERENT"))
  stopifnot(all(chk1 == 0), all(same2), rb)
}
ok <- tryCatch({ run(); TRUE }, error = function(e) { cat("STOPPED at step:", STEP, ":", conditionMessage(e), "\n"); FALSE })
cat("done in", round(as.numeric(Sys.time() - T0, units = "mins"), 1), "min\n")
if (!ok) quit(status = 1)
