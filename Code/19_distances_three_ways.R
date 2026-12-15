# 19_distances_three_ways.R: Supplementary Appendix Table 3, the mean distance from each first point (a random origin or a dental
#   facility) to the second (the nearest bus stop or metro station, or the nearest, median, farthest or random facility) in a straight
#   line, by road in each direction and on foot, with the ratios to the straight line. Also the Discussion's walking numbers (for private
#   facilities, the nearest bus stop 0.5 km away in a straight line and 0.7 km on foot; the nearest metro station 2.1 km).
#
# Each measure takes its own choice of the second point:
#   - straight line: the second point nearest (median, farthest) in a straight line (facilities: the straight line from the facility's
#     road join to the stop's drop-off point or the entrance; random origins: the straight-line targets, from the origin's road join);
#   - road, first to second: the second point chosen by the drive from the first, on the final car distances. From a random origin: the
#     main analysis's own choices (the first stop and metro entrance of its car-initiated trips; its facility targets). From a dental
#     facility: the stop and the metro entrance nearest by the drive from it (as in Supplementary Appendix Figures 11 to 14);
#   - road, second to first: the second point chosen by the drive back to the first (the nearest, median, farthest by that drive);
#   - walk: the second point chosen on the walking network. Stops and stations: the main analysis's own (the first stop and entrance of
#     its walk-initiated trips; at a facility, the last stop and entrance of every trip), with the Google Maps walk of the main analysis
#     for the origins that have no walk on the network; facilities: ranked on foot for the origins that can walk to every facility of
#     the sector;
#   - the random target: the main analysis's 10 random facilities, the same for every measure; each origin's value is their mean.
#   The median: the two middle facilities (an even number); the main analysis takes one by a seeded coin flip (road, first to second);
#   by the drive back and on foot the mean of the two; the straight line keeps the straight-line step's.
# Ratios: mean road (walk) over the mean straight line of the same first points.
# Inputs (outputs/ or the data record's checkpoints/): car_distances_s1.rds and routes_s1.rds (the facility rows use the uniform
#   sample's files; the facility cells do not depend on the sample); facilities: facility_stops_by_straight_line.csv and the facility
#   groups (Code/lib/facility_groups.R); random origins: routes_s<n>.rds, car_distances_s<n>.rds, straight_line_targets_s<n>.rds,
#   walk_distances_s<n>.rds, walk_clinic_nearest_s1.csv (each facility's sector).
# Output (outputs/): distances_three_ways_facilities.csv or distances_three_ways_s<n>.csv (the table's rows; km, rounded to 6 decimals).
# Run from the repository's top folder:  Rscript Code/19_distances_three_ways.R facilities   (the facility rows; under a minute)
#                                        Rscript Code/19_distances_three_ways.R 1            (the uniform sample's rows; under a minute, up to about 3 GB)
source("Code/paths.R")
source("Code/lib/facility_groups.R")
suppressMessages({ library(data.table); library(matrixStats) }); options(warn = 1, width = 220, scipen = 100)
MODE <- commandArgs(TRUE)[1]; stopifnot(MODE %in% c("facilities", "1", "3"))
P <- function(...) { s <- sprintf(...); cat(s, "\n", sep = ""); flush.console() }
TAG <- if (MODE == "facilities") "facilities" else paste0("s", MODE)
P("Distances by straight line, road and walk (%s)", TAG)
F_AP1 <- ckpt("car_distances_s1.rds", "62866097")
F_TR1 <- ckpt("routes_s1.rds", "566d0220")
ROW <- function(first, second, n, sl, rt, rb, nw, wk, slw) data.table(first = first, second = second, n = n, straight_km = sl, road_to_km = rt,
  road_to_ratio = rt / sl, road_back_km = rb, road_back_ratio = rb / sl, n_walk = nw, walk_km = wk, walk_ratio = wk / slw)

if (MODE == "facilities") {
  F_NJ <- ckpt("facility_stops_by_straight_line.csv", "bee6d378")
  FG <- facility_groups()
  P("inputs: car %s, trips %s, straight-line stops %s", md5_8(F_AP1), md5_8(F_TR1), md5_8(F_NJ))
  AP <- readRDS(F_AP1); CL <- as.character(AP$clinics$id)
  CS <- AP$car_clinic_to_stop; SCm <- AP$car_stop_to_clinic; CE <- AP$car_clinic_to_entrance; EC <- AP$car_entrance_to_clinic; rm(AP); invisible(gc())
  i <- seq_along(CL)
  road <- data.table(id = CL, stop_to = rowMins(CS) / 10, stop_back = colMins(SCm) / 10, stn_to = rowMins(CE) / 10, stn_back = colMins(EC) / 10)
  stopifnot(!anyNA(road))
  TR <- as.data.table(readRDS(F_TR1)$trips)[!is.na(eb), .(clinic = as.character(clinic), eb, eb_m, ee, ee_m)]; TR <- unique(TR)
  stopifnot(nrow(TR) == 766L, setequal(TR$clinic, CL), !anyNA(TR$eb_m), !anyNA(TR$ee_m))
  NJ <- fread(F_NJ, colClasses = list(character = c("id", "stop", "entrance", "before_stop")))[match(CL, id)]; stopifnot(!anyNA(NJ$id))
  D <- data.table(id = CL, sl_stop = NJ$stop_line_m, sl_stn = NJ$station_line_m)[road, on = "id"][TR, on = c(id = "clinic")]
  D <- merge(D, FG[, .(id, Sector = sector, Region = region, Subtype = subtype)], by = "id")
  stopifnot(nrow(D) == 766L)
  grp <- function(lab, z) rbind(
    ROW(lab, "Nearest bus stop", sum(z), mean(D$sl_stop[z]) / 1000, mean(D$stop_to[z]) / 1000, mean(D$stop_back[z]) / 1000, sum(z), mean(D$eb_m[z]) / 1000, mean(D$sl_stop[z]) / 1000),
    ROW(lab, "Nearest metro station", sum(z), mean(D$sl_stn[z]) / 1000, mean(D$stn_to[z]) / 1000, mean(D$stn_back[z]) / 1000, sum(z), mean(D$ee_m[z]) / 1000, mean(D$sl_stn[z]) / 1000))
  TB <- rbind(grp("Private dental facility", D$Sector == "Private"), grp("Public dental facility", D$Sector == "Public"),
    rbindlist(lapply(c("Centre", "East", "North", "South", "West"), function(r) grp(paste0("Dental facility, Region: ", r), D$Region == r | (r == "Centre" & D$Region == "Center")))),
    rbindlist(lapply(sort(unique(D[Sector == "Private"]$Subtype)), function(s) grp(paste0("Private dental facility, Subtype: ", s), D$Sector == "Private" & D$Subtype == s))),
    rbindlist(lapply(sort(unique(D[Sector == "Public"]$Subtype)), function(s) grp(paste0("Public dental facility, Subtype: ", s), D$Sector == "Public" & D$Subtype == s))))
} else {
  S <- as.integer(MODE)
  F_TR <- ckpt(sprintf("routes_s%d.rds", S), if (S == 1L) "566d0220")
  F_AP <- ckpt(sprintf("car_distances_s%d.rds", S), if (S == 1L) "62866097")
  F_TS <- ckpt(sprintf("straight_line_targets_s%d.rds", S), if (S == 1L) "7de604a5")
  F_WK <- ckpt(sprintf("walk_distances_s%d.rds", S), if (S == 1L) "e2f1b9ab")
  F_CN <- ckpt("walk_clinic_nearest_s1.csv", "70fade85")
  P("inputs: trips %s, car %s, straight-line targets %s, walks %s, facilities %s", md5_8(F_TR), md5_8(F_AP), md5_8(F_TS), md5_8(F_WK), md5_8(F_CN))
  STEP <- "car"; AP <- readRDS(F_AP); H <- as.character(AP$homes$id); CL <- as.character(AP$clinics$id); stopifnot(length(H) == 10000L, length(CL) == 766L)
  V <- AP$car_home_to_clinic; CV <- AP$car_clinic_to_home; LC <- AP$line_home_clinic
  stop_back <- colMins(AP$car_stop_to_home) / 10; stn_back <- colMins(AP$car_entrance_to_home) / 10; rm(AP); invisible(gc())
  stopifnot(!anyNA(V), !anyNA(CV), !anyNA(stop_back), !anyNA(stn_back))
  CN <- fread(F_CN, colClasses = list(character = "id")); sec <- CN$sector[match(CL, CN$id)]; stopifnot(sum(sec == "Private") == 732L, sum(sec == "Public") == 34L)
  STEP <- "walks"; WH <- readRDS(F_WK)$walk_home_facility_dm; wi <- match(H, rownames(WH)); wj <- match(CL, colnames(WH)); stopifnot(!anyNA(wi), !anyNA(wj))
  WK <- WH[wi, wj, drop = FALSE]; rm(WH); invisible(gc())
  STEP <- "straight-line targets"; TS <- readRDS(F_TS); stopifnot(identical(as.character(TS$homes), H))
  TG <- as.data.table(TS$targets)[, `:=`(id = as.character(id), target = as.character(target))]; rm(TS)
  geo <- function(dt) { x <- TG[dest_type == dt][match(H, id)]; stopifnot(!anyNA(x$geo_km)); x }
  STEP <- "trips"; TR <- as.data.table(readRDS(F_TR)$trips)[, home := as.character(home)]
  T0 <- TR[k == 0L & dest_type == "nearest_priv"]; car <- T0[how == "by car"][match(H, home)]; foot <- T0[how == "on foot"][match(H, home)]
  stopifnot(!anyNA(car$sb_m), !anyNA(car$se_m), !anyNA(foot$sb_m), !anyNA(foot$se_m))
  n_google <- sum(foot$first_on_foot_from == "Google")
  TGT <- unique(TR[k == 0L & dest_type %like% "^(nearest|median|farthest)_(priv|pub)$", .(home, dest_type, clinic = as.character(clinic))]); stopifnot(nrow(TGT) == 60000L)
  RND <- unique(TR[dest_type %like% "^random_", .(home, dest_type, k, clinic = as.character(clinic))]); stopifnot(nrow(RND) == 200000L)
  rm(TR); invisible(gc())
  lab <- if (S == 1L) "Random point, uniform in populated districts only" else "Random point, population-weighted"
  sb <- geo("nearest_bus"); sm <- geo("nearest_metro")
  TB <- rbind(ROW(lab, "Nearest bus stop", 10000L, mean(sb$geo_km), mean(car$sb_m) / 1000, mean(stop_back) / 1000, 10000L, mean(foot$sb_m) / 1000, mean(sb$geo_km)),
              ROW(lab, "Nearest metro station", 10000L, mean(sm$geo_km), mean(car$se_m) / 1000, mean(stn_back) / 1000, 10000L, mean(foot$se_m) / 1000, mean(sm$geo_km)))
  chk_line <- list()
  for (SEC in c("Private", "Public")) {
    s3 <- if (SEC == "Private") "priv" else "pub"; jj <- which(sec == SEC); n <- length(jj); stopifnot(n %% 2L == 0L)
    Vs <- V[, jj, drop = FALSE]; Bs <- t(CV[jj, , drop = FALSE]); Ws <- WK[, jj, drop = FALSE]; okw <- rowSums(is.na(Ws)) == 0L
    b_min <- rowMins(Bs); b_max <- rowMaxs(Bs); b_med <- (rowOrderStats(Bs, which = n / 2) + rowOrderStats(Bs, which = n / 2 + 1)) / 2
    Wo <- Ws[okw, , drop = FALSE]; w_min <- rowMins(Wo); w_max <- rowMaxs(Wo); w_med <- (rowOrderStats(Wo, which = n / 2) + rowOrderStats(Wo, which = n / 2 + 1)) / 2; rm(Wo)
    secname <- if (SEC == "Private") "private" else "public"
    for (t in c("nearest", "median", "farthest")) {
      dt <- paste0(t, "_", s3); g <- geo(dt)
      rd <- TGT[dest_type == dt][match(H, home)]; kr <- match(rd$clinic, CL); stopifnot(!anyNA(kr))
      rt <- V[cbind(seq_along(H), kr)] / 1e4
      rb <- switch(t, nearest = b_min, median = b_med, farthest = b_max) / 1e4
      wk <- switch(t, nearest = w_min, median = w_med, farthest = w_max) / 1e4
      TB <- rbind(TB, ROW(lab, sprintf("%s %s dental facility", tools::toTitleCase(t), secname), 10000L, mean(g$geo_km), mean(rt), mean(rb), sum(okw), mean(wk), mean(g$geo_km[okw])))
    }
    # the random target: the main analysis's 10 facilities per origin
    R <- RND[dest_type == paste0("random_", s3)]; stopifnot(R[, .N, by = home]$N == 10L)
    hi <- match(R$home, H); kj <- match(R$clinic, CL); stopifnot(!anyNA(hi), !anyNA(kj), all(sec[kj] == SEC))
    R[, `:=`(hi = hi, sl = LC[cbind(hi, kj)] / 1e4, rt = V[cbind(hi, kj)] / 1e4, rb = CV[cbind(kj, hi)] / 1e4, wk = WK[cbind(hi, kj)] / 1e4)]
    A <- R[, .(sl = mean(sl), rt = mean(rt), rb = mean(rb), wk = mean(wk)), by = hi]; ok <- okw[A$hi]
    TB <- rbind(TB, ROW(lab, sprintf("Random %s dental facility", secname), 10000L, mean(A$sl), mean(A$rt), mean(A$rb), sum(ok), mean(A$wk[ok]), mean(A$sl[ok])))
    chk_line[[SEC]] <- sum(is.na(A$wk[ok]))
  }
  P("origins whose first walk is Google Maps' (the main analysis's, used in the bus stop and metro station rows): %d", n_google)
  P("CHECK random target: walks missing among the origins that can walk to every facility: private %d, public %d", chk_line$Private, chk_line$Public)
}
TB[, (names(TB)[sapply(TB, is.numeric)]) := lapply(.SD, function(x) round(x, 6)), .SDcols = names(TB)[sapply(TB, is.numeric)]]
P("\nTHE TABLE (%s): n | straight line km | road 1st->2nd km (ratio) | road 2nd->1st km (ratio) | n walk | walk km (ratio)", TAG)
for (r in seq_len(nrow(TB))) with(TB[r], P("  %s | %s | %d | %.2f | %.2f (%.2f) | %.2f (%.2f) | %d | %.2f (%.2f)", first, second, n, straight_km, road_to_km, road_to_ratio,
  road_back_km, road_back_ratio, n_walk, walk_km, walk_ratio))
FO <- outp(sprintf("distances_three_ways_%s.csv", TAG)); fwrite(TB, FO)
P("written: %s", FO)
