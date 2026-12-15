# 07_straight_line_choices.R: the choices by straight line, against which the article compares the choices by road and on foot
#   (Supplementary Appendix Tables 2 and 3).
#
# Part 1, each facility's and each home's nearest bus stop and nearest metro entrance by straight line. The straight line and the car
#   trip have the same two ends:
#   start:  the facility's or home's road join point (where its car trip starts; step 01);
#   end:    a drop-off point as the car reaches it (step 01): for a bus stop, each of its drop-off points (2,724 for the 2,624 stops; a
#           BRT stop in the road's median has two, one on each side, and each counts on its own); for the metro, each entrance's
#           drop-off point (266 of the 272 entrances; the other 6 cannot be reached by car);
#   choice: the drop-off point nearest in a straight line (the first on an exact tie); its stop, or its entrance and that entrance's
#           station;
#   car:    to that same drop-off point and back from it (metres).
#   For comparison, each facility's row also carries the choice from its building centre (the before_ columns): the stop nearest in a
#   straight line to the stop's own point, with the car to the nearer of its drop-off points, and the metro station nearest in a
#   straight line, with the car to its entrance nearest by car, each way on its own.
# Part 2, each home's targets by straight line, with the straight line and the car distance there and back (km):
#   - the nearest, median and farthest private and public facility, by the straight line from the home's building point to the
#     facility's building centre (the median: the facility whose straight line is nearest the home's median straight line to all the
#     facilities of that sector; the first on a tie);
#   - the nearest bus stop and metro entrance of part 1;
#   - 10 random facilities of each sector, 10 different facilities (sample.int(M, 10), without replacement), drawn with
#     set.seed(1234) for the private sector and set.seed(2234) for the public, home by home in the sample's order, a sector's
#     facilities in the order of their id; the home's random value is its mean over the 10 (the road distance over those with a car
#     route; missing if none).
# Checks: the homes, facilities, stops, entrances and drop-off points line up across the files; the straight lines home to facility
#   from the coordinates match the car file's (kept there to 0.1 m); every home has 10 different facilities of each sector; the
#   targets file reads back the same.
# Inputs: car_distances_s<n>.rds (step 03) and car_stop_ends_s<n>.rds (step 01), from outputs/ or the data record's checkpoints/;
#   data record: networks/car/clinic_nearest_stops_by_car.csv (each facility's stop and station chosen from its building centre, for
#   the comparison), points/facility_centres.csv (each facility's sector), points/homes_uniform_s1.csv (the homes' building points).
# Outputs (outputs/): facility_stops_by_straight_line.csv (part 1, the facilities; read by steps 18 and 19),
#   home_stops_by_straight_line_s<n>.csv (part 1, the homes; read by part 2), straight_line_targets_s<n>.rds (part 2: its random
#   draws are read by step 08, its targets by steps 16, 17 and 19).
# Run from the repository's top folder:  Rscript Code/07_straight_line_choices.R 1   (the uniform sample; under a minute, up to about 2 GB;
#   reads a 330 MB file)
source("Code/paths.R")
suppressMessages({ library(data.table); library(matrixStats) }); options(warn = 1, width = 220, scipen = 100)
ARGS <- commandArgs(TRUE); SAMPLE <- if (length(ARGS) && !startsWith(ARGS[1], "--")) as.integer(ARGS[1]) else 1L; stopifnot(!is.na(SAMPLE))
F_ALL <- ckpt(sprintf("car_distances_s%d.rds", SAMPLE), if (SAMPLE == 1L) "62866097")
F_SE <- ckpt(sprintf("car_stop_ends_s%d.rds", SAMPLE), if (SAMPLE == 1L) "2e399f7d")
F_NC <- need(drec("networks", "car", "clinic_nearest_stops_by_car.csv"), "ef71c984")
F_CEN <- need(drec("points", "facility_centres.csv"), "cf5353ce")
F_H <- if (SAMPLE == 1L) need(drec("points", "homes_uniform_s1.csv"), "2609d250") else need(drec("points", sprintf("homes_s%d.csv", SAMPLE)))
F_FT <- outp("facility_stops_by_straight_line.csv"); F_HT <- outp(sprintf("home_stops_by_straight_line_s%d.csv", SAMPLE))
F_KEEP <- outp(sprintf("straight_line_targets_s%d.rds", SAMPLE))
say <- function(...) { cat(paste0(...), "\n", sep = ""); flush.console() }
f0 <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
T0 <- Sys.time()
nearest_of <- function(px, py, qx, qy) {   # for each point, the nearest of the points q by straight line (the first on a tie), its distance (m) and the number tied with it
  k <- integer(length(px)); d <- numeric(length(px)); ti <- integer(length(px))
  for (ch in split(seq_along(px), ceiling(seq_along(px) / 500))) { D <- sqrt(outer(px[ch], qx, "-")^2 + outer(py[ch], qy, "-")^2)
    kk <- max.col(-D, "first"); k[ch] <- kk; dd <- D[cbind(seq_along(ch), kk)]; d[ch] <- dd; ti[ch] <- rowSums(D == dd) }
  list(k = k, d = d, ties = ti) }
q3 <- function(x) { x <- x[is.finite(x)]; sprintf("median %.0f m, mean %.0f m", median(x), mean(x)) }

say("Choices by straight line, sample ", SAMPLE)
say("inputs: car distances ", md5_8(F_ALL), "; road join and drop-off points ", md5_8(F_SE), "; each facility's choice from its building centre ", md5_8(F_NC),
    "; facilities ", md5_8(F_CEN), "; homes ", md5_8(F_H))

# ================================ part 1: the nearest bus stop and metro entrance by straight line from the road join point
ALL <- readRDS(F_ALL); SE <- readRDS(F_SE)
HC <- as.data.table(ALL$homes)[, .(id = as.character(id))]; CL <- as.data.table(ALL$clinics)[, .(id = as.character(id), x, y)]
ST <- as.data.table(ALL$stops)[, .(code = as.character(code), name, kind)]; EE <- as.data.table(ALL$entrance_ends)[, .(code = as.character(code), name, station)]
DO <- as.data.table(SE$drop_offs); DO[, code := as.character(code)]
CJ <- as.data.table(SE$clinic_joins)[, .(id = as.character(id), rx, ry)]; HJ <- as.data.table(SE$home_joins)[, .(id = as.character(id), via, rx, ry)]
stopifnot(identical(CJ$id, CL$id), nrow(ST) == 2624L, nrow(EE) == 266L, nrow(DO) == 2990L, all(HC$id %in% HJ$id), nrow(HJ) == 10000L, !anyDuplicated(HJ$id))
DS <- DO[kind != "metro entrance"]; DS[, si := match(code, ST$code)]; DE <- DO[kind == "metro entrance"]; DE[, ei := match(code, EE$code)]
stopifnot(nrow(DS) == 2724L, !anyNA(DS$si), uniqueN(DS$code) == 2624L, nrow(DE) == 266L, identical(DE$ei, seq_len(266L)), identical(DE$station, EE$station),
          sum(!is.na(DS$col2)) == 200L, all(is.na(DE$col2)))
DS[, n_ends := .N, by = code]; stopifnot(all(DS$n_ends[!is.na(DS$col2)] == 2L), all(is.na(DS$col2[DS$n_ends == 1L])))
dup_s <- DS[, .N, by = .(ex, ey)][N > 1]; dup_e <- DE[, .N, by = .(ex, ey)][N > 1]
say(sprintf("drop-off points: stops %s (%s stops; %d with two), metro entrances %d (of 272; %d stations); points shared by more than one: stops %d places, entrances %d places",
            f0(nrow(DS)), f0(uniqueN(DS$code)), uniqueN(DS$code[DS$n_ends == 2L]), nrow(DE), uniqueN(DE$station), nrow(dup_s), nrow(dup_e)))
# car distance to and from a chosen drop-off point (decimetres in the files; metres here). r: rows of the points in the car files (NA: not in the car trips)
car_stop <- function(who, r, k) {   # who: "home" or "clinic"; k: rows of DS
  to <- rep(NA_real_, length(r)); bk <- rep(NA_real_, length(r)); ok <- !is.na(r); one <- ok & is.na(DS$col2[k]); two <- ok & !is.na(DS$col2[k])
  A <- ALL[[paste0("car_", who, "_to_stop")]]; B <- ALL[[paste0("car_stop_to_", who)]]; A2 <- SE[[paste0("car_", who, "_to_end2")]]; B2 <- SE[[paste0("car_end2_to_", who)]]
  to[one] <- A[cbind(r[one], DS$si[k[one]])] / 10; bk[one] <- B[cbind(DS$si[k[one]], r[one])] / 10
  to[two] <- A2[cbind(r[two], DS$col2[k[two]])] / 10; bk[two] <- B2[cbind(DS$col2[k[two]], r[two])] / 10
  list(to = to, back = bk) }
car_ent <- function(who, r, k) {   # k: rows of DE (= columns of entrance_ends)
  to <- rep(NA_real_, length(r)); bk <- rep(NA_real_, length(r)); ok <- !is.na(r)
  to[ok] <- ALL[[paste0("car_", who, "_to_entrance")]][cbind(r[ok], DE$ei[k[ok]])] / 10; bk[ok] <- ALL[[paste0("car_entrance_to_", who)]][cbind(DE$ei[k[ok]], r[ok])] / 10
  list(to = to, back = bk) }
choose <- function(who, ids, px, py, r) {
  ks <- nearest_of(px, py, DS$ex, DS$ey); ke <- nearest_of(px, py, DE$ex, DE$ey); cs <- car_stop(who, r, ks$k); ce <- car_ent(who, r, ke$k)
  data.table(id = ids, stop = DS$code[ks$k], stop_name = DS$name[ks$k], stop_kind = DS$kind[ks$k], stop_ends = DS$n_ends[ks$k], stop_end_no = DS$end_no[ks$k],
             stop_line_m = ks$d, stop_ties = ks$ties, stop_to_m = cs$to, stop_from_m = cs$back,
             entrance = DE$code[ke$k], entrance_name = DE$name[ke$k], station = DE$station[ke$k], station_line_m = ke$d, entrance_ties = ke$ties,
             station_to_m = ce$to, station_from_m = ce$back) }

# ---- the facilities
FT <- choose("clinic", CJ$id, CJ$rx, CJ$ry, seq_len(nrow(CJ)))
NC <- fread(F_NC, colClasses = list(character = c("id", "stop_line"))); NC <- NC[match(FT$id, id)]; stopifnot(!anyNA(NC$id))
FT[, `:=`(join_x = CJ$rx, join_y = CJ$ry, before_stop = NC$stop_line, before_stop_name = NC$stop_line_name, before_stop_line_m = NC$stop_line_crow,
          before_stop_to_m = NC$stop_line_to, before_stop_from_m = NC$stop_line_from, before_station = NC$station_line,
          before_station_to_m = NC$station_line_to, before_station_from_m = NC$station_line_from)]
# the stop's car distances to its nearer drop-off point (the choice from the building centre), for the same stop: to see what the single drop-off point changes
ss <- match(FT$stop, ST$code); FT[, `:=`(stop_nearer_end_to_m = ALL$car_clinic_to_stop[cbind(seq_len(.N), ss)] / 10, stop_nearer_end_from_m = ALL$car_stop_to_clinic[cbind(ss, seq_len(.N))] / 10)]
dcj <- sqrt((CJ$rx - CL$x)^2 + (CJ$ry - CL$y)^2)
say(sprintf("\nFACILITIES (766): the road join point is %s from the building centre (90th percentile %.0f m, largest %.0f m)", q3(dcj), quantile(dcj, 0.9, names = FALSE), max(dcj)))
say(sprintf("   nearest stop: the same stop as from the building centre for %d of 766; a stop with two drop-off points %d (of them the same as from the building centre %d); exact ties in the straight line %d",
            sum(FT$stop == FT$before_stop), sum(FT$stop_ends == 2L), sum(FT$stop_ends == 2L & FT$stop == FT$before_stop), sum(FT$stop_ties > 1L)))
say(sprintf("   nearest metro: the same station as from the building centre for %d of 766; exact ties %d; stations in use %d; entrances in use %d", sum(FT$station == FT$before_station), sum(FT$entrance_ties > 1L),
            uniqueN(FT$station), uniqueN(FT$entrance)))
say(sprintf("   car distance missing: to the stop %d, back %d; to the entrance %d, back %d", sum(is.na(FT$stop_to_m)), sum(is.na(FT$stop_from_m)), sum(is.na(FT$station_to_m)), sum(is.na(FT$station_from_m))))
say("   straight line to the stop: from the building centre to the stop's own point ", q3(FT$before_stop_line_m), "; from the road join to the drop-off point ", q3(FT$stop_line_m))
say("   car to the stop: from the building centre's choice ", q3(FT$before_stop_to_m), "; now ", q3(FT$stop_to_m), " | back: from the building centre's choice ", q3(FT$before_stop_from_m), "; now ", q3(FT$stop_from_m))
say("   car to the station: from the building centre's choice ", q3(FT$before_station_to_m), "; now ", q3(FT$station_to_m), " | back: from the building centre's choice ", q3(FT$before_station_from_m), "; now ", q3(FT$station_from_m))
k2 <- FT$stop_ends == 2L
say(sprintf("   stops with two drop-off points (%d facilities): the chosen drop-off point is the nearer by car there for %d, back for %d", sum(k2),
            sum(k2 & FT$stop_to_m == FT$stop_nearer_end_to_m, na.rm = TRUE), sum(k2 & FT$stop_from_m == FT$stop_nearer_end_from_m, na.rm = TRUE)))
setcolorder(FT, c("id", "join_x", "join_y"))
fwrite(FT, F_FT); say("written ", basename(F_FT), " (", nrow(FT), " facilities, MD5 ", md5_8(F_FT), ")")

# ---- the homes
r <- match(HJ$id, HC$id)
HT <- choose("home", HJ$id, HJ$rx, HJ$ry, r)
kk <- !is.na(r)
say(sprintf("\nHOMES (sample %d, %s; in the car trips %s):", SAMPLE, f0(nrow(HT)), f0(sum(kk))))
say(sprintf("   nearest stop: a stop with two drop-off points %s; exact ties in the straight line %s", f0(sum(HT$stop_ends == 2L)), f0(sum(HT$stop_ties > 1L))))
say(sprintf("   nearest metro: exact ties %s", f0(sum(HT$entrance_ties > 1L))))
say(sprintf("   car distance missing: to the stop %s, back %s; to the entrance %s, back %s", f0(sum(is.na(HT$stop_to_m))), f0(sum(is.na(HT$stop_from_m))), f0(sum(is.na(HT$station_to_m))), f0(sum(is.na(HT$station_from_m)))))
say("   straight line to the stop: ", q3(HT$stop_line_m))
say("   car to the stop: ", q3(HT$stop_to_m), " | back: ", q3(HT$stop_from_m))
say("   car to the station: ", q3(HT$station_to_m), " | back: ", q3(HT$station_from_m))
fwrite(HT, F_HT); say("written ", basename(F_HT), " (", f0(nrow(HT)), " homes, MD5 ", md5_8(F_HT), ")")
rm(SE, HT, FT); invisible(gc())

# ================================ part 2: each home's targets by straight line
fac <- fread(F_CEN, colClasses = c(id = "character"))
own <- fac[, .(id, own = tolower(sector))]; stopifnot(nrow(own) == 766L, !anyDuplicated(own$id))   # each facility's sector: private or public

H <- suppressWarnings(fread(F_H, colClasses = c(id = "character")))[, .(id, x, y)]; stopifnot(nrow(H) == 10000L, !anyDuplicated(H$id), !anyNA(H$x), !anyNA(H$y))
HC <- as.data.table(ALL$homes)[, .(id = as.character(id), x, y)]; CL <- as.data.table(ALL$clinics)[, .(id = as.character(id), x, y)]
ih <- match(H$id, HC$id); k <- which(!is.na(ih))
stopifnot(all(HC$id %in% H$id), max(abs(H$x[k] - HC$x[ih[k]]), abs(H$y[k] - HC$y[ih[k]])) < 0.01, setequal(CL$id, own$id))
if (SAMPLE == 1L) stopifnot(sum(is.na(ih)) == 0L)
CHC <- ALL$car_home_to_clinic; CCH <- ALL$car_clinic_to_home; LHC <- ALL$line_home_clinic
stopifnot(identical(dim(CHC), c(nrow(HC), nrow(CL))), identical(dim(CCH), c(nrow(CL), nrow(HC))))
rm(ALL); invisible(gc())
n <- nrow(H)
say("\nhomes: ", f0(n), "; in the car trips ", f0(length(k)), "; facilities ", nrow(CL))
D <- matrix(NA_real_, n, nrow(CL))   # straight lines home to facility (m), from the coordinates
for (ch in split(seq_len(n), ceiling(seq_len(n) / 1000))) D[ch, ] <- sqrt(outer(H$x[ch], CL$x, "-")^2 + outer(H$y[ch], CL$y, "-")^2)
gap <- max(abs(D[k, ] - LHC[ih[k], ] / 10)); rm(LHC); invisible(gc())
say(sprintf("straight lines home to facility from the coordinates against the car file's (kept there to 0.1 m): largest gap %.3f m", gap)); stopifnot(gap <= 0.051)
car_to <- function(i, j) { v <- rep(NA_real_, length(i)); r <- ih[i]; ok <- !is.na(r); v[ok] <- CHC[cbind(r[ok], j[ok])] / 10000; v }     # km
car_back <- function(i, j) { v <- rep(NA_real_, length(i)); r <- ih[i]; ok <- !is.na(r); v[ok] <- CCH[cbind(j[ok], r[ok])] / 10000; v }  # km
ownCL <- own$own[match(CL$id, own$id)]
cols <- list(priv = which(ownCL == "private"), pub = which(ownCL == "public")); cols <- lapply(cols, function(v) v[order(as.integer(CL$id[v]))])
stopifnot(length(cols$priv) == 732L, length(cols$pub) == 34L)

# the nearest, median and farthest facility of each sector by straight line
anchor <- function(sec, how, DD = D) { j0 <- cols[[sec]]; Ds <- DD[, j0, drop = FALSE]
  kk <- switch(how, nearest = max.col(-Ds, "first"), farthest = max.col(Ds, "first"), median = { med <- rowMedians(Ds, na.rm = TRUE); max.col(-abs(Ds - med), "first") })
  j <- j0[kk]; i <- seq_len(n)
  data.table(id = H$id, dest_type = paste0(how, "_", sec), target = CL$id[j], geo_km = DD[cbind(i, j)] / 1000, net_km_p2t = car_to(i, j), net_km_t2p = car_back(i, j)) }
AN <- rbindlist(lapply(c("nearest", "median", "farthest"), function(how) rbind(anchor("priv", how), anchor("pub", how))))

# the nearest stop and metro entrance of part 1 (read from its file)
NJH <- fread(F_HT, colClasses = list(character = c("id", "stop", "entrance")))
NJH[, id := as.character(id)]; NJH <- NJH[match(H$id, id)]; stopifnot(!anyNA(NJH$id))
TR <- rbind(data.table(id = H$id, dest_type = "nearest_bus", target = ifelse(NJH$stop_ends == 2L, paste0(NJH$stop, ", drop-off point ", NJH$stop_end_no), as.character(NJH$stop)),
                       geo_km = NJH$stop_line_m / 1000, net_km_p2t = NJH$stop_to_m / 1000, net_km_t2p = NJH$stop_from_m / 1000),
            data.table(id = H$id, dest_type = "nearest_metro", target = paste0(NJH$station, ", entrance ", NJH$entrance_name),
                       geo_km = NJH$station_line_m / 1000, net_km_p2t = NJH$station_to_m / 1000, net_km_t2p = NJH$station_from_m / 1000))

# the random facilities: 10 different facilities of each sector per home
draw_without <- function(M, seed) { set.seed(seed); t(vapply(seq_len(n), function(i) sample.int(M, 10L), integer(10))) }
RW <- list(priv = draw_without(732L, 1234L), pub = draw_without(34L, 2234L))
dist_n <- function(R) apply(R, 1, function(r) length(unique(r)))
stopifnot(all(dist_n(RW$priv) == 10L), all(dist_n(RW$pub) == 10L))
say("random facilities: every home has 10 different private and 10 different public facilities")
# a home's random value: its mean straight line over its draws, its mean road distance over the draws with a car route (NaN, i.e.
# missing, if none); rows = draws
rand_mean <- function(id, type, geo, p2t, t2p) {
  g <- paste(id, type); ug <- unique(g); gi <- match(g, ug)
  mn <- function(x) { s <- rowsum(ifelse(is.na(x), 0, x), gi)[, 1]; n <- rowsum(as.numeric(!is.na(x)), gi)[, 1]; ifelse(n > 0, s / n, NaN) }
  data.frame(id = id[!duplicated(gi)], type = type[!duplicated(gi)], geo_km = rowsum(geo, gi)[, 1] / tabulate(gi), net_ft = mn(p2t), net_tf = mn(t2p),
             n_route_to = rowsum(as.numeric(!is.na(p2t)), gi)[, 1], n_route_from = rowsum(as.numeric(!is.na(t2p)), gi)[, 1], stringsAsFactors = FALSE) }
rand_rows <- function(R, sec) { j <- cols[[sec]][as.vector(R)]; i <- rep(seq_len(n), 10)   # draw 1 of every home, then draw 2, ...
  r <- rand_mean(H$id[i], rep(paste0("random_", sec), length(i)), D[cbind(i, j)] / 1000, car_to(i, j), car_back(i, j)); stopifnot(identical(r$id, H$id)); r }
RNW <- rbind(rand_rows(RW$priv, "priv"), rand_rows(RW$pub, "pub"))
for (s in c("random_priv", "random_pub")) { z <- RNW[RNW$type == s, ]
  say(sprintf("   %s: homes with a car route to all 10 facilities %s, to some %s, to none %s (to the facilities); back from all 10 %s, some %s, none %s",
              s, f0(sum(z$n_route_to == 10)), f0(sum(z$n_route_to > 0 & z$n_route_to < 10)), f0(sum(z$n_route_to == 0)),
              f0(sum(z$n_route_from == 10)), f0(sum(z$n_route_from > 0 & z$n_route_from < 10)), f0(sum(z$n_route_from == 0)))) }

# ---- each home's targets and draws
ids_of <- function(R, sec) matrix(CL$id[cols[[sec]][R]], nrow(R))
KEEP <- list(about = c(sprintf("Each home's targets chosen by straight line, sample %d, with the straight line and the car distance there and back (km); written by Code/07_straight_line_choices.R.", SAMPLE),
                       "targets: the nearest, median and farthest private and public facility (target = facility id), by the straight line from the home's building point to the facility's building centre; the nearest bus stop (stop code, and which drop-off point for a stop with two) and the nearest metro entrance (station, entrance), by the straight line from the home's road join point to the drop-off point, the car to that same point and back.",
                       "draws_without: each home's 10 random facilities of each sector, 10 different facilities.",
                       "random_without: each home's mean over its 10 facilities (the road distance over those with a car route; NaN if none) and its number of facilities with a route each way."),
             homes = H$id, targets = rbind(AN, TR), draws_without = list(priv = ids_of(RW$priv, "priv"), pub = ids_of(RW$pub, "pub")), random_without = RNW)
saveRDS(KEEP, F_KEEP)
B <- readRDS(F_KEEP); same <- identical(B$draws_without, KEEP$draws_without) && isTRUE(all.equal(B$targets, KEEP$targets)) && isTRUE(all.equal(B$random_without, KEEP$random_without))
say(sprintf("\nwritten %s (%.1f MB, MD5 %s); read back the same: %s", basename(F_KEEP), file.size(F_KEEP) / 2^20, md5_8(F_KEEP), same)); stopifnot(same)
say(sprintf("done in %.1f min", as.numeric(Sys.time() - T0, units = "mins")))
