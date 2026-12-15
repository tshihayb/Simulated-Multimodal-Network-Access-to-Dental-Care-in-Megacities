# 08_route_search.R: the routes of every trip at every traffic speed (the route search).
#
# What it does. For each home of the sample and each of its 26 target clinics (the nearest, median and farthest of each sector by the
# drive, and 10 drawn at random of each sector), by car and on foot to the first stop: the first and last legs (the nearest usable bus
# stop and metro entrance by the drive or on foot; the clinic's nearest stop and entrance on foot), the four options (metro or bus at each
# end) and the metro-only trip, and every route between each start and end that is the least somewhere from 5 to 80 km/h of road traffic,
# with its speed range and its parts. The choice among the options and the travel times come later (Code/lib/trip_choice.R, 09_tables.R,
# 10_travel_times.R).
# The routes are searched on the transit network's state graph (Code/lib/routing.R: no route begins or ends with a transfer, and no two
#   transfers follow each other); a route may not pass a place twice (a least route that does is searched again among the routes that do
#   not, up to 5 recorded places).
# A route's generalised minutes at traffic speed v (km/h), under THE BUS RIDE RULE (Code/lib/bus_ride_rule.R):
#   every bus speeds up and brakes at a steady 1.0 m/s2, from rest at each stop or station it passes; standard buses at a top speed of v;
#   rapid buses by their lane pieces: up to 100 km/h in their own lanes (bus-only way, busway not mapped, red lane), at v in traffic, the
#   unclear metres at the segment's blend, at most 80 km/h on average over a segment; the metro by its hops (from rest to rest at 1.2 m/s2,
#   top speed 80 km/h); 0.5 min at each stop or station a ride passes (none where a ride starts or ends);
#   each boarding's own wait (the week's average wait of its line: Data/waits_by_line.csv); 5 min a real change;
#   every walk in the route (into the first platform and out of the last included) at 12 / RATE min a metre, RATE = 415.4318 m a minute
#   (1.1 x the standard buses' metres a minute at 37.8 km/h with 0.5 min at each stop: a walking minute at 4 km/h weighs 1.93 minutes);
#   preference weights on the riding minutes only (the route choice only; the travel times are rebuilt from the parts, unweighted): metro
#   x 0.9, standard bus x 1.1, rapid bus in its own lanes x 1.0 and in traffic x 1.1.
# A route's minutes do not move along 1 / v, so the least route is searched on a grid of speeds (every 0.5 km/h from 5 to 80, with 24.8
#   and 37.8; for a sensitivity row every 2.5 km/h) and, where a pair's least route changes between two grid speeds,
#   at the speed where the two are equal (Code/lib/grid_search.R). The starts are shared among R workers (each start alone: the same
#   routes in any order). The metro alone: one search (its minutes do not depend on v).
# The rapid-bus station platforms: where a trip's first stop (by car or on foot) or last stop is one platform of a rapid-bus station with
#   another usable platform, every usable platform of that station is a start (or an end) of the option, each with its own leg; the
#   whole-trip choice takes, at each speed, the platform with the least total (a tie: the nearest platform, the 'base' row).
# Checks: the minutes rebuilt from the parts; the speed ranges cover 5 to 80 km/h with no gap or overlap; for 40 starts drawn at random
#   (every start in a test run), against a direct search at every grid speed and 20 more drawn at random, and at every speed where a
#   pair's route changes and 0.01 km/h either side.
#
# Serves: Table 1 (the routes at 37.8 km/h; 09_tables.R), the travel times and break-even speeds (Figures 2 to 4; 10_travel_times.R),
#   Supplementary Appendix Tables 2 and 3 and Figures 11 to 14 (the trips' first and last stops; 16 to 19, 21 and 22), the sensitivity
#   analysis (Appendix Figure 21; Code/sensitivity/) and the hour-of-the-week figure (Appendix Figure 23; Code/hour_of_week/).
# Inputs: the data record's networks/transit/ (transit_graph.rds, metro_entrance_access.csv, usable_places.csv, rapid_bus_segments.csv,
#   rapid_bus_segment_pieces.json, metro_hop_seconds.csv) and networks/car/car_end_points.csv; Data/waits_by_line.csv (a row's waits:
#   Data/waits_sensitivity_rows.csv); Data/google_walks_s<n>.csv (the walks, from Google Maps, of the homes
#   with no walk on the walking network); earlier steps' outputs (outputs/, else the data record's checkpoints/): car_distances_s<n>.rds,
#   car_stop_ends_s<n>.rds, same_building_pairs_s<n>.csv, straight_line_targets_s<n>.rds (the random clinics), home_stop_walks_s<n>.rds,
#   walk_clinic_stops_s<n>.rds, walk_clinic_nearest_s<n>.csv, dropoff_walks.csv.
# Outputs: outputs/routes_s<n>.rds (the main analysis) or outputs/sensitivity/routes_<label>_s<n>.rds (a row, carshort), with
#   the run's printed output beside it (..._log.txt); outputs/sensitivity/route_search_labels.csv (each label and its rule).
# Run from the repository's root (sample first; --nwk <n>: the R workers of the search and the checks, default 6):
#   Rscript Code/08_route_search.R 1                  the main analysis, sample 1 (about 16 min with 6 workers)
#   Rscript Code/08_route_search.R 1 --rule T6-2      a sensitivity row, by its label (or by its rule: main_ and its changes); 10 to 25 min
#   Rscript Code/08_route_search.R 1 --car shortest   the main rule on the shortest drives (every road weight 1): label carshort
#   Rscript Code/08_route_search.R 1 --time 40        a test: 40 starts drawn at random, searched and checked; no routes file written
# A row's changes, each a token after 'main_', joined by '_': nowt (every preference weight 1); stop<x> (x min at each stop and station a
#   ride passes); redv (cars in the red lanes: the red-lane pieces at v); walk<x> (each walking metre x / RATE min); chg<x> (x min a
#   change); wait.<column> (that column of Data/waits_sensitivity_rows.csv; '.' for '_'); g<x> (the grid every x km/h; a row every 2.5
#   unless named). A row whose checks fail (the direct search finds a route the grid missed) is run again
#   on the finer grid, its rule with _g0.5 added (label <row>_g0.5); sample 3's T18-10 row was run so.
# --car shortest: the car files of the shortest drives (sensitivity/car_distances_shortest_s<n>.rds, sensitivity/car_stop_ends_shortest_s<n>.rds,
#   sensitivity/same_building_pairs_shortest_s<n>.csv) in place of the main ones; the targets and the first stop and entrance by car chosen
#   again from them (the same seeds and random clinics); the routes of every start and end pair the main analysis's routes file holds taken
#   from it (a pair's routes depend on that pair alone; the same rule and inputs, checked), the new pairs searched; checked by searching
#   the pairs of 40 starts again together (identical in every column).
# Sample 3 (population-weighted homes) is restricted: its inputs are not deposited, and a run on it prints no single home's value.
source("Code/paths.R")
suppressMessages({ library(data.table); library(igraph); library(jsonlite) }); options(warn = 1, width = 250)
ARGS <- commandArgs(TRUE); SAMPLE <- as.integer(ARGS[1]); stopifnot(SAMPLE %in% c(1L, 3L)); RESTRICTED <- SAMPLE == 3L
TIMEN <- if ("--time" %in% ARGS) as.integer(ARGS[which(ARGS == "--time") + 1L]) else NA_integer_; stopifnot(is.na(TIMEN) || TIMEN > 0L)   # a test run: that many starts drawn at random, no routes file written
RULE <- if ("--rule" %in% ARGS) ARGS[which(ARGS == "--rule") + 1L] else "main"   # the rule, by name (section 4b): main, a row's label, or main_ and its changes
if (RESTRICTED) options(show.error.messages = FALSE, warning.expression = quote(cat("   (a warning was raised; its message is withheld for sample 3)\n")),   # sample 3: no error or warning text, which could hold a value
                     error = quote({ cat("STOPPED: the message is withheld for sample 3 (the last line above shows the step)\n"); q(status = 1) }))
NWK <- if ("--nwk" %in% ARGS) as.integer(ARGS[which(ARGS == "--nwk") + 1L]) else 6L; stopifnot(!is.na(NWK), NWK >= 1L)   # the R workers of the grid search and the checks
CARX <- if ("--car" %in% ARGS) ARGS[which(ARGS == "--car") + 1L] else NA_character_; CARSET <- sub(":.*$", "", CARX)   # --car shortest: see the top
stopifnot(is.na(CARSET) || (CARSET == "shortest" && RULE == "main" && is.na(TIMEN)))
REUSE <- !is.na(CARSET)   # --car: every pair the main run holds keeps its routes; the new pairs are searched
ROW_RULES <- local({   # the sensitivity rows' route searches, by label: the 11 single changes; the 16 all-together rows T<walk>-<change> (transit's best case:
  #   best-hour waits, 0.25 min at a stop) and C<walk>-<change> (the car's best case: worst-hour waits with three missed, 1 min at a stop, cars in the red lanes at v), 'n' with no weights
  B <- list(nowt = "nowt", wbest = "wait.best", wworst = "wait.worst", missed3 = "wait.missed3", stop0.25 = "stop0.25", stop1 = "stop1", redv = "redv",
            walk6 = "walk6", walk18 = "walk18", chg2 = "chg2", chg10 = "chg10")
  for (e in c("T", "C")) for (n in c(FALSE, TRUE)) for (w in c(6L, 18L)) for (cg in c(2L, 10L))
    B[[sprintf("%s%d-%d%s", e, w, cg, if (n) "n" else "")]] <- c(if (e == "T") c("wait.best", "stop0.25") else c("wait.worst.missed3", "stop1", "redv"), paste0("walk", w), paste0("chg", cg), if (n) "nowt")
  B })
if (RULE %in% names(ROW_RULES)) RULE <- paste0("main_", paste(ROW_RULES[[RULE]], collapse = "_"))   # a row named by its label
stopifnot(grepl("^main(_|$)", RULE))
label_of <- function(nm) {   # a row's label (the tokens in any order; '_g<step>' kept as given); any other name is filed under itself
  if (!grepl("^main_", nm)) return(nm)
  tk <- strsplit(sub("^main_", "", nm), "_", fixed = TRUE)[[1]]; g <- grep("^g[0-9.]+$", tk, value = TRUE); tk <- setdiff(tk, g); key <- function(x) paste(sort(x), collapse = "_")
  AL <- ROW_RULES; k <- which(vapply(AL, key, "") == key(tk)); if (length(k) != 1L) return(nm)
  paste0(names(AL)[k], if (length(g)) paste0("_", g) else "") }
FRULE <- if (!is.na(CARSET)) "carshort" else label_of(RULE)   # the label the run's files carry
if (is.na(TIMEN)) fwrite(data.table(label = c("main", "carshort", names(ROW_RULES)), rule = c("main", "main (with --car shortest)", paste0("main_", vapply(ROW_RULES, paste, "", collapse = "_")))),
  outp("sensitivity", "route_search_labels.csv"))   # the labels and their rules (the same every time)
F_OUT <- if (FRULE == "main") outp(sprintf("routes_s%d.rds", SAMPLE)) else outp("sensitivity", sprintf("routes_%s_s%d.rds", FRULE, SAMPLE))   # the routes file
F_LOG <- sub("[.]rds$", if (is.na(TIMEN)) "_log.txt" else sprintf("_test%d_log.txt", TIMEN), F_OUT)   # the run's printed output
if (is.na(TIMEN) && nchar(F_OUT) > 259L) stop(sprintf("the routes file would have a path of %d characters, more than Windows allows (259)", nchar(F_OUT)))
OUT <- character(0); P <- function(...) { s <- sprintf(...); cat(s, "\n", sep = ""); flush.console(); OUT <<- c(OUT, s) }
md5 <- md5_8   # (paths.R)
fm <- function(x, d = 0) formatC(x, format = "f", digits = d, big.mark = ","); pc <- function(a, b) sprintf("%.1f%%", 100 * a / b)
t0 <- Sys.time(); fmin <- function() as.numeric(Sys.time() - t0, units = "mins")
SEEDS <- list(`1` = c(Private = 20261210L, Public = 20261211L), `3` = c(Private = 20261212L, Public = 20261213L))   # the median coin flip
source(file.path(ROOT, "Code", "lib", "routing.R"))   # RIDES, ENDOK, MM_TR, build_valid_variant
FG <- need(drec("networks", "transit", "transit_graph.rds"), "1a36510c"); FAC <- need(drec("networks", "transit", "metro_entrance_access.csv"), "770329f0")
FPR <- need(drec("networks", "transit", "usable_places.csv"), "4e4f1866")
FW <- need(dat("waits_by_line.csv"), "7c102b09")
F39 <- ckpt("dropoff_walks.csv", "57f1be6d"); FCE <- need(drec("networks", "car", "car_end_points.csv"), "01c3643d")
FCS <- ckpt(sprintf("walk_clinic_stops_s%d.rds", SAMPLE), if (SAMPLE == 1L) "4a0e31b8"); FCN <- ckpt(sprintf("walk_clinic_nearest_s%d.csv", SAMPLE), if (SAMPLE == 1L) "70fade85")
FSG <- need(drec("networks", "transit", "rapid_bus_segments.csv"), "8394e835")   # the rapid-bus lanes; the metro hop seconds are read in section 4b
FAP <- ckpt(sprintf("car_distances_s%d.rds", SAMPLE), if (SAMPLE == 1L) "62866097"); FSE <- ckpt(sprintf("car_stop_ends_s%d.rds", SAMPLE), if (SAMPLE == 1L) "2e399f7d")
FTS <- ckpt(sprintf("straight_line_targets_s%d.rds", SAMPLE), if (SAMPLE == 1L) "7de604a5")   # its random draws of clinics
FSB <- ckpt(sprintf("same_building_pairs_s%d.csv", SAMPLE), if (SAMPLE == 1L) "3f213a8c")
F42 <- ckpt(sprintf("home_stop_walks_s%d.rds", SAMPLE), if (SAMPLE == 1L) "03a44e8d"); FGG <- need(dat(sprintf("google_walks_s%d.csv", SAMPLE)), if (SAMPLE == 1L) "313820e1")
CAR_MAIN <- c(all_pairs = md5(FAP), stop_ends = md5(FSE), same_building = md5(FSB))   # the main run's car files (above)
if (identical(CARSET, "shortest")) {   # --car shortest: the car files of the shortest drives (every road weight 1)
  FAP <- ckpt(sprintf("sensitivity/car_distances_shortest_s%d.rds", SAMPLE), if (SAMPLE == 1L) "79412662"); FSE <- ckpt(sprintf("sensitivity/car_stop_ends_shortest_s%d.rds", SAMPLE), if (SAMPLE == 1L) "23a22567")
  FSB <- ckpt(sprintf("sensitivity/same_building_pairs_shortest_s%d.csv", SAMPLE), if (SAMPLE == 1L) "3f213a8c") }
F_OLD <- if (!is.na(CARSET)) ckpt(sprintf("routes_s%d.rds", SAMPLE), if (SAMPLE == 1L) "566d0220") else NULL   # --car: the main run's routes
P("route search, run %s, sample %d%s. Inputs: transit network %s; entrance walks %s; usable stops %s; waits %s; drop-off walks %s; car ends %s; clinics' walks %s / %s; car distances %s; car ends used %s; random draws %s; same building %s; homes' walks %s; Google's walks %s; the rule '%s'; rapid-bus lanes %s",
  format(Sys.time(), "%d %b %Y %H:%M"), SAMPLE, if (is.na(TIMEN)) "" else sprintf(", TIMING RUN (%d starts)", TIMEN), md5(FG), md5(FAC), md5(FPR), md5(FW), md5(F39), md5(FCE), md5(FCS), md5(FCN),
  md5(FAP), md5(FSE), md5(FTS), md5(FSB), md5(F42), md5(FGG), RULE, md5(FSG))
if (!is.na(CARSET)) P("   --car %s (the shortest-drive check): car distances %s, car ends used %s, same building %s (the main run's: %s, %s, %s); the main run's routes, taken for every pair they hold: %s, MD5 %s",
  CARSET, md5(FAP), md5(FSE), md5(FSB), CAR_MAIN[["all_pairs"]], CAR_MAIN[["stop_ends"]], CAR_MAIN[["same_building"]], basename(F_OLD), md5(F_OLD))
utm_ll <- function(E, N, zone = 38) {   # UTM zone 38N to latitude and longitude (WGS 84), term by term
  a <- 6378137.0; f <- 1 / 298.257223563; k0 <- 0.9996; e2 <- f * (2 - f); ep2 <- e2 / (1 - e2); x <- E - 500000.0; M <- N / k0
  mu <- M / (a * (1 - e2 / 4 - 3 * e2^2 / 64 - 5 * e2^3 / 256)); e1 <- (1 - sqrt(1 - e2)) / (1 + sqrt(1 - e2))
  p1 <- mu + (3 * e1 / 2 - 27 * e1^3 / 32) * sin(2 * mu) + (21 * e1^2 / 16 - 55 * e1^4 / 32) * sin(4 * mu) + (151 * e1^3 / 96) * sin(6 * mu) + (1097 * e1^4 / 512) * sin(8 * mu)
  N1 <- a / sqrt(1 - e2 * sin(p1)^2); T1 <- tan(p1)^2; C1 <- ep2 * cos(p1)^2; R1 <- a * (1 - e2) / (1 - e2 * sin(p1)^2)^1.5; D_ <- x / (N1 * k0)
  lat <- p1 - (N1 * tan(p1) / R1) * (D_^2 / 2 - (5 + 3 * T1 + 10 * C1 - 4 * C1^2 - 9 * ep2) * D_^4 / 24 + (61 + 90 * T1 + 298 * C1 + 45 * T1^2 - 252 * ep2 - 3 * C1^2) * D_^6 / 720)
  lon <- (D_ - (1 + 2 * T1 + C1) * D_^3 / 6 + (5 - 2 * C1 + 28 * T1 - 3 * C1^2 + 8 * ep2 + 24 * T1^2) * D_^5 / 120) / cos(p1)
  list(lat = lat * (180 / pi), lon = (((zone - 1) * 6 - 180 + 3) * (pi / 180) + lon) * (180 / pi)) }
IM <- .Machine$integer.max
argmin <- function(X) { X[is.na(X)] <- IM; k <- max.col(-X, "first"); v <- X[cbind(seq_len(nrow(X)), k)]; list(k = ifelse(v == IM, NA_integer_, k), v = ifelse(v == IM, NA_real_, v / 10)) }

# ---- (1) the targets ----
AP <- readRDS(FAP); H <- as.character(AP$homes$id); CL <- as.character(AP$clinics$id); SC <- as.character(AP$stops$code); nH <- length(H)
VHC <- AP$car_home_to_clinic; stopifnot(identical(dim(VHC), c(nH, length(CL))), !anyNA(VHC), !anyDuplicated(SC))
CN <- fread(FCN, colClasses = list(character = c("id", "stop_foot", "entrance_foot_code"))); secC <- CN$sector[match(CL, CN$id)]
stopifnot(!anyNA(secC), sum(secC == "Private") == 732L, sum(secC == "Public") == 34L)
TRL <- list(); MEDX <- character(0)
for (sec in c("Private", "Public")) { j0 <- which(secC == sec); Vs <- VHC[, j0, drop = FALSE]; n <- ncol(Vs); s3 <- if (sec == "Private") "priv" else "pub"
  near <- max.col(-Vs, "first"); far <- max.col(Vs, "first")
  ordm <- t(apply(Vs, 1, order)); m1 <- ordm[, n / 2]; m2 <- ordm[, n / 2 + 1]     # clinics in order of the drive there (ties: facility-file order)
  set.seed(SEEDS[[as.character(SAMPLE)]][[sec]]); second <- runif(nH) < 0.5; med <- ifelse(second, m2, m1)   # the coin flip: one draw per home, in file order
  stopifnot(all(Vs[cbind(seq_len(nH), near)] <= Vs[cbind(seq_len(nH), m1)]), all(Vs[cbind(seq_len(nH), m2)] <= Vs[cbind(seq_len(nH), far)]))
  TRL[[length(TRL) + 1L]] <- data.table(home = H, dest_type = paste0("nearest_", s3), k = 0L, clinic = CL[j0[near]])
  TRL[[length(TRL) + 1L]] <- data.table(home = H, dest_type = paste0("median_", s3), k = 0L, clinic = CL[j0[med]])
  TRL[[length(TRL) + 1L]] <- data.table(home = H, dest_type = paste0("farthest_", s3), k = 0L, clinic = CL[j0[far]])
  MEDX <- c(MEDX, sprintf("%s: seed %d, the second middle clinic taken for %s of %s homes (the two middle drives equal for %s)", sec, SEEDS[[as.character(SAMPLE)]][[sec]],
                          fm(sum(second)), fm(nH), fm(sum(Vs[cbind(seq_len(nH), m1)] == Vs[cbind(seq_len(nH), m2)])))) }
TS <- readRDS(FTS); stopifnot(identical(as.character(TS$homes), H))
for (s3 in c("priv", "pub")) { D <- TS$draws_without[[s3]]; stopifnot(identical(dim(D), c(nH, 10L)), all(secC[match(D, CL)] == (if (s3 == "priv") "Private" else "Public")))
  stopifnot(all(apply(D, 1, function(r) !anyDuplicated(r))))
  TRL[[length(TRL) + 1L]] <- data.table(home = rep(H, 10L), dest_type = paste0("random_", s3), k = rep(1:10, each = nH), clinic = as.character(as.vector(D))) }
TR <- rbindlist(TRL); rm(TRL, TS); TR[, trip := .I]
P("\n(1) TARGETS: %s trips (%s homes x 26: nearest, median, farthest and 10 random of each sector); the median coin flip: %s", fm(nrow(TR)), fm(nH), paste(MEDX, collapse = "; "))

# ---- (2) the first and last legs ----
PR <- fread(FPR, colClasses = "character")[startsWith(place, "C:")][, code := sub("^C:", "", place)]
ok_s <- PR[start_ok == "TRUE", code]; ok_e <- PR[end_ok == "TRUE", code]; nmS <- setNames(PR$name, PR$code); stopifnot(all(ok_s %in% SC), all(ok_e %in% SC))
a <- argmin(AP$car_home_to_stop[, match(ok_s, SC)]); car_s <- ok_s[a$k]; car_s_m <- a$v
EE <- sub("^OSM ", "", AP$entrance_ends$code); a <- argmin(AP$car_home_to_entrance); car_e <- EE[a$k]; car_e_m <- a$v
# the car end used at a stop where the walk to the platform counts (the drop-off walks): the nearer of a stop's two ends by the drive (equal: the first)
SE <- readRDS(FSE); stopifnot(identical(as.character(SE$home_joins$id), H)); DO <- as.data.table(SE$drop_offs)
CE <- fread(FCE, colClasses = list(character = "code")); D39 <- fread(F39, colClasses = list(character = "code")); D39[, counted := !grepl("not counted", group)]
stopifnot(D39[counted == TRUE, .N] == 209L, D39[counted == FALSE, .N] == 6L)
X1 <- merge(D39[counted == TRUE, .(code, car_end_lat, car_end_lon, walk_m, group)], CE[, .(code, end_no, end_lat, end_lon)], by = "code", allow.cartesian = TRUE)[abs(car_end_lat - end_lat) < 1e-6 & abs(car_end_lon - end_lon) < 1e-6]
stopifnot(nrow(X1) == 209L, !anyDuplicated(X1[, .(code, end_no)]))
llD <- utm_ll(DO$ex, DO$ey); DO[, `:=`(lat = llD$lat, lon = llD$lon)]; xx <- CE[DO[code %in% X1$code], on = .(code, end_no)]
stopifnot(DO[!is.na(col2), .N] == 200L, nrow(xx) == 209L, !anyNA(xx$end_lat), all(abs(xx$end_lat - xx$lat) < 2e-6 & abs(xx$end_lon - xx$lon) < 2e-6))   # the counted stops' ends in the car stop ends file are those of car_end_points.csv
TWO <- DO[!is.na(col2), .(c1 = col2[end_no == 1L], c2 = col2[end_no == 2L]), by = code]
drop_h <- numeric(nH); end_h <- rep(NA_integer_, nH); hh <- which(car_s %in% X1$code)
h2 <- hh[car_s[hh] %in% TWO$code]; h1 <- setdiff(hh, h2); jt <- match(car_s[h2], TWO$code)
d1 <- SE$car_home_to_end2[cbind(h2, TWO$c1[jt])]; d2 <- SE$car_home_to_end2[cbind(h2, TWO$c2[jt])]
stopifnot(all(pmin(d1, d2, na.rm = TRUE) == round(car_s_m[h2] * 10)))   # the nearer end is the stop's drive in the car distances file
end_h[h2] <- ifelse(!is.na(d2) & (is.na(d1) | d2 < d1), 2L, 1L); end_h[h1] <- 1L; stopifnot(all(X1[code %in% car_s[h1], .N, by = code]$N == 1L))
drop_h[hh] <- X1$walk_m[match(paste(car_s[hh], end_h[hh]), paste(X1$code, X1$end_no))]; stopifnot(!anyNA(drop_h))
P("\n(2) FIRST LEG BY CAR: the nearest usable stop by the drive (median %s m) and the nearest metro entrance by the drive (median %s m); homes with no drive to a stop %d, to an entrance %d",
  fm(median(car_s_m, na.rm = TRUE)), fm(median(car_e_m, na.rm = TRUE)), sum(is.na(car_s)), sum(is.na(car_e)))
P("   the walk from where the car stops to the platform counted at the first stop (rapid-bus stops in the road's middle, Dirab Road's footbridge stops, the bus terminals): %s homes (median %s m; the two ends' drives equal for %d)",
  fm(length(hh)), fm(median(drop_h[hh]), 1), sum(d1 == d2, na.rm = TRUE))
HSW <- readRDS(F42); i42 <- match(H, rownames(HSW$home_stop_dm)); stopifnot(!anyNA(i42), identical(rownames(HSW$home_entrance_dm), rownames(HSW$home_stop_dm)))
MS <- HSW$home_stop_dm[i42, , drop = FALSE]; ME <- HSW$home_entrance_dm[i42, , drop = FALSE]; rm(HSW)
a <- argmin(MS[, match(ok_s, colnames(MS))]); foot_s <- ok_s[a$k]; foot_s_m <- a$v; any_s <- argmin(MS)$v
a <- argmin(ME); foot_e <- sub("^OSM ", "", colnames(ME)[a$k]); foot_e_m <- a$v; foot_src <- rep("walking network", nH)
GG <- fread(FGG, colClasses = list(character = c("home", "code")))
stopifnot(all(c("home", "kind", "code", "google_shortest_m") %in% names(GG)))
fsg <- logical(nH)   # the homes whose first stop on foot is Google's (for section 2b)
nowalk <- which(is.na(foot_s) | is.na(foot_e)); n_not_google <- sum(!(H[nowalk] %in% GG$home))
for (i in nowalk[H[nowalk] %in% GG$home]) { g1 <- GG[home == H[i] & kind == "stop" & code %in% ok_s][order(google_shortest_m)]; g2 <- GG[home == H[i] & kind == "metro entrance"][order(google_shortest_m)]
  if (is.na(foot_s[i]) && nrow(g1)) { foot_s[i] <- g1$code[1]; foot_s_m[i] <- g1$google_shortest_m[1]; fsg[i] <- TRUE }
  if (is.na(foot_e[i]) && nrow(g2)) { foot_e[i] <- sub("^OSM ", "", g2$code[1]); foot_e_m[i] <- g2$google_shortest_m[1] }
  foot_src[i] <- "Google" }
P("   homes with no walk to a usable stop or to an entrance on the walking network: %d (%d of them not among the homes whose walks were read from Google)", length(nowalk), n_not_google)
P("FIRST LEG ON FOOT: the nearest usable stop on foot (median %s m; for %s homes the nearest stop of any kind is not one a trip can usefully start from) and the nearest entrance on foot (median %s m); %d homes with no walk on the walking network take Google's walks (%s); still without a stop %d, an entrance %d",
  fm(median(foot_s_m, na.rm = TRUE)), fm(sum(!is.na(any_s) & !is.na(foot_s_m) & any_s < foot_s_m - 0.05)), fm(median(foot_e_m, na.rm = TRUE)), length(nowalk),
  if (RESTRICTED) "counts only" else paste(H[nowalk], collapse = ", "), sum(is.na(foot_s)), sum(is.na(foot_e)))
rm(ME); invisible(gc())   # MS: kept for section 2b
CS <- readRDS(FCS); jc <- match(CL, rownames(CS$stop_join)); stopifnot(!anyNA(jc), identical(rownames(CS$entrance_join), rownames(CS$stop_join)))
CS$stop_join <- CS$stop_join[jc, , drop = FALSE]; CS$entrance_join <- CS$entrance_join[jc, , drop = FALSE]
a <- argmin(CS$stop_join[, match(ok_e, colnames(CS$stop_join))]); end_s <- ok_e[a$k]; end_s_m <- a$v
a <- argmin(CS$entrance_join); end_e <- sub("^OSM ", "", colnames(CS$entrance_join)[a$k]); end_e_m <- a$v
ic <- match(CL, CN$id); same <- CN$stop_foot[ic] %in% ok_e
stopifnot(all(abs(end_s_m[same] - CN$stop_foot_walk[ic][same]) < 0.051), all(abs(end_e_m - CN$entrance_foot_walk[ic]) < 0.051))   # the same walks as the clinics' nearest-walk file
tS <- sum(same & end_s != CN$stop_foot[ic]); tE <- sum(end_e != sub("^OSM ", "", CN$entrance_foot_code[ic]))   # another stop or entrance at exactly the same walk (a tie)
P("LAST LEG: the clinic's nearest stop on foot that a bus reaches (median %s m; %d clinics whose nearest stop is not one take the next: up to %s m further) and its nearest metro entrance on foot (median %s m); both as the clinics' nearest-walk file where it applies (ties taken the other way: stops %d, entrances %d)",
  fm(median(end_s_m)), sum(!same), fm(max(end_s_m[!same] - CN$stop_foot_walk[ic][!same]), 1), fm(median(end_e_m)), tS, tE)

# ---- (2b) THE RAPID-BUS STATION PLATFORMS: where the nearest first stop (by car, on foot) or last stop (at the clinic) is one platform of a
#   rapid-bus station with another usable platform, every usable platform of that station, each with its own leg (a platform with no drive or walk to it left out) ----
BRTST <- unique(CE[kind == "BRT stop", .(code, station)]); stopifnot(!anyDuplicated(BRTST$code)); brtOf <- setNames(BRTST$station, BRTST$code)
stopifnot(nrow(BRTST) == 115L, uniqueN(BRTST$station) == 60L, BRTST[, .N, by = station][N >= 2L, .N] == 53L)
PLS <- split(BRTST[code %chin% ok_s, code], BRTST[code %chin% ok_s, station]); PLE <- split(BRTST[code %chin% ok_e, code], BRTST[code %chin% ok_e, station])   # the usable platforms
twins <- function(x, PL) { st <- unname(brtOf[x]); lapply(seq_along(x), function(i) { p <- if (is.na(st[i])) NULL else PL[[st[i]]]; if (length(p) >= 2L) p else character(0) }) }   # all the station's (the nearest too)
expand <- function(tw) { k <- which(lengths(tw) > 0L); data.table(i = rep(k, lengths(tw[k])), p = unlist(tw[k], use.names = FALSE)) }
drop_of <- function(h, p, dm) {   # the drop-off walk counted at platform p for home h, as for the nearest stop above (the drop-off walks' counted rows; a stop with two car ends: the nearer by the drive)
  out <- numeric(length(h)); k <- which(p %chin% X1$code); if (!length(k)) return(out)
  e <- rep(1L, length(k)); t2 <- which(p[k] %chin% TWO$code); t1 <- setdiff(seq_along(k), t2)
  if (length(t2)) { kk <- k[t2]; jt <- match(p[kk], TWO$code); d1 <- SE$car_home_to_end2[cbind(h[kk], TWO$c1[jt])]; d2 <- SE$car_home_to_end2[cbind(h[kk], TWO$c2[jt])]
    stopifnot(all(abs(pmin(d1, d2, na.rm = TRUE) - dm[kk]) < 1e-6)); e[t2] <- ifelse(!is.na(d2) & (is.na(d1) | d2 < d1), 2L, 1L) }   # the nearer end is the stop's drive
  if (length(t1)) stopifnot(all(X1[code %chin% p[k[t1]], .N, by = code]$N == 1L))
  out[k] <- X1$walk_m[match(paste(p[k], e), paste(X1$code, X1$end_no))]; stopifnot(!anyNA(out)); out }
VC <- expand(twins(car_s, PLS)); nC0 <- uniqueN(VC$i)   # BY CAR: each platform's own drive (the car distances), and its own drop-off walk
VC[, `:=`(dm = AP$car_home_to_stop[cbind(i, match(p, SC))], base = p == car_s[i])]
stopifnot(VC[, sum(base), by = i]$V1 == 1L, VC[base == TRUE, all(abs(dm - car_s_m[i] * 10) < 1e-6)])
nC_no <- VC[is.na(dm), .N]; VC <- VC[!is.na(dm)][, if (.N >= 2L) .SD, by = i]; VC[, `:=`(m = dm / 10, drop = drop_of(i, p, dm))]; VC[, dm0 := dm[base], by = i]
stopifnot(VC[base == TRUE, all(drop == drop_h[i])], all(VC$dm >= VC$dm0))   # the nearest platform: the drive and drop-off walk found above
GK <- GG[kind == "stop", .(gm = min(google_shortest_m)), by = .(home, code)]
VF <- expand(twins(foot_s, PLS)); nF0 <- uniqueN(VF$i)   # ON FOOT: each platform's own walk (the home-stop walks; Google's for the homes whose first stop on foot is Google's)
VF[, `:=`(m = ifelse(fsg[i], GK$gm[match(paste(H[i], p), paste(GK$home, GK$code))], MS[cbind(i, match(p, colnames(MS)))] / 10), base = p == foot_s[i])]
stopifnot(VF[, sum(base), by = i]$V1 == 1L, VF[base == TRUE, all(abs(m - foot_s_m[i]) < 1e-9)])
nF_no <- VF[is.na(m), .N]; VF <- VF[!is.na(m)][, if (.N >= 2L) .SD, by = i]; VF[, m0 := m[base], by = i]; stopifnot(all(VF$m >= VF$m0 - 1e-9))
VE <- expand(twins(end_s, PLE)); nE0 <- uniqueN(VE$i)   # AT THE CLINIC: each platform's own walk (the clinics' walks)
VE[, `:=`(dm = CS$stop_join[cbind(i, match(p, colnames(CS$stop_join)))], base = p == end_s[i])]
stopifnot(VE[, sum(base), by = i]$V1 == 1L, VE[base == TRUE, all(abs(dm - end_s_m[i] * 10) < 1e-6)])
nE_no <- VE[is.na(dm), .N]; VE <- VE[!is.na(dm)][, if (.N >= 2L) .SD, by = i]; VE[, m := dm / 10]; VE[, dm0 := dm[base], by = i]; stopifnot(all(VE$dm >= VE$dm0))
dC <- VC[base == FALSE, .(d = min(dm - dm0) / 10), by = i]$d; dF <- VF[base == FALSE, .(d = min(m - m0)), by = i]$d; dE <- VE[base == FALSE, .(d = min(dm - dm0) / 10), by = i]$d
big <- function(d) if (RESTRICTED) "withheld" else fm(max(d), 1)   # sample 3: no single home's value
P("\n(2b) THE RAPID-BUS STATION PLATFORMS: stations with two or more usable platforms %d for a start, %d for an end", sum(lengths(PLS) >= 2L), sum(lengths(PLE) >= 2L))
P("   by car: homes whose nearest usable stop by the drive is one platform of such a station %s (%s kept: another platform reached by a drive); with another platform the same drive %s, only longer drives %s (the nearest other: median %s m longer, largest %s m); platforms with a drop-off walk counted %s of %s (other platforms: %s)",
  fm(nC0), fm(uniqueN(VC$i)), fm(sum(dC == 0)), fm(sum(dC > 0)), fm(median(dC[dC > 0]), 1), big(dC[dC > 0]), fm(VC[drop > 0, .N]), fm(nrow(VC)), fm(VC[base == FALSE, .N]))
P("   on foot: homes %s (%s kept: another platform reached by a walk; of these with Google's walks %d); the nearest other platform: the same walk %d, longer %s (median %s m longer, largest %s m)",
  fm(nF0), fm(uniqueN(VF$i)), uniqueN(VF[fsg[i], i]), sum(dF == 0), fm(sum(dF > 0)), fm(median(dF[dF > 0]), 1), big(dF[dF > 0]))
P("   at the clinic: clinics %d (%d kept); the nearest other platform: the same walk %d, longer %d (median %s m longer, largest %s m)",
  nE0, uniqueN(VE$i), sum(dE == 0), sum(dE > 0), fm(median(dE[dE > 0]), 1), fm(max(dE), 1))
rm(MS); invisible(gc())

# ---- (3) the places, the same-place rules and the options ----
AC <- fread(FAC, colClasses = list(character = c("entrance", "entrance_code"))); STN <- unique(AC[, .(entrance, station)]); stopifnot(!anyDuplicated(STN$entrance)); stnOf <- setNames(STN$station, STN$entrance)
#   (the rapid-bus stations, BRTST and brtOf: section 2b)
stopifnot(all(na.omit(c(car_e, foot_e, end_e)) %in% names(stnOf)))
SBP <- fread(FSB, colClasses = list(character = "home")); SBK <- paste(SBP$home, SBP$clinic)
TK <- rbind(TR[, .(trip, home, dest_type, k, clinic, how = "by car")], TR[, .(trip, home, dest_type, k, clinic, how = "on foot")]); TK[, tk := .I]
ih <- match(TK$home, H); ic <- match(TK$clinic, CL); car <- TK$how == "by car"
TK[, `:=`(sb = ifelse(car, car_s[ih], foot_s[ih]), sb_m = ifelse(car, car_s_m[ih], foot_s_m[ih]), drop_m = ifelse(car, drop_h[ih], 0),
          se = ifelse(car, car_e[ih], foot_e[ih]), se_m = ifelse(car, car_e_m[ih], foot_e_m[ih]), first_on_foot_from = ifelse(car, NA_character_, foot_src[ih]),
          eb = end_s[ic], eb_m = end_s_m[ic], ee = end_e[ic], ee_m = end_e_m[ic])]
TK[, `:=`(sm = unname(stnOf[se]), em = unname(stnOf[ee]))]
TK[, `:=`(same_stn = sm == em, same_stop = sb == eb | (!is.na(brtOf[sb]) & !is.na(brtOf[eb]) & brtOf[sb] == brtOf[eb]), same_bldg = paste(home, clinic) %chin% SBK)]
TK[, status := fifelse(same_bldg, "same building (no trip)", fifelse(same_stn %in% TRUE & same_stop %in% TRUE, "same stop and station (no trip)", "trip"))]
OPT <- data.table(ord = 1:4, type = c("Metro-Metro", "Metro-Bus", "Bus-Metro", "Bus-Bus"), l1 = c("metro", "metro", "bus", "bus"), l3 = c("metro", "bus", "metro", "bus"))
O <- CJ(tk = TK[status == "trip", tk], ord = 1:4)[OPT, on = "ord"][TK[, .(tk, how, sb, se, eb, ee, same_stn, same_stop)], on = "tk", nomatch = NULL]
O <- O[!((type %in% c("Metro-Metro", "Bus-Metro") & same_stn %in% TRUE) | (type %in% c("Metro-Bus", "Bus-Bus") & same_stop %in% TRUE))]   # the same-place skips
O <- O[!((l1 == "bus" & is.na(sb)) | (l1 == "metro" & is.na(se)))]
# the legs, and THE PLATFORM ROWS (section 2b): an option that starts at a stop with another usable platform at its station has one row per platform (its
#   own leg 1 and drop-off walk), and one that ends at such a stop one row per platform (its own leg 3); 'base': the nearest platforms (var 1), the others
#   after it (var 2, 3, ...). In options, sb and eb are the row's own first and last stops (the trip's nearest: in trips)
tki <- match(O$tk, TK$tk)
O[, `:=`(L1 = ifelse(l1 == "bus", TK$sb_m[tki], TK$se_m[tki]), L3 = ifelse(l3 == "bus", TK$eb_m[tki], TK$ee_m[tki]), dropw = ifelse(l1 == "bus", TK$drop_m[tki], 0),
         hh = match(TK$home[tki], H), cc = match(TK$clinic[tki], CL))]
SV <- rbind(VC[, .(hh = i, how = "by car", p, pm = m, pdrop = drop, pb = base)], VF[, .(hh = i, how = "on foot", p, pm = m, pdrop = 0, pb = base)])
xs <- O$l1 == "bus" & paste(O$hh, O$how) %chin% unique(paste(SV$hh, SV$how))
A_ <- SV[O[xs], on = .(hh, how), allow.cartesian = TRUE]
stopifnot(A_[, sum(pb), by = .(tk, ord)]$V1 == 1L, A_[pb == TRUE, all(p == sb & abs(pm - L1) < 1e-9 & abs(pdrop - dropw) < 1e-9)])   # the nearest platform's row: the trip's own legs
A_[, `:=`(sb = p, L1 = pm, dropw = pdrop, bs = pb)][, c("p", "pm", "pdrop", "pb") := NULL]
O <- rbind(O[!xs][, bs := TRUE], A_, use.names = TRUE); rm(A_)
EV <- VE[, .(cc = i, q = p, qm = m, qb = base)]; xe <- O$l3 == "bus" & O$cc %in% EV$cc
B_ <- EV[O[xe], on = .(cc), allow.cartesian = TRUE]
stopifnot(B_[, sum(qb), by = .(tk, ord, sb)]$V1 == 1L, B_[qb == TRUE, all(q == eb & abs(qm - L3) < 1e-9)])
B_[, `:=`(eb = q, L3 = qm, be = qb)][, c("q", "qm", "qb") := NULL]
O <- rbind(O[!xe][, be := TRUE], B_, use.names = TRUE); rm(B_)
O[, base := bs & be][, c("bs", "be", "hh", "cc") := NULL]; O <- O[order(tk, ord, !base)]; O[, var := seq_len(.N), by = .(tk, ord)]
stopifnot(O[var == 1L, all(base)], O[, sum(base), by = .(tk, ord)]$V1 == 1L, !anyDuplicated(O[, .(tk, ord, sb, eb)]))
O[, `:=`(skey = ifelse(l1 == "bus", paste0("B:", sb), paste0("E:", se)), ekey = ifelse(l3 == "bus", paste0("B:", eb), paste0("E:", ee)))]
MO <- TK[status == "trip" & !(same_stn %in% TRUE) & !is.na(se), .(tk, skey = paste0("E:", se), ekey = paste0("E:", ee))]
setorder(O, tk, ord, var)
P("\n(3) TRIPS x the two ways to the first stop: %s; same building (no trip) %s; same stop and same station (no trip) %s; with options %s (options %s; metro-only %s)",
  fm(nrow(TK)), fm(TK[status == "same building (no trip)", .N]), fm(TK[status == "same stop and station (no trip)", .N]), fm(TK[status == "trip", .N]), fm(O[base == TRUE, .N]), fm(nrow(MO)))
P("   THE PLATFORM ROWS: options with another platform at the start or end %s of %s (trips %s: by car %s, on foot %s); rows in all %s (other platforms' rows %s: at the start %s, at the end %s, both %s)",
  fm(uniqueN(O[base == FALSE, .(tk, ord)])), fm(O[base == TRUE, .N]), fm(uniqueN(O[base == FALSE, tk])), fm(uniqueN(O[base == FALSE & how == "by car", tk])), fm(uniqueN(O[base == FALSE & how == "on foot", tk])),
  fm(nrow(O)), fm(O[base == FALSE, .N]), fm(O[base == FALSE & l1 == "bus" & (sb != TK$sb[match(tk, TK$tk)]) & !(l3 == "bus" & eb != TK$eb[match(tk, TK$tk)]), .N]),
  fm(O[base == FALSE & !(l1 == "bus" & sb != TK$sb[match(tk, TK$tk)]) & l3 == "bus" & eb != TK$eb[match(tk, TK$tk)], .N]),
  fm(O[base == FALSE & l1 == "bus" & sb != TK$sb[match(tk, TK$tk)] & l3 == "bus" & eb != TK$eb[match(tk, TK$tk)], .N]))

# THE CAR END of each by-car row (for the sensitivity analysis): end_no of car_end_points.csv that the row's drive goes to: its first stop's (sb), for the
#   100 rapid-bus platforms with two ends the nearer by the drive (as for the drive and the drop-off walk above), else that stop's one end; a metro first leg: the
#   first entrance's (se) one end; NA on foot
ce_of <- function(h, p) { e <- rep(1L, length(p)); t2 <- which(p %chin% TWO$code); if (!length(t2)) return(e); jt <- match(p[t2], TWO$code)
  d1 <- SE$car_home_to_end2[cbind(h[t2], TWO$c1[jt])]; d2 <- SE$car_home_to_end2[cbind(h[t2], TWO$c2[jt])]; e[t2] <- ifelse(!is.na(d2) & (is.na(d1) | d2 < d1), 2L, 1L); e }
stopifnot(CE[, .N, by = code][, all(N == fifelse(code %chin% TWO$code, 2L, 1L))])
kc <- which(O$how == "by car"); hc <- match(TK$home[match(O$tk[kc], TK$tk)], H); b1 <- O$l1[kc] == "bus"
stopifnot(!anyNA(hc), all(O$sb[kc][b1] %chin% CE$code), all(O$se[kc][!b1] %chin% sub("^OSM ", "", CE[kind == "metro entrance", code])))   # (car_end_points.csv: an entrance's code is its OSM id, mostly as 'OSM <id>')
O[, car_end := NA_integer_]; set(O, i = kc, j = "car_end", value = ifelse(b1, ce_of(hc, O$sb[kc]), 1L))
kx <- which(O$how == "by car" & O$base & O$l1 == "bus"); hx <- match(TK$home[match(O$tk[kx], TK$tk)], H); ix <- !is.na(end_h[hx]); stopifnot(all(O$car_end[kx[ix]] == end_h[hx[ix]]))   # = the end found above
P("   THE CAR END: by-car rows %s, at a stop's second end %s (rows at the %d rapid-bus platforms with two ends %s); checked against the drop-off walks' ends (%s rows)",
  fm(length(kc)), fm(sum(O$car_end[kc] == 2L)), nrow(TWO), fm(sum(O$sb[kc][b1] %chin% TWO$code)), fm(sum(ix)))
rm(kc, hc, b1, kx, hx, ix)

# ---- (4) the routes: the state graph (each node split by its transfer state: routing.R), with the start and end links; the route choice in section 4b ----
G0 <- readRDS(FG); g <- G0$g; NODES <- as.data.table(G0$nodes); rm(G0)
NB <- NODES[kind != "metro platform", .(node, code = sub("^C:", "", place))]
with_ends <- function(gg, src, snk, arrive) {
  el <- as.data.table(as_data_frame(gg, what = "edges"))[, .(from, to, weight, orig_eid)]
  a <- src[, .(from = paste0("SRC|", key), to = paste0(node, "@2"), weight = w, orig_eid = NA_integer_)]
  b <- snk[, .(from = paste0(node, arrive), to = paste0("SNK|", key), weight = w, orig_eid = NA_integer_), by = .(i = seq_len(nrow(snk)))][, i := NULL]
  graph_from_data_frame(rbind(el, a, b), directed = TRUE, vertices = data.frame(name = unique(c(V(gg)$name, a$from, b$to)))) }
LOOPSET <- c("loop's next run", "route's next run, walk")
prep2 <- function(gg, src, snk) {   # the state graph with the start and end links (the start and end sets given), and its lookups
  gA <- with_ends(build_valid_variant(gg, ENDOK), src, snk, c("@0", "@1m"))
  OE <- E(gA)$orig_eid; en <- ends(gA, E(gA), names = TRUE)
  TS <- ifelse(grepl("@", en[, 1]), sub("^.*@", "", en[, 1]), "src"); HS <- ifelse(grepl("@", en[, 2]), sub("^.*@", "", en[, 2]), "snk")
  S <- list(ET = as.character(E(gg)$edge_type), RD = as.numeric(E(gg)$real_distance), RT = as.character(E(gg)$route_type), WL = as.logical(E(gg)$walk),
            RK = as.character(E(gg)$unique_route_key), SET = as.character(E(gg)$set))
  ok <- !is.na(OE); isR <- ok & S$ET[OE] %in% RIDES; BF <- isR & TS != "0"
  BB <- BF & S$ET[OE] == "bus_route"; BB[is.na(BB)] <- FALSE; BM <- BF & S$ET[OE] == "metro_line"; BM[is.na(BM)] <- FALSE
  isW <- ok & S$WL[OE]; isW[is.na(isW)] <- FALSE; W0 <- E(gA)$weight
  stopifnot(all(abs(W0[isW] - 12 * S$RD[OE[isW]]) < 1e-6))   # the network's walking weight: 12
  LP <- ok & S$SET[OE] %in% LOOPSET; PEN <- ok & !isR & TS == "0" & HS != "1e" & !LP
  EL <- ends(gA, E(gA), names = FALSE); vb <- sub("@.*$", "", V(gA)$name); pl <- NODES$place[match(vb, NODES$node)]   # each point's place (0: the start and end links' own points)
  PLC <- unique(pl[!is.na(pl)]); VP <- match(pl, PLC); VP[is.na(VP)] <- 0L; TL <- EL[, 1]; HD <- EL[, 2]; cross <- which(VP[TL] > 0L & VP[HD] > 0L & VP[TL] != VP[HD])
  c(S, list(gA = gA, OE = OE, BB = BB, BM = BM, isW = isW, W0 = W0, isR = isR, LP = LP, PEN = PEN, VP = VP, PLC = PLC, TL = TL, HD = HD, VID = setNames(seq_along(vb), V(gA)$name),
            INTO = split(cross, factor(VP[HD[cross]], levels = seq_along(PLC))), OUTOF = split(cross, factor(VP[TL[cross]], levels = seq_along(PLC))))) }
seg_s <- function(D) { A <- 1.2; V <- 80 / 3.6; DCR <- V^2 / A; ifelse(D >= DCR, 2 * V / A + (D - DCR) / V, 2 * sqrt(D / A)) }
srcB <- unique(O[l1 == "bus", sb]); srcE <- unique(c(O[l1 == "metro", se], sub("^E:", "", MO$skey))); snkB <- unique(O[l3 == "bus", eb]); snkE <- unique(c(O[l3 == "metro", ee], sub("^E:", "", MO$ekey)))
stopifnot(all(srcB %in% NB$code), all(snkB %in% NB$code), all(srcE %in% AC$entrance), all(snkE %in% AC$entrance))
SRC <- rbind(NB[code %chin% srcB, .(key = paste0("B:", code), node, w = 0)], AC[entrance %chin% srcE, .(key = paste0("E:", entrance), node = platform_node, w = 12 * walk_m)])
SNK <- rbind(NB[code %chin% snkB, .(key = paste0("B:", code), node, w = 0)], AC[entrance %chin% snkE, .(key = paste0("E:", entrance), node = platform_node, w = 12 * walk_m)])
S <- prep2(g, SRC, SNK)
RW <- fread(FW); WV <- numeric(length(S$OE)); bo <- which(S$BB | S$BM); WV[bo] <- RW$wait_week[match(S$RK[S$OE[bo]], RW$key)]; stopifnot(!anyNA(WV)); S$WV <- WV
SR <- as.data.table(as_data_frame(g, what = "edges"))[edge_type == "bus_route" & route_type == "Standard"]
SD <- 37.8   # the all-day average road speed (km/h): the mean of TomTom's 2024 hourly speeds for Riyadh city from 5 am to midnight on every day of the week (TomTom Traffic Index, reference 20 of the article)
loop_places <- function(S, ep) { pl <- S$VP[S$HD[ep]]; pl <- pl[pl > 0L]; if (!length(pl)) return(integer(0))   # the places a route passes twice (a place met again after leaving it)
  v <- pl[c(TRUE, pl[-1] != pl[-length(pl)])]; unique(v[duplicated(v)]) }
loop_of <- function(S, p, pid, n) { out <- logical(n); if (!length(p)) return(out)   # the same, TRUE or FALSE for each of n routes (p: their links, pid: the route of each)
  pl <- S$VP[S$HD[p]]; k <- pl > 0L; x <- data.table(pid = pid[k], pl = pl[k]); if (!nrow(x)) return(out)
  x <- x[c(TRUE, x$pid[-1] != x$pid[-nrow(x)] | x$pl[-1] != x$pl[-nrow(x)])]; out[unique(x$pid[duplicated(x)])] <- TRUE; out }
lf_search <- function(S, WT, s, e, BIGW = 1e9, CAP = 5L) {   # the loopless search, a place for a node: the least-score route that passes no place twice
  vs <- S$VID[[paste0("SRC|", s)]]; ve <- S$VID[[paste0("SNK|", e)]]; ps <- unique(S$VP[S$HD[S$TL == vs]]); pe <- unique(S$VP[S$TL[S$HD == ve]])
  stopifnot(length(ps) == 1L, length(pe) == 1L, ps > 0L, pe > 0L)
  w <- WT; w[S$INTO[[ps]]] <- BIGW; w[S$OUTOF[[pe]]] <- BIGW   # first: no way back into the start place, none out of the end place
  N <- length(S$VP); nE <- length(w); crit <- integer(0)
  repeat {
    if (!length(crit)) ep <- as.integer(suppressWarnings(shortest_paths(S$gA, from = vs, to = ve, weights = w, output = "epath"))$epath[[1]])
    else { K <- length(crit); Bn <- 2L^K; bitv <- integer(length(S$PLC) + 1L); bitv[crit + 1L] <- seq_len(K)   # then a copy of the graph for each set of recorded places already passed
      hb <- bitv[S$VP[S$HD] + 1L]; ent <- hb > 0L & S$VP[S$TL] != S$VP[S$HD]
      b <- rep(0:(Bn - 1L), each = nE); ei <- rep(seq_len(nE), times = Bn)
      mask <- ifelse(ent[ei], bitwShiftL(1L, pmax(hb[ei], 1L) - 1L), 0L); keep <- bitwAnd(b, mask) == 0L; b2 <- bitwOr(b, mask)
      gp <- make_graph(rbind(S$TL[ei][keep] + b[keep] * N, S$HD[ei][keep] + b2[keep] * N), n = N * Bn, directed = TRUE); eik <- ei[keep]
      cand <- suppressWarnings(shortest_paths(gp, from = vs, to = ve + (0:(Bn - 1L)) * N, weights = w[eik], output = "epath"))$epath
      wt <- vapply(cand, function(q) if (length(q)) sum(w[eik[as.integer(q)]]) else Inf, 0); k <- which.min(wt)
      ep <- if (length(k) && is.finite(wt[k])) eik[as.integer(cand[[k]])] else integer(0) }
    if (!length(ep) || sum(w[ep]) >= BIGW / 2) return(integer(0))
    rp <- loop_places(S, ep); if (!length(rp)) return(ep)
    rn <- setdiff(rp, crit); stopifnot(length(rn) > 0L)
    if (length(crit) + length(rn) > CAP) return(NA_integer_)
    crit <- c(crit, rn) } }

# ---- (4b) the route choice at each traffic speed, under the bus ride rule (see the top) ----
RULE_BASE <- list(ACC = 1, BRK = 1, TOP_OWN = 100, CAP_AVG = 80, RED_AT_V = FALSE, BUS_STOP = 0.5, METRO_STOP = 0.5, METRO_VMAX = 80, W_MET = 0.9, W_STD = 1.1, W_OWN = 1.0,
  W_SH = 1.1, WALK_W = 12, CHANGE_MIN = 5, WAITS = "wait_week", GRID_STEP = 0.5)   # THE BUS RIDE RULE (the main analysis; see the top)
rule_of <- function(nm) {   # 'main', and its rows: 'main_' and the changes, each a token, joined by '_' (see the top)
  tk <- strsplit(sub("^main_?", "", nm), "_", fixed = TRUE)[[1]]; tk <- tk[nzchar(tk)]; r <- RULE_BASE; if (length(tk)) r$GRID_STEP <- 2.5; ty <- character(0)
  num <- function(t, p) { x <- suppressWarnings(as.numeric(sub(p, "", t))); stopifnot(length(x) == 1L, is.finite(x), x > 0); x }
  for (t in tk) { ty <- c(ty, sub("[0-9.]+$", "", sub("^wait\\..*$", "wait", t)))
    if (t == "nowt") { r$W_MET <- 1; r$W_STD <- 1; r$W_OWN <- 1; r$W_SH <- 1 }
    else if (grepl("^stop[0-9.]+$", t)) { r$BUS_STOP <- num(t, "^stop"); r$METRO_STOP <- r$BUS_STOP }
    else if (t == "redv") r$RED_AT_V <- TRUE
    else if (grepl("^walk[0-9.]+$", t)) r$WALK_W <- num(t, "^walk")
    else if (grepl("^chg[0-9.]+$", t)) r$CHANGE_MIN <- num(t, "^chg")
    else if (grepl("^wait(\\.[a-z0-9]+)+$", t)) r$WAITS <- gsub(".", "_", t, fixed = TRUE)
    else if (grepl("^g[0-9.]+$", t)) r$GRID_STEP <- num(t, "^g")
    else stop("the rule's name has an unknown change: ", t) }
  stopifnot(!anyDuplicated(ty)); r }
RU <- rule_of(RULE); BUS_STOP <- RU$BUS_STOP; METRO_STOP <- RU$METRO_STOP; METRO_VMAX <- RU$METRO_VMAX
WT <- c(MET = 1, STD = 1, OWN = 1, SH = 1); for (k in names(WT)) if (!is.null(RU[[paste0("W_", k)]])) WT[[k]] <- RU[[paste0("W_", k)]]   # the preference weights (1 unless the rule names them)
stopifnot(!anyNA(WT), all(WT > 0))
# the bus ride rule (bus_ride_rule.R): RATE from the standard buses' pace at 37.8 km/h with 0.5 min at each stop, in every row
source(file.path(ROOT, "Code", "lib", "bus_ride_rule.R"))
RATE <- 1.1 * sum(SR$real_distance) / (sum(std_s(SR$real_distance, SD, RU$ACC, RU$BRK)) / 60 + 0.5 * nrow(SR)); stopifnot(round(RATE, 4) == 415.4318)
if (RU$WAITS != "wait_week") {   # a row's waits: that column of the rows' waits file (its wait_week checked here against the main waits, every key)
  FWR <- need(dat("waits_sensitivity_rows.csv"), "31bf9e6b"); RW2 <- fread(FWR)
  stopifnot(RU$WAITS %in% names(RW2), !anyDuplicated(RW2$key), setequal(RW2$key, RW$key), max(abs(RW2$wait_week[match(RW$key, RW2$key)] - RW$wait_week)) < 1e-9)
  bo <- which(S$BB | S$BM); WV2 <- numeric(length(S$OE)); WV2[bo] <- RW2[[RU$WAITS]][match(S$RK[S$OE[bo]], RW2$key)]; stopifnot(!anyNA(WV2), all(WV2 >= 0)); S$WV <- WV2 }
CHANGE_MIN <- RU$CHANGE_MIN
WALK_MIN_PER_M <- RU$WALK_W / RATE; V_LO <- 5; V_HI <- 80; U_LO <- 1 / V_HI; U_HI <- 1 / V_LO   # every walk exactly WALK_W / RATE min a metre (12 in the main analysis), at every speed
V_GRID <- sort(unique(c(seq(5, 80, by = 2.5), 24.8, 37.8)))
nE0 <- ecount(g); EN0 <- ends(g, E(g), names = TRUE)
isStd0 <- S$ET == "bus_route" & S$RT %in% "Standard"; isBRT0 <- S$ET == "bus_route" & S$RT %in% "Rapid Transit"; isMet0 <- S$ET == "metro_line"
stopifnot(sum(isStd0) + sum(isBRT0) == sum(S$ET == "bus_route"), sum(isBRT0) == 114L)
# the rapid-bus lanes, ride by ride (rapid_bus_segments.csv: one row per rapid-bus ride between two stops, by direction and order; its length by lane kind)
SG <- fread(FSG, encoding = "UTF-8", colClasses = list(character = c("direction", "from_code", "to_code")))
kb <- which(isBRT0); ib1 <- match(EN0[kb, 1], NODES$node); ib2 <- match(EN0[kb, 2], NODES$node)
sq1 <- as.integer(sub("^.*:", "", EN0[kb, 1])); sq2 <- as.integer(sub("^.*:", "", EN0[kb, 2])); stopifnot(all(sq2 == sq1 + 1L), all(NODES$route[ib1] == NODES$route[ib2]))
jb <- match(paste(NODES$route[ib1], sq1), paste(SG$direction, SG$seq))
stopifnot(!anyNA(jb), !anyDuplicated(jb), length(jb) == nrow(SG), all(SG$from_code[jb] == NODES$code[ib1]), all(SG$to_code[jb] == NODES$code[ib2]))
# the lane kinds: busway = bus-only + unmapped (a busway the map does not hold as bus-only); red; shared; the unclear metres shared
#   out within their own segment in that segment's split of the other kinds (each kind x km / (km - unclear)); each ride's shares scaled to its length here
gapb <- abs(S$RD[kb] - 1000 * SG$km[jb]); den <- SG$busonly_km + SG$unmapped_km + SG$red_km + SG$shared_km
stopifnot(all(den > 0), all(abs(den - (SG$km - SG$unclear_km)) < 0.002))
OWN <- sum(SG$busonly_km + SG$unmapped_km + SG$red_km) / sum(SG$km - SG$unclear_km); stopifnot(round(100 * OWN, 2) == 69.84)   # the own-lane share (69.8%)
BW0 <- RED0 <- SH0 <- numeric(nE0)
BW0[kb] <- S$RD[kb] * (SG$busonly_km[jb] + SG$unmapped_km[jb]) / den[jb]; RED0[kb] <- S$RD[kb] * SG$red_km[jb] / den[jb]; SH0[kb] <- S$RD[kb] * SG$shared_km[jb] / den[jb]
stopifnot(all(abs(BW0[kb] + RED0[kb] + SH0[kb] - S$RD[kb]) < 1e-6))
# the metro hops: seconds from rest to rest at the rule's top speed (1.2 m/s2), read from the metro hop seconds file and checked here
seg_sv <- function(D, vmax) { A <- 1.2; V <- vmax / 3.6; DCR <- V^2 / A; ifelse(D >= DCR, 2 * V / A + (D - DCR) / V, 2 * sqrt(D / A)) }   # seg_s at any top speed
stopifnot(max(abs(seg_sv(c(100, 500, 2195), 80) - seg_s(c(100, 500, 2195)))) < 1e-12)
stopifnot(METRO_VMAX == 80); FHS <- need(drec("networks", "transit", "metro_hop_seconds.csv"), "464650a0")   # the hops' seconds at a top speed of 80 km/h
HSf <- fread(FHS); km_ <- which(isMet0); jm <- match(paste(EN0[km_, 1], EN0[km_, 2]), paste(HSf$from, HSf$to)); stopifnot(!anyNA(jm), !anyDuplicated(jm), length(jm) == nrow(HSf))
SM0 <- numeric(nE0); SM0[km_] <- HSf$seconds[jm]; gapm <- max(abs(HSf$seconds[jm] - seg_sv(S$RD[km_], METRO_VMAX)))
stopifnot(all(abs(HSf$metres[jm] - S$RD[km_]) < 0.06), gapm < 0.05)
# each link of the state graph: its fixed minutes (C0) and its minutes at traffic speed x v (D0)
oeA <- S$OE; okA <- !is.na(oeA); nA <- length(oeA); pick0 <- function(x0) { x <- numeric(nA); x[okA] <- x0[oeA[okA]]; x }
enA <- ends(S$gA, E(S$gA), names = TRUE); stopifnot(all(grepl("^SRC\\|", enA[!okA, 1]) | grepl("^SNK\\|", enA[!okA, 2])))   # every link with no network link is a start or end link
Mstd <- pick0(ifelse(isStd0, S$RD, 0)); Mbrt <- pick0(ifelse(isBRT0, S$RD, 0)); Mbw <- pick0(BW0); Mred <- pick0(RED0); Msh <- pick0(SH0); Mmet <- pick0(ifelse(isMet0, S$RD, 0)); Smet <- pick0(SM0)
Mlen <- pick0(S$RD); NB_ <- pick0(as.numeric(S$ET == "bus_route")); NM_ <- pick0(as.numeric(isMet0))
Wlk <- numeric(nA); Wlk[S$isW] <- S$RD[oeA[S$isW]]
ENT <- ifelse(okA, 0, S$W0 / 12)   # the walks into the first platform (start links) and out of the last (end links); 0 at a bus stop
DWl <- S$isR & !(S$BB | S$BM)       # a stop or station a ride passes (a ride link that is not a boarding: it leaves a stop the same ride came into)
DWb <- DWl & NB_ > 0; DWm <- DWl & NM_ > 0; stopifnot(all(DWl == (DWb | DWm)), !any(DWb & DWm))   # a bus stop (standard or rapid), a metro station
oth <- okA & !S$isR & !S$isW; stopifnot(all(S$W0[oth] == 0), all(S$W0[!okA] >= 0))   # every other link (a change at the same place, a loop's next run) costs nothing in itself
# the bus ride rule: the fixed minutes here (CHANGE_MIN a change); each standard hop's and rapid segment's minutes at v from bus_ride_rule.R (below)
C0 <- WT[["MET"]] * Smet / 60 + BUS_STOP * DWb + METRO_STOP * DWm + S$WV + CHANGE_MIN * S$PEN + WALK_MIN_PER_M * (Wlk + ENT); D0 <- numeric(nA); E0 <- numeric(nA)
nonM <- !is.na(S$OE) & !(S$ET[S$OE] %in% c("metro_line", MM_TR)); CM <- C0; CM[nonM] <- 1e12; DM <- D0; DM[nonM] <- 0; EM <- E0; EM[nonM] <- 0   # metro-only: every other link too heavy to use
stopifnot(!anyNA(C0), !anyNA(D0), !anyNA(E0), all(C0 >= 0), all(D0 >= 0), all(E0 >= 0), all(DM == 0), all(EM == 0))
# the rides' timing (bus_ride_rule.R) and the grid search (grid_search.R): each rapid segment's lane pieces, stretched to its ride's length here
FPC <- need(drec("networks", "transit", "rapid_bus_segment_pieces.json"), "71944488"); SP <- ride_segments(FPC, SG); SC <- numeric(SP$NSG); SC[jb] <- S$RD[kb] / SP$TOTM[jb]
isStdA <- Mstd > 0; brA <- which(okA)[isBRT0[oeA[okA]]]; segA <- integer(nA); segA[brA] <- jb[match(oeA[brA], kb)]; SEGM <- numeric(SP$NSG); SEGM[jb] <- S$RD[kb]   # SEGM: each segment's metres here
stopifnot(SP$NSG == nrow(SG), all(SC > 0.999 & SC < 1.001), all(segA[brA] > 0), setequal(brA, which(Mbrt > 0)))
TT3 <- vapply(c(24.8, 37.8, 80), function(v) sum(seg_tv(SP, v, SC, c(OWN = 1, SH = 1), RU$TOP_OWN, RU$CAP_AVG, RU$ACC, RU$BRK, RU$RED_AT_V)$T) / 60 + 0.5 * SP$NSG, 0)
stopifnot(max(abs(TT3 - if (RU$RED_AT_V) c(316.6, 263.0, 210.6) else c(292.3, 250.4, 208.9))) < 0.1)   # all 114 segments with 30 s at each: as checked for the bus ride rule
source(file.path(ROOT, "Code", "lib", "grid_search.R"))
VG <- sort(unique(c(seq(V_LO, V_HI, by = RU$GRID_STEP), 24.8, 37.8))); stopifnot(VG[1] == V_LO, VG[length(VG)] == V_HI)
WM <- vapply(VG, Wv, numeric(nA)); stopifnot(!anyNA(WM), all(WM >= 0), max(abs(WM[, which(VG == 37.8)] - Wv(37.8))) == 0)
P("\n(4) ROUTES AT EACH TRAFFIC SPEED, THE BUS RIDE RULE ('%s': %s): standard buses from rest to rest at each stop, speeding up and braking at %g and %g m/s2, top speed v; rapid buses by their lane pieces (%s, MD5 %s; %d segments, each stretched to its ride's length here, %.5f to %.5f): up to %g km/h in their own lanes (bus-only way, busway not mapped%s), %s, the unclear metres at the segment's blend, at most %g km/h on average over a segment; %.2f min at each bus stop or station a ride passes; the metro by its hops at a top speed of %.1f km/h (%d hops, %s, MD5 %s; largest gap to the rule %.3f s) and %.2f min at each station a ride passes; none where a ride starts or ends; each boarding's own wait (%s); every walk %.7f min a metre (%g / %.4f: RATE from the standard buses at 37.8 km/h with 0.5 min a stop); %g min a real change",
  RULE, paste(sprintf("%s %s", names(RU), unlist(RU)), collapse = ", "), RU$ACC, RU$BRK, basename(FPC), md5(FPC), SP$NSG, min(SC[jb]), max(SC[jb]), RU$TOP_OWN, if (RU$RED_AT_V) "" else ", red lane",
  if (RU$RED_AT_V) "red lanes and traffic at v (cars in the red lanes)" else "traffic at v", RU$CAP_AVG, BUS_STOP, METRO_VMAX, nrow(HSf), basename(FHS), md5(FHS), gapm, METRO_STOP,
  if (RU$WAITS == "wait_week") "the week's average" else sprintf("column %s of %s, MD5 %s", RU$WAITS, basename(FWR), md5(FWR)), WALK_MIN_PER_M, RU$WALK_W, RATE, CHANGE_MIN)
P("   the rapid buses' %d segments, moving and 30 s at each: %.1f, %.1f and %.1f min at 24.8, 37.8 and 80 km/h (as checked for the bus ride rule); the grid: %d speeds (every %g km/h from %g to %g, with 24.8 and 37.8)", SP$NSG, TT3[1], TT3[2], TT3[3], length(VG), RU$GRID_STEP, V_LO, V_HI)
if (any(WT != 1)) P("   PREFERENCE WEIGHTS on the riding minutes only (route choice; the travel times come from the parts, unweighted): metro x %g, standard bus x %g, rapid bus in its own lane x %g, in traffic x %g; stop minutes, waits, walks and changes unweighted", WT[["MET"]], WT[["STD"]], WT[["OWN"]], WT[["SH"]])
P("   rapid-bus rides matched to their lane rows %d of %d (largest length gap %.1f m); speeds %g to %g km/h, %s; state graph %s links; starts %s stops and %s entrances, ends %s stops and %s entrances",
  length(jb), sum(isBRT0), max(gapb), V_LO, V_HI, "on the grid and where a route changes", fm(nA), fm(length(srcB)), fm(length(srcE)), fm(length(snkB)), fm(length(snkE)))
CAPPED <- 0L; NSINGLE <- 0L; NLF <- 0L; T_MANY <- 0; T_ONE <- 0
wt_at <- function(CC, DD, u) CC + DD * u
OUTL <- split(seq_along(S$TL), factor(S$TL, levels = seq_len(vcount(S$gA))))   # each point's links out
vp2ep <- function(vp, W) { n <- length(vp); if (n < 2L) return(integer(0)); out <- integer(n - 1L)   # a route's links from its points: the least link between each two points in turn
  for (j in seq_len(n - 1L)) { k <- OUTL[[vp[j]]]; k <- k[S$HD[k] == vp[j + 1L]]; out[j] <- if (length(k) == 1L) k else k[which.min(W[k])] }; out }   # (the one the search took, or one of the same minutes)
loop1 <- function(p) { pl <- S$VP[S$HD[p]]; pl <- pl[pl > 0L]; if (length(pl) < 2L) return(FALSE); r <- pl[c(TRUE, pl[-1] != pl[-length(pl)])]; anyDuplicated(r) > 0L }   # loop_of for one route
many_paths <- function(W, s, ue) {   # one start, many ends: the least routes at these weights; a route that passes a place twice is searched again (the loop rule)
  #   (asked for as points, then each step's link: the same routes as asking igraph for the links, about five times faster; checked on 200 searches, and below against direct searches)
  vps <- suppressWarnings(shortest_paths(S$gA, from = S$VID[[paste0("SRC|", s)]], to = unname(S$VID[paste0("SNK|", ue)]), weights = W, output = "vpath"))$vpath
  ep <- lapply(vps, function(v) vp2ep(as.integer(v), W))
  lp <- if (length(ep) == 1L) loop1(ep[[1]]) else { L <- lengths(ep); loop_of(S, unlist(ep, use.names = FALSE), rep.int(seq_along(ep), L), length(ep)) }
  for (j in which(lp)) { r <- lf_search(S, W, s, ue[j]); NLF <<- NLF + 1L; if (anyNA(r)) { CAPPED <<- CAPPED + 1L; r <- integer(0) }; ep[[j]] <- r }
  for (j in which(lengths(ep) > 0L)) if (sum(W[ep[[j]]]) >= 1e11) ep[[j]] <- integer(0)
  ep }
many_paths_ep <- function(W, s, ue) {   # the same search asking igraph for the links: used only by the direct-search check in section 5, to stay independent of vp2ep
  ep <- lapply(suppressWarnings(shortest_paths(S$gA, from = paste0("SRC|", s), to = paste0("SNK|", ue), weights = W, output = "epath"))$epath, as.integer)
  L <- lengths(ep); p <- unlist(ep, use.names = FALSE); pid <- rep.int(seq_along(ep), L)
  for (j in which(loop_of(S, p, pid, length(ep)))) { r <- lf_search(S, W, s, ue[j]); if (anyNA(r)) r <- integer(0); ep[[j]] <- r }
  for (j in which(lengths(ep) > 0L)) if (sum(W[ep[[j]]]) >= 1e11) ep[[j]] <- integer(0)
  ep }
many_t <- function(W, s, ue) { t <- proc.time()[[3]]; r <- many_paths(W, s, ue); T_MANY <<- T_MANY + proc.time()[[3]] - t; r }
parts_min <- function(CC, DD, EE, ep) {   # each route's fixed minutes (A), its minutes at traffic speed x v (B), its minutes at the own-lane speed x that speed (Bo), and its parts
  n <- length(ep); L <- lengths(ep); p <- as.integer(unlist(ep, use.names = FALSE)); pid <- rep.int(seq_len(n), L)
  cols <- c("A", "B", "Bo", "len", "std", "brt", "bw", "red", "sh", "met", "met_s", "dwell_bus_n", "dwell_met_n", "wsum", "bb", "bm", "np", "nl", "walk", "nb", "nm")
  D <- as.data.table(setNames(rep(list(rep(NA_real_, n)), length(cols)), cols)); D[, `:=`(acc = NA_real_, ext = NA_real_, rtf = NA_character_, rtl = NA_character_, seq = NA_character_)]
  if (length(p)) {
    M <- cbind(A = CC[p], B = DD[p], Bo = EE[p], len = Mlen[p], std = Mstd[p], brt = Mbrt[p], bw = Mbw[p], red = Mred[p], sh = Msh[p], met = Mmet[p], met_s = Smet[p], dwell_bus_n = as.numeric(DWb[p]), dwell_met_n = as.numeric(DWm[p]),
               wsum = S$WV[p], bb = as.numeric(S$BB[p]), bm = as.numeric(S$BM[p]), np = as.numeric(S$PEN[p]), nl = as.numeric(S$LP[p]), walk = Wlk[p], nb = NB_[p], nm = NM_[p])
    R <- rowsum(M, pid); r <- as.integer(rownames(R)); for (cn in cols) set(D, i = r, j = cn, value = unname(R[, cn]))
    cl <- cumsum(L); hs <- which(L > 0); set(D, i = hs, j = "acc", value = ENT[p[cl[hs] - L[hs] + 1L]]); set(D, i = hs, j = "ext", value = ENT[p[cl[hs]]])
    oo <- S$OE[p]; k <- !is.na(oo); E1 <- data.table(pid = pid[k], et = S$ET[oo[k]], rt = S$RT[oo[k]], rk = S$RK[oo[k]])
    A1 <- E1[, .(rtf = rt[et == "bus_route"][1], rtl = rev(rt[et == "bus_route"])[1], seq = paste(rle(rk[et %in% RIDES])$values, collapse = ">")), by = pid]
    set(D, i = A1$pid, j = "rtf", value = A1$rtf); set(D, i = A1$pid, j = "rtl", value = A1$rtl); set(D, i = A1$pid, j = "seq", value = A1$seq) }
  D[, loop := loop_of(S, p, pid, n)]; D }
speed_tab <- function(CC, DD, EE, PAIRS, label) {   # the metro alone: its routes' minutes do not depend on the traffic speed, so the least route at one speed is the least at every speed
  SPL <- split(PAIRS$ekey, PAIRS$skey); out <- vector("list", length(SPL)); i <- 0L; t1 <- Sys.time(); ns0 <- NSINGLE; NLF <<- 0L; T_MANY <<- 0; T_ONE <<- 0
  for (s in names(SPL)) { ue <- SPL[[s]]; i <- i + 1L
    cand <- vector("list", length(ue))
    lo <- many_t(wt_at(CC, DD, U_LO), s, ue)
    for (j in seq_along(ue)) { pa <- lo[[j]]
      if (!length(pa)) { cand[[j]] <- list(list(p = integer(0), u1 = U_LO, u2 = U_HI)); next }   # no route at any speed
      cand[[j]] <- list(list(p = pa, u1 = U_LO, u2 = U_HI)) }
    k <- lengths(cand); eps <- unlist(lapply(cand, function(z) lapply(z, `[[`, "p")), recursive = FALSE)
    u1 <- unlist(lapply(cand, function(z) vapply(z, `[[`, 0, "u1"))); u2 <- unlist(lapply(cand, function(z) vapply(z, `[[`, 0, "u2")))
    out[[i]] <- cbind(data.table(skey = s, ekey = rep(ue, k), cand = sequence(k), n_cand = rep(k, k), v_from = 1 / u2, v_to = 1 / u1), parts_min(CC, DD, EE, eps))
    if (i %% 250 == 0) { cat(sprintf("   %s: %d of %d starts (%.1f min; single searches so far %s)\n", label, i, length(SPL), as.numeric(Sys.time() - t1, units = "mins"), fm(NSINGLE - ns0))); flush.console() } }
  R <- rbindlist(out); R[!is.na(A) & A >= 1e11, A := NA_real_]
  R[, `:=`(at_37_8 = v_from <= 37.8 & 37.8 <= v_to, at_24_8 = v_from <= 24.8 & 24.8 <= v_to)]   # the routes at the all-day speed (Table 1) and at the evening rush
  R[at_37_8 == TRUE, at_37_8 := cand == min(cand), by = .(skey, ekey)]; R[at_24_8 == TRUE, at_24_8 := cand == min(cand), by = .(skey, ekey)]   # exactly where the route changes: the faster traffic's route
  P("   %s: %s start and end pairs (no route %s); routes kept, each the least somewhere from %g to %g km/h: %s; pairs with one route at every speed %s, two %s, three or more %s (most %d); single searches %s; least routes that passed a place twice, searched again %s; time in the searches from one start to many ends %.1f s, in the single searches %.1f s (%.1f min in all)",
    label, fm(uniqueN(R[, .(skey, ekey)])), fm(R[is.na(A), .N]), V_LO, V_HI, fm(R[!is.na(A), .N]), fm(R[cand == 1 & n_cand == 1 & !is.na(A), .N]), fm(R[cand == 1 & n_cand == 2, .N]),
    fm(R[cand == 1 & n_cand >= 3, .N]), max(R$n_cand), fm(NSINGLE - ns0), fm(NLF), T_MANY, T_ONE, as.numeric(Sys.time() - t1, units = "mins"))
  R }
grid_tab <- function(PAIRS, label) {   # the grid search (grid_search.R) for every start of PAIRS, shared among NWK R workers: every route that is the least somewhere from V_LO to V_HI km/h
  #   (cand 1 the fastest traffic's; at exactly a change speed, the faster traffic's route), with each route's standard hops' metres (hops) and rapid segments
  #   (rows of SP, segs) in ride order; B and Bo NA (a route's minutes at v: route_min_rows in grid_search.R, bus_ride_min in bus_ride_rule.R)
  t1 <- Sys.time(); GR <- grid_run(PAIRS, NWK, CHUNK = 2L); cn <- GR$cnt; CNT_W <<- cn; CAPPED <<- CAPPED + as.integer(cn[["CAPPED"]]); stopifnot(length(GR$res) == uniqueN(PAIRS$skey))
  out <- lapply(GR$res, function(z) { pcs <- lapply(z$r, rev); k <- lengths(pcs); q <- unlist(pcs, recursive = FALSE); eps <- lapply(q, `[[`, "p")
    D <- cbind(data.table(skey = z$s, ekey = rep(z$ue, k), cand = sequence(k), n_cand = rep(k, k), v_from = vapply(q, `[[`, 0, "v1"), v_to = vapply(q, `[[`, 0, "v2")), parts_min(C0, D0, E0, eps))
    D[, `:=`(B = NA_real_, Bo = NA_real_)]; D[, hops := lapply(eps, function(e) Mstd[e][Mstd[e] > 0])]; D[, segs := lapply(eps, function(e) segA[e][segA[e] > 0])]; D })
  R <- rbindlist(out); rm(GR, out); R[!is.na(A) & A >= 1e11, A := NA_real_]
  stopifnot(setequal(unique(paste(R$skey, R$ekey)), unique(paste(PAIRS$skey, PAIRS$ekey))), !anyDuplicated(R[, .(skey, ekey, cand)]))
  R[, `:=`(at_37_8 = v_from <= 37.8 & 37.8 <= v_to, at_24_8 = v_from <= 24.8 & 24.8 <= v_to)]   # the routes at the all-day speed (Table 1) and at the evening rush
  R[at_37_8 == TRUE, at_37_8 := cand == min(cand), by = .(skey, ekey)]; R[at_24_8 == TRUE, at_24_8 := cand == min(cand), by = .(skey, ekey)]   # exactly where the route changes: the faster traffic's route
  P("   %s: %s start and end pairs (no route %s); routes kept, each the least somewhere from %g to %g km/h: %s; pairs with one route at every speed %s, two %s, three or more %s (most %d); %.1f min with %d R workers",
    label, fm(uniqueN(R[, .(skey, ekey)])), fm(R[is.na(A), .N]), V_LO, V_HI, fm(R[!is.na(A), .N]), fm(R[cand == 1 & n_cand == 1 & !is.na(A), .N]), fm(R[cand == 1 & n_cand == 2, .N]),
    fm(R[cand == 1 & n_cand >= 3, .N]), max(R$n_cand), as.numeric(Sys.time() - t1, units = "mins"), NWK)
  P("   %s, the grid search: %d grid speeds; at each, the least minutes from each start to all its ends (%.1f min of the workers' time); where no kept route gave them, route searches %s (routes passing no place twice %s, the same links as a kept one %s); least routes that passed a place twice: searched with no way out of the end's place %s, copies of the graph for the recorded places made %s and searched %s, a kept route the least by the bound %s, new routes %s, more than 5 places %s, pairs whose every route passes a place twice (no route) %s; where a pair's least route changes between two grid speeds %s (the speed where the two are equal: %s evaluations), a better route possible there %s, found and kept %s, another kept route the least there %s (%.1f min of the workers' time in all)",
    label, length(VG), cn[["T_D"]] / 60, fm(cn[["N_P1"]]), fm(cn[["N_NEW1"]]), fm(cn[["N_LK"]]), fm(cn[["N_D2"]]), fm(cn[["N_GPB"]]), fm(cn[["N_GPD"]]), fm(cn[["N_BND"]]), fm(cn[["N_LFNEW"]]), fm(cn[["CAPPED"]]), fm(cn[["N_NOLF"]]),
    fm(cn[["N_SW"]]), fm(cn[["N_EVAL"]]), fm(cn[["N_SWS"]]), fm(cn[["N_SWNEW"]]), fm(cn[["N_THIRD"]]), (cn[["T_D"]] + cn[["T_MP"]] + cn[["T_SW"]]) / 60)
  R }
PF <- unique(O[, .(skey, ekey)]); PM <- unique(MO[, .(skey, ekey)]); NST <- uniqueN(PF$skey); NPF <- nrow(PF)
PF0 <- unique(O[base == TRUE, .(skey, ekey)]); kF <- paste(PF$skey, PF$ekey)   # the nearest platforms' pairs
P("   start and end pairs %s from %s starts (the nearest platforms' pairs %s; pairs only from the other platforms' rows %s)", fm(NPF), fm(NST), fm(nrow(PF0)), fm(NPF - nrow(PF0)))
if (!is.na(CARSET)) {   # --car shortest: the main run (the same rule, search and inputs but the three car files) and the trips whose clinic or first stop changed
  OLD <- readRDS(F_OLD); op <- OLD$params
  stopifnot(all(vapply(names(RU), function(nm) identical(op[[nm]], RU[[nm]]), NA)), identical(op$PREF_WEIGHTS, WT), op$RATE == RATE, op$WALK_MIN_PER_M == WALK_MIN_PER_M, identical(op$GRID_SPEEDS, VG),
            identical(unname(unlist(op$inputs[c("graph", "usable", "segments")])), c(md5(FG), md5(FPR), md5(FSG))), sub("^.* ", "", op$inputs$metro_hops) == md5(FHS), sub("^.* ", "", op$RIDE_TIMING$segment_pieces) == md5(FPC),
            isTRUE(all.equal(op$RIDE_TIMING$SP, SP, tolerance = 0)), isTRUE(all.equal(op$RIDE_TIMING$SC, SC, tolerance = 0)), isTRUE(all.equal(op$RIDE_TIMING$SEGM, SEGM, tolerance = 0)))   # (the waits: checked through the routes, below)
  T0 <- OLD$trips; kk <- c("home", "dest_type", "k", "how"); stopifnot(nrow(T0) == nrow(TK), isTRUE(all.equal(T0[, ..kk], TK[, ..kk], check.attributes = FALSE)))   # the same trips, row by row
  stopifnot(identical(T0$clinic[T0$k >= 1L], TK$clinic[TK$k >= 1L]))   # the random clinics unchanged
  dif <- function(a, b) !((is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & a == b))
  z <- TK$how == "by car" & TK$k == 0L; ct <- data.table(dest_type = TK$dest_type[z], ch = dif(TK$clinic[z], T0$clinic[z]))[, .(n = sum(ch)), by = dest_type]   # each home once a target
  z <- TK$how == "by car"; cs <- unique(data.table(home = TK$home[z], s1 = TK$sb[z], s0 = T0$sb[z], e1 = TK$se[z], e0 = T0$se[z], d1 = TK$drop_m[z], d0 = T0$drop_m[z])); stopifnot(!anyDuplicated(cs$home))   # one first stop and entrance by car a home
  CARCH <- list(clinic = setNames(ct$n, ct$dest_type), first_stop = sum(dif(cs$s1, cs$s0)), first_entrance = sum(dif(cs$e1, cs$e0)), either = sum(dif(cs$s1, cs$s0) | dif(cs$e1, cs$e0)),
                drop_walk_only = sum(!dif(cs$s1, cs$s0) & dif(cs$d1, cs$d0)), homes = nH)
  P("   --car %s: homes (of %s) with another clinic: %s; by car, homes with another first stop %s, another first entrance %s, either %s; the same first stop but another drop-off walk %s; the random clinics unchanged",
    CARSET, fm(nH), paste(sprintf("%s %s", ct$dest_type, fm(ct$n)), collapse = ", "), fm(CARCH$first_stop), fm(CARCH$first_entrance), fm(CARCH$either), fm(CARCH$drop_walk_only))
  kO <- unique(paste(OLD$routes$skey, OLD$routes$ekey)); PFn <- PF[!(kF %chin% kO)]
  P("   the main run holds %s of the %s pairs; NEW PAIRS TO SEARCH %s, from %s starts (%s of them starts the main run did not have); the main run's pairs no longer needed %s",
    fm(sum(kF %chin% kO)), fm(NPF), fm(nrow(PFn)), fm(uniqueN(PFn$skey)), fm(sum(!(unique(PFn$skey) %chin% OLD$routes$skey))), fm(sum(!(kO %chin% kF))))
  OLD$trips <- NULL; OLD$options <- NULL; rm(T0); invisible(gc())
}
if (!is.na(TIMEN)) { set.seed(20261214L); ks <- sample(unique(PF$skey), min(TIMEN, NST)); PF <- PF[skey %chin% ks]; PM <- PM[skey %chin% ks]
  if (!nrow(PM)) PM <- unique(MO[, .(skey, ekey)])[skey == skey[1]]
  P("   TIMING RUN: %d of %s starts drawn at random (seed 20261214), with %s of the %s start and end pairs; %s pairs on the metro alone", length(ks), fm(NST), fm(nrow(PF)), fm(NPF), fm(nrow(PM))) }
if (!is.na(CARSET)) {   # --car shortest: the new pairs searched; the others' routes taken from the main run; then 40 starts with both kinds searched again with all their pairs together
  tA <- Sys.time(); RFn <- if (nrow(PFn)) grid_tab(PFn, "every link, THE NEW PAIRS") else OLD$routes[0]; tRF <- as.numeric(Sys.time() - tA, units = "mins"); nsRF <- NA_integer_; CNT_NEW <- if (nrow(PFn)) CNT_W else NULL
  stopifnot(identical(names(RFn), names(OLD$routes)))
  RF <- rbind(OLD$routes[paste(skey, ekey) %chin% kF], RFn); stopifnot(!anyDuplicated(RF[, .(skey, ekey, cand)]), setequal(unique(paste(RF$skey, RF$ekey)), kF))
  RM <- speed_tab(CM, DM, EM, PM, "the metro alone"); RM[, `:=`(hops = rep(list(numeric(0)), .N), segs = rep(list(integer(0)), .N))]; setcolorder(RM, names(RF))
  both <- intersect(unique(PFn$skey), unique(PF$skey[kF %chin% kO])); set.seed(20261217L); rs <- if (length(both)) sample(both, min(40L, length(both))) else sample(unique(PF$skey), min(40L, NST))
  RC <- grid_tab(PF[skey %chin% rs], sprintf("THE REUSE CHECK (%d starts%s, every pair searched again together)", length(rs), if (length(both)) " with pairs from the main run and new pairs" else " drawn at random; no new pairs"))
  a <- RF[skey %chin% rs][order(skey, ekey, cand)]; b <- RC[order(skey, ekey, cand)]; diffc <- names(a)[!vapply(names(a), function(cn) identical(a[[cn]], b[[cn]]), TRUE)]
  P("   THE REUSE CHECK: %s pairs (%s from the main run, %s new), %s routes: identical to the routes kept in every column: %s", fm(nrow(unique(b[, .(skey, ekey)]))),
    fm(sum(unique(paste(b$skey, b$ekey)) %chin% kO)), fm(sum(!(unique(paste(b$skey, b$ekey)) %chin% kO))), fm(nrow(b)), if (length(diffc) || nrow(a) != nrow(b)) paste("NO:", paste(diffc, collapse = ", ")) else "TRUE")
  stopifnot(nrow(a) == nrow(b), !length(diffc)); CNT_W <- CNT_NEW; rm(RC, a, b); OLD$routes <- NULL; invisible(gc())
  o <- order(RF$skey, match(paste(RF$skey, RF$ekey), kF), RF$cand, method = "radix"); RF <- RF[o]; rm(o)   # the rows in a fresh run's order (by start, then pair as in the options, then cand)
} else { tA <- Sys.time(); RF <- grid_tab(PF, "every link"); tRF <- as.numeric(Sys.time() - tA, units = "mins"); nsRF <- NA_integer_   # the grid search
  RM <- speed_tab(CM, DM, EM, PM, "the metro alone"); RM[, `:=`(hops = rep(list(numeric(0)), .N), segs = rep(list(integer(0)), .N))]; setcolorder(RM, names(RF)) }   # (no bus: its minutes do not depend on v)
stopifnot(CAPPED == 0L, !any(RF$loop[!is.na(RF$A)]), !any(RM$loop[!is.na(RM$A)]), RM[!is.na(A), all(B == 0 & Bo == 0 & std + brt == 0)], all(RM$n_cand == 1L))
stopifnot(RF[!is.na(A), all(nb + nm >= 1)], RM[!is.na(A), all(nm >= 1)])   # leg 2 rides at least once
P("   pairs with no route at any speed: every link %s, the metro alone %s; every route rides at least one bus or train (leg 2): TRUE (%.1f min)", fm(RF[is.na(A), .N]), fm(RM[is.na(A), .N]), fmin())

# ---- (5) checks ----
chk_parts <- function(R) { x <- R[!is.na(A)]
  c(A = max(abs(x$A - (WT[["MET"]] * x$met_s / 60 + BUS_STOP * x$dwell_bus_n + METRO_STOP * x$dwell_met_n + x$wsum + CHANGE_MIN * x$np + WALK_MIN_PER_M * (x$walk + x$acc + x$ext)))),
    B = max(0, abs(vapply(x$hops, sum, 0) - x$std)), Bo = max(0, abs(vapply(x$segs, function(g) sum(SEGM[g]), 0) - x$brt)), brt = max(abs(x$brt - (x$bw + x$red + x$sh)))) }   # B, Bo: the hops' and segments' metres
c1 <- chk_parts(RF); c2 <- chk_parts(RM)
cover <- RF[!is.na(A)][order(skey, ekey, cand)][, .(ok = abs(v_to[1] - V_HI) < 1e-9 & abs(v_from[.N] - V_LO) < 1e-9 & all(abs(v_from[-.N] - v_to[-1]) < 1e-9) & all(v_from < v_to)), by = .(skey, ekey)]
P("\n(5) CHECKS: minutes rebuilt from the parts, largest gaps: every link A %.2e, B %.2e, Bo %.2e, rapid-bus lanes %.2e; the metro alone A %.2e; the speed ranges cover %g to %g km/h with no gap or overlap: %s of %s pairs",
  c1[["A"]], c1[["B"]], c1[["Bo"]], c1[["brt"]], c2[["A"]], V_LO, V_HI, fm(sum(cover$ok)), fm(nrow(cover)))
P("   (the bus ride rule: in place of B and Bo, each route's standard hops' metres against its standard-bus metres, and its rapid segments' metres against its rapid-bus metres)")
stopifnot(c1 < 1e-6, c2[["A"]] < 1e-6, all(cover$ok))
set.seed(20261215L); us_all <- if (REUSE && nrow(PFn)) unique(PFn$skey) else unique(RF$skey); cs <- if (!is.na(TIMEN)) us_all else sample(us_all, min(40L, length(us_all)))   # --car: 40 of the starts with new pairs
V_CHK <- V_GRID
set.seed(20261216L); V_CHK <- sort(unique(c(V_CHK, round(runif(20L, V_LO, V_HI), 3))))   # and 20 speeds more, drawn at random
CHK_LABEL <- sprintf("%d speeds (%s km/h)", length(V_CHK), paste(V_CHK, collapse = ", "))
chk_globals <- function(fns) {   # the objects of this R process's own workspace that the functions fns use, followed through the functions they call (codetools)
  seen <- character(0); todo <- fns
  while (length(todo)) { f <- todo[1L]; todo <- todo[-1L]; if (f %in% seen) next; seen <- c(seen, f); o <- get(f, envir = globalenv())
    if (is.function(o)) { g <- codetools::findGlobals(o); todo <- c(todo, g[vapply(g, exists, NA, envir = globalenv(), inherits = FALSE)]) } }
  seen }
chk_start <- function(s, x, ue, xc, V_CHK, V_LO, V_HI) {   # one start's two checks: x its kept routes, ue its ends, xc the routes of its pairs with a change
  x <- data.table::copy(x); worst <- 0; worst_cover <- 0; ncmp <- 0L
  for (v in V_CHK) { TW <- TWv(v); W <- Wv(v, TW); x[, m_ := route_min_rows(A, hops, segs, v, TW)]; ep <- many_paths_ep(W, s, ue); direct <- vapply(ep, function(p) if (length(p)) sum(W[p]) else NA_real_, 0)
    kept <- x[, .(best = min(m_), cov = m_[which(v_from - 1e-9 <= v & v <= v_to + 1e-9)[1]]), by = ekey]; j <- match(ue, kept$ekey)
    stopifnot(identical(is.na(direct), is.na(j)))
    worst <- max(worst, abs(direct - kept$best[j]), na.rm = TRUE); worst_cover <- max(worst_cover, abs(kept$cov[j] - kept$best[j]), na.rm = TRUE); ncmp <- ncmp + sum(!is.na(direct)) }
  cw <- 0; cc <- 0; nch <- 0L; npch <- 0L
  if (nrow(xc)) { ch <- xc[cand > 1, .(ekey, vc = v_to)]; npch <- uniqueN(ch$ekey)
    for (r in seq_len(nrow(ch))) { xe <- xc[ekey == ch$ekey[r]]
      for (v in unique(pmin(V_HI, pmax(V_LO, ch$vc[r] + c(-0.01, 0, 0.01))))) {
        TW <- TWv(v); W <- Wv(v, TW); p <- many_paths_ep(W, s, ch$ekey[r])[[1]]; stopifnot(length(p) > 0L); d <- sum(W[p])
        m <- route_min_rows(xe$A, xe$hops, xe$segs, v, TW); cv <- m[which(xe$v_from - 1e-9 <= v & v <= xe$v_to + 1e-9)[1]]
        cw <- max(cw, abs(d - min(m))); cc <- max(cc, abs(cv - min(m))); nch <- nch + 1L } } }
  c(worst = worst, worst_cover = worst_cover, ncmp = ncmp, cw = cw, cc = cc, nch = nch, npch = npch) }
chk_task <- function(k) chk_start(k$s, k$x, k$ue, k$xc, V_CHK, V_LO, V_HI)
# the two checks, start by start in NWK R workers at once (in this process when NWK is 1)
t2 <- Sys.time()
CK <- lapply(cs, function(s) list(s = s, x = RF[skey == s & !is.na(A)], ue = unique(RF[skey == s, ekey]), xc = RF[skey == s & !is.na(A) & n_cand > 1]))
if (NWK > 1L) { cl <- parallel::makeCluster(NWK); CGL <- c(chk_globals("chk_start"), "V_CHK", "V_LO", "V_HI")
  R5 <- tryCatch({ parallel::clusterExport(cl, CGL, envir = globalenv()); parallel::clusterEvalQ(cl, suppressMessages({ library(data.table); library(igraph) }))
    parallel::parLapplyLB(cl, CK, chk_task, chunk.size = 1L) }, finally = parallel::stopCluster(cl))
} else R5 <- lapply(CK, chk_task)
R5 <- do.call(rbind, R5); worst <- max(R5[, "worst"]); worst_cover <- max(R5[, "worst_cover"]); ncmp <- sum(R5[, "ncmp"]); cw <- max(R5[, "cw"]); cc <- max(R5[, "cc"]); nch <- sum(R5[, "nch"]); npch <- sum(R5[, "npch"])
P("   against a direct search (igraph's own links) at each of %s, for %s starts (%s pair and speed checks): the least minutes kept and found, largest gap %.2e min; the route kept for the speed's range is the least, largest gap %.2e min",
  CHK_LABEL, fm(length(cs)), fm(ncmp), worst, worst_cover)
P("   at every speed where a pair's route changes, and 0.01 km/h either side (%s pairs with a change, %s checks): the least minutes kept and found, largest gap %.2e min; the route kept for the speed's range is the least, largest gap %.2e min (both checks %.1f min, in %d R process%s)",
  fm(npch), fm(nch), cw, cc, as.numeric(Sys.time() - t2, units = "mins"), NWK, if (NWK > 1L) "es" else "")
stopifnot(worst < 1e-6, worst_cover < 1e-6, cw < 1e-6, cc < 1e-6)
if (!is.na(TIMEN)) {
  P("\nTIMING RUN, sample %d: %d starts searched in %.2f min with every link (%s single searches) -> about %.0f min for all %s starts; nothing written but this output (%.1f min in all)",
    SAMPLE, length(ks), tRF, fm(nsRF), tRF / length(ks) * NST, fm(NST), fmin())
  writeLines(OUT, F_LOG); quit(save = "no") }

# ---- (6) the options' first and last legs, and results ----
tki <- match(O$tk, TK$tk); b <- O$base   # the legs: set in section 3, each platform row its own; the nearest platforms' rows: the trip's own legs
stopifnot(identical(O$L1[b], ifelse(O$l1[b] == "bus", TK$sb_m[tki[b]], TK$se_m[tki[b]])), identical(O$L3[b], ifelse(O$l3[b] == "bus", TK$eb_m[tki[b]], TK$ee_m[tki[b]])),
          identical(O$dropw[b], ifelse(O$l1[b] == "bus", TK$drop_m[tki[b]], 0)), !anyNA(O$L1), !anyNA(O$L3), !anyNA(O$dropw))
MO[, `:=`(how = TK$how[match(tk, TK$tk)], L1 = TK$se_m[match(tk, TK$tk)], L3 = TK$ee_m[match(tk, TK$tk)])]
O[, n_routes := RF[, .(n = max(n_cand)), by = .(skey, ekey)][O, on = .(skey, ekey), n]]; stopifnot(!anyNA(O$n_routes))
P("\n(6) RESULTS, sample %d: trips %s (with options %s); option rows %s (the nearest platforms %s, other platforms %s), of which their start and end pair has one route at every speed %s, two %s, three or more %s; no route at any speed %s (the nearest platforms %s); metro-only trips %s (one route at every speed)",
  SAMPLE, fm(nrow(TK)), fm(TK[status == "trip", .N]), fm(nrow(O)), fm(O[base == TRUE, .N]), fm(O[base == FALSE, .N]), fm(O[n_routes == 1, .N]), fm(O[n_routes == 2, .N]), fm(O[n_routes >= 3, .N]),
  fm(O[RF[is.na(A), .(skey, ekey)], on = .(skey, ekey), nomatch = NULL][, .N]), fm(O[RF[is.na(A), .(skey, ekey)], on = .(skey, ekey), nomatch = NULL][base == TRUE, .N]), fm(nrow(MO)))
P("where the route changes, the speed (km/h) at which it changes (pairs with two or more routes): quartiles %s; pairs whose route at the evening rush (24.8 km/h) differs from that at 37.8 km/h: %s of %s",
  paste(fm(quantile(RF[cand > 1 & !is.na(A), v_to], c(0.25, 0.5, 0.75)), 1), collapse = ", "),
  fm(merge(RF[at_37_8 == TRUE & !is.na(A), .(skey, ekey, c37 = cand)], RF[at_24_8 == TRUE & !is.na(A), .(skey, ekey, c24 = cand)], by = c("skey", "ekey"))[c37 != c24, .N]), fm(RF[cand == 1 & !is.na(A), .N]))
PRM <- c(list(RULE = RULE), RU, list(WALK_MIN_PER_M = WALK_MIN_PER_M, RATE = RATE, V_LO = V_LO, V_HI = V_HI, OWN_LANE_SHARE = OWN, RIDE = RU[c("ACC", "BRK", "TOP_OWN", "CAP_AVG", "RED_AT_V")], GRID_SPEEDS = VG, PREF_WEIGHTS = WT,
            lanes = "busway = bus-only + unmapped; red; shared; the unclear metres shared out in each segment's split of the other kinds",
            PLATFORMS = "the rapid-bus station platforms: every usable platform of the station of a first or last stop that is one platform of a station with another usable platform, each its own option row (base: the nearest platform); the whole-trip choice takes the row with the least total at each speed, a tie the nearest",
            REUSED = if (REUSE) list(file = basename(F_OLD), md5 = md5(F_OLD), pairs_reused = sum(kF %chin% kO), pairs_searched = nrow(PFn)) else NULL,
            CAR = if (!is.na(CARSET)) list(set = CARSET, files = c(all_pairs = paste(basename(FAP), md5(FAP)), stop_ends = paste(basename(FSE), md5(FSE)), same_building = paste(basename(FSB), md5(FSB))), main_files = CAR_MAIN, changes = CARCH) else NULL,
            RIDE_TIMING = list(SP = SP, SC = SC, SEGM = SEGM, segment_pieces = paste(basename(FPC), md5(FPC)),
              waits_row = if (RU$WAITS != "wait_week") paste(basename(FWR), md5(FWR), RU$WAITS) else NULL, workers = NWK, search_counts = CNT_W),
            inputs = list(graph = md5(FG), waits = md5(FW), usable = md5(FPR), metro_hops = paste(basename(FHS), md5(FHS)), segments = md5(FSG))))
saveRDS(list(trips = TK, options = O, metro_only = MO, routes = RF, routes_metro = RM, params = PRM, seeds = SEEDS[[as.character(SAMPLE)]], note = c(
  sprintf("Made %s by Code/08_route_search.R, sample %d.", format(Sys.time(), "%d %b %Y %H:%M"), SAMPLE),
  "trips: one row per trip and way to the first stop (how): its stops and entrances (sb, eb: the nearest usable stops, the nearest platforms), the legs (metres), the status. options: every option of every trip (the same-place skips applied), one row per platform where the first or last stop is one platform of a rapid-bus station with another usable platform (base TRUE and var 1 for the nearest platforms; var 2, 3, ... the others; sb and eb the row's own first and last stops; the whole-trip choice takes the row with the least total at each speed, a tie the nearest), its start and end keys (skey, ekey), first and last legs (L1, L3, metres; dropw: from where the car stops to the platform), n_routes; metro_only: each trip's metro-only start and end keys and legs.",
  if (!is.na(CARSET)) sprintf("--car %s (the shortest-drive check): the car files %s (%s), %s (%s) and %s (%s) in place of the main run's (%s, %s, %s); the targets (nearest, median, farthest) and the first stop and entrance by car chosen again from them; the routes of the %s pairs the main run holds taken from %s (MD5 %s; the same rule, search and inputs); the %s new pairs searched here; checked: the pairs of 40 starts searched again together, identical. Homes with another clinic, by target: %s; by car, another first stop %s, another first entrance %s, either %s.",
    CARSET, basename(FAP), md5(FAP), basename(FSE), md5(FSE), basename(FSB), md5(FSB), CAR_MAIN[["all_pairs"]], CAR_MAIN[["stop_ends"]], CAR_MAIN[["same_building"]], fm(sum(kF %chin% kO)), basename(F_OLD), md5(F_OLD), fm(nrow(PFn)),
    paste(sprintf("%s %s", names(CARCH$clinic), fm(CARCH$clinic)), collapse = ", "), fm(CARCH$first_stop), fm(CARCH$first_entrance), fm(CARCH$either)) else
  "All pairs searched here.",
  "routes (every link) and routes_metro (the metro alone): one row per start and end pair and route that is the least somewhere from 5 to 80 km/h (cand 1 the fastest traffic's), with its speed range (v_from to v_to, km/h), A (fixed minutes), B and Bo (see below); and its parts (unweighted): len, std, brt (bw busway, red, sh shared), met (metres), met_s (hop seconds), dwell_bus_n and dwell_met_n (bus stops and metro stations passed), wsum (waits, min), bb and bm (bus and metro boardings), np (real changes), nl (loop links), walk (inside), acc and ext (into the first platform and out of the last), nb and nm (bus and metro hops), rtf and rtl (the first and last bus ride's type), seq (the routes ridden); at_37_8 and at_24_8 mark the route at those speeds. A pair with no route: one row, A NA.",
  sprintf("THE BUS RIDE RULE ('%s'): every pair's routes searched on a grid of traffic speeds (every %g km/h from 5 to 80, with 24.8 and 37.8) and, where its route changes between two grid speeds, at the speed where the two are equal (grid_search.R). In routes and routes_metro, B and Bo are NA (the metro alone: 0); hops: each standard hop's metres, in ride order; segs: each rapid segment ridden, a row of params$RIDE_TIMING$SP (bus_ride_rule.R), in ride order. At traffic speed v a route's generalised minutes (the route choice) are A + W_STD x sum(std_s(hops, v, ACC, BRK)) / 60 + sum(seg_tv(SP, v, SC, c(OWN = W_OWN, SH = W_SH), TOP_OWN, CAP_AVG, ACC, BRK, RED_AT_V)$TW[segs]) / 60 (bus_ride_min in bus_ride_rule.R, with params); its real minutes: the parts unweighted (the metro's met_s, the stops, the waits wsum, the walks walk + acc + ext at the walking speed, no change minutes) and the rides unweighted, sum(std_s(hops, v)) / 60 + sum(seg_tv(...)$T[segs]) / 60. A holds CHANGE_MIN min a change and WALK_W / RATE min a walking metre. options: car_end, the car end (end_no of car_end_points.csv) each by-car row's drive goes to (the row's first stop's, sb; for a metro first leg the first entrance's, se, whose code in car_end_points.csv is se or 'OSM ' + se); NA on foot.", RULE, RU$GRID_STEP),
  "params: the rides' pace (RULE, its name, and its values), the walking rate, the speed range searched, the own-lane share, the lane kinds and the inputs' MD5s.",
  if (RESTRICTED) "Sample 3 (population-weighted homes): restricted, read in R only." else "Sample 1 (uniform homes).")), F_OUT)
P("\nwritten %s (%s MB, MD5 %s); route search done in %.1f min", basename(F_OUT), fm(file.size(F_OUT) / 1e6, 1), md5(F_OUT), fmin())
writeLines(OUT, F_LOG)
