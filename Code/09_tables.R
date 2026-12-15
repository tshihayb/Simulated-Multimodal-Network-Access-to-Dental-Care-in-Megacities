# 09_tables.R: Table 1 (sample 1, the uniform homes) at the all-day average road speed, 37.8 km/h, from the routes of the route search
#   (08_route_search.R) and the whole-trip choice at that speed (Code/lib/trip_choice.R, shared with the travel times).
# The rules of the table:
#   - the trips started by car (the trips started on foot are in the travel times);
#   - the 41 rows of the table (Code/lib/table_rows.R) and a 42nd, the walk from home to clinic (R3w, after the road distance R3);
#     the 'same' rows count the trips whose home and clinic share the stop and the station, or the clinic's building (no trip); the
#     metro-only row R7 (the station nearest the home is the station nearest the clinic) also counts the trips sharing only the station
#     (no metro-only trip), so R8 holds only the trips no metro route reaches; the ratio rows R18 and R30 are the mean (SD), untrimmed;
#   - the physical metres of the chosen trip, unweighted (the preference weights only choose); the legs split where the trip enters and
#     leaves the transit network (a stop or a station entrance): leg 1 = the drive (+ the drop-off walk at a rapid-bus stop in the road's
#     middle, a footbridge stop or a bus terminal), leg 2 = from that stop or entrance to the last one (the walks from entrance to
#     platform, the platform changes and the walks between stops included), leg 3 = the walk to the clinic;
#   - the changes counted from the routes ridden, in order (a bus going on round its loop is the same route: not a change); the mode
#     switches by direction counted as ridden;
#   - "intermediate stations (and stops)": the stops and stations passed between the first and the last, change places included (the
#     hops ridden less one);
#   - the best mode: the lower weighted total at 37.8 km/h, by the rule of the whole-trip choice (within 10%, the priority);
#   - the random targets per home, each home with equal weight (Code/lib/table_rows.R).
# Also counted, as checks: the chosen bus-bus trips whose walk between their two stops would cost less than the ride (every trip rides
#   at least once), the trips sharing only the station (no metro-only trip, counted in R7 with the 'same' rows) and the drop-off walks.
# Inputs: the routes (routes_s<n>.rds), the car distances (car_distances_s<n>.rds), the walks home to clinic (walk_distances_s<n>.rds),
#   the walks between stops (stop_walks.rds): earlier steps' outputs (outputs/, else the data record's checkpoints/); the facing stop
#   pairs (the data record's networks/transit/facing_stop_pairs.csv); the walks, from Google Maps, of the homes with no walk on the
#   walking network (Data/google_walks_table_clinics_s<n>.csv, Data/google_walks_s<n>.csv, Data/google_walks_trips_s<n>.csv).
# Outputs (outputs/): table1_s<n>.csv (the table), table1_ratio_rows_s<n>.csv (the ratio rows' footnote numbers),
#   table1_eligible_draws_s<n>.csv (the random targets' eligible draws per home), table1_same_rows_s<n>.csv (the 'same' rows and the
#   trips sharing only the station), table1_frame_s<n>.rds (one row per trip by car, in the table's fields) and table1_s<n>_log.txt.
# Run from the repository's root: Rscript Code/09_tables.R 1   (about 2 min)
# Sample 3 (population-weighted homes) is restricted: its inputs are not deposited, and a run on it prints no single trip's value.
source("Code/paths.R")
suppressMessages(library(data.table)); options(warn = 1, width = 250)
ARGS <- commandArgs(TRUE); SAMPLE <- as.integer(ARGS[1]); stopifnot(SAMPLE %in% c(1L, 3L)); RESTRICTED <- SAMPLE == 3L
if (RESTRICTED) options(show.error.messages = FALSE, warning.expression = quote(cat("   (a warning was raised; its message is withheld for sample 3)\n")),
                     error = quote({ cat("STOPPED: the message is withheld for sample 3 (the last line above shows the step)\n"); q(status = 1) }))
OUT <- character(0); P <- function(...) { s <- sprintf(...); cat(s, "\n", sep = ""); flush.console(); OUT <<- c(OUT, s) }
PT <- function(x) { s <- capture.output(print(x)); cat(s, sep = "\n"); OUT <<- c(OUT, s) }
md5 <- md5_8   # (paths.R)
fm <- function(x, d = 0) formatC(x, format = "f", digits = d, big.mark = ","); pc <- function(a, b) sprintf("%.1f%%", 100 * a / b)
t0 <- Sys.time(); fmin <- function() as.numeric(Sys.time() - t0, units = "mins")
V <- 37.8   # the all-day average road speed (km/h): the mean of TomTom's 2024 hourly speeds for Riyadh city from 5 am to midnight on every day of the week (TomTom Traffic Index, reference 20 of the article)

# ---- inputs ----
source(file.path(ROOT, "Code", "lib", "trip_choice.R"))   # trip_choice(), route_minutes()
source(file.path(ROOT, "Code", "lib", "table_rows.R"))    # AN, R, ROWS, ids, LABELS, column(), add_switches()
MAIN_RULE <- list(ACC = 1, BRK = 1, TOP_OWN = 100, CAP_AVG = 80, RED_AT_V = FALSE, BUS_STOP = 0.5, METRO_STOP = 0.5, METRO_VMAX = 80, W_MET = 0.9, W_STD = 1.1, W_OWN = 1.0,
  W_SH = 1.1, WALK_W = 12, CHANGE_MIN = 5, WAITS = "wait_week", GRID_STEP = 0.5)   # the main analysis's rule (08_route_search.R): its routes file must hold these values
F50 <- ckpt(sprintf("routes_s%d.rds", SAMPLE), if (SAMPLE == 1L) "566d0220")
FAP <- ckpt(sprintf("car_distances_s%d.rds", SAMPLE), if (SAMPLE == 1L) "62866097")
F44 <- ckpt("stop_walks.rds", "0539d95f"); F22 <- need(drec("networks", "transit", "facing_stop_pairs.csv"), "3e2dcf55")
FWK <- ckpt(sprintf("walk_distances_s%d.rds", SAMPLE), if (SAMPLE == 1L) "e2f1b9ab")   # the walk home to clinic
# Google's walks for the homes with no walk on the walking network (sample 1: 9 homes), as the walking table takes them: the walks to the
#   nearest clinics (the table's file and the by-hand file) and the other pairs
FGW <- c(tab = need(dat(sprintf("google_walks_table_clinics_s%d.csv", SAMPLE)), if (SAMPLE == 1L) "4fa5f709"), hand = need(dat(sprintf("google_walks_s%d.csv", SAMPLE)), if (SAMPLE == 1L) "313820e1"),
         t12 = need(dat(sprintf("google_walks_trips_s%d.csv", SAMPLE)), if (SAMPLE == 1L) "4860b698"))   # (the pairs Google answered)
P("tables, run %s, sample %d, at %.1f km/h. Inputs: routes %s; car drives %s; walks home to clinic %s (Google's for the homes with no walk: %s); stop-to-stop walks %s; facing stops %s",
  format(Sys.time(), "%d %b %Y %H:%M"), SAMPLE, V, md5(F50), md5(FAP), md5(FWK), paste(md5(FGW), collapse = " "), md5(F44), md5(F22))

stopifnot(length(ROWS) == 41L, identical(sort(names(LABELS)), sort(ids)))   # the 41 rows and their labels (table_rows.R)
# the walk row (R3w), after the road distance (R3): the walk on the walking network from where the home joins it to where the clinic joins it
#   (same-building pairs 0), laid out as R3
ROWS <- append(ROWS, list(R("R3w", "msd", "all", function(d) d$walk_dist_m / 1000)), after = 1L); ids <- vapply(ROWS, `[[`, "", "id")
LABELS <- c(LABELS, R3w = "RP→Facility actual walk distance in km mean (SD)"); stopifnot(identical(ids[1:2], c("R3", "R3w")), length(ROWS) == 42L)

# ---- the trips by car, their drives, and the choice at 37.8 km/h ----
B <- readRDS(F50); stopifnot(all(vapply(names(MAIN_RULE), function(k) identical(B$params[[k]], MAIN_RULE[[k]]), NA)), is.null(B$params$AT_V), is.null(B$params$CAR),
                             "base" %in% names(B$options))   # the main analysis's routes: the main rule, the rapid-bus station platform rows
PS <- Filter(function(z) is.atomic(z) && length(z) == 1L, B$params); P("the route search's parameters: %s", paste(sprintf("%s = %s", names(PS), vapply(PS, function(z) format(z, digits = 7), "")), collapse = "; "))
AP <- readRDS(FAP); H <- as.character(AP$homes$id); CLs <- as.character(AP$clinics$id); VHC <- AP$car_home_to_clinic; rm(AP); invisible(gc())
TK <- B$trips[how == "by car"]
TK[, road_dist_m := VHC[cbind(match(home, H), match(clinic, CLs))] / 10]; stopifnot(!anyNA(TK$road_dist_m)); rm(VHC); invisible(gc())
WKH <- readRDS(FWK); stopifnot(identical(dim(WKH$walk_home_facility_dm), c(nrow(WKH$homes), nrow(WKH$facilities))))
TK[, walk_dist_m := WKH$walk_home_facility_dm[cbind(match(home, as.character(WKH$homes$id)), match(clinic, as.character(WKH$facilities$id)))] / 10]
stopifnot(!anyNA(match(TK$home, as.character(WKH$homes$id))), !anyNA(match(TK$clinic, as.character(WKH$facilities$id)))); rm(WKH); invisible(gc())
GW <- rbind(fread(FGW[["tab"]], colClasses = list(character = c("home", "code")))[grepl("clinic", kind), .(src = 1L, home, clinic = code, m = as.numeric(google_shortest_m))],
            fread(FGW[["hand"]], colClasses = list(character = c("home", "code")))[grepl("clinic", kind), .(src = 2L, home, clinic = code, m = as.numeric(google_shortest_m))],
            fread(FGW[["t12"]], colClasses = list(character = c("home", "clinic")))[, .(src = 3L, home, clinic, m = as.numeric(google_min_m))])
GW <- GW[!is.na(m)]; setorder(GW, home, clinic, src); n_dup_diff <- GW[, .(d = uniqueN(m)), by = .(home, clinic)][d > 1, .N]; GW <- GW[!duplicated(GW[, .(home, clinic)])]   # a pair in two files: the table's first
nw_home <- TK[is.na(walk_dist_m), uniqueN(home)]; nw_trip <- TK[is.na(walk_dist_m), .N]
TK[is.na(walk_dist_m), walk_dist_m := GW$m[match(paste(home, clinic), paste(GW$home, GW$clinic))]]
stopifnot(!anyNA(TK$walk_dist_m))   # no pair is left without a walk
WALK_NOTE <- sprintf("trips by car whose home has no walk on the walking network: %s of %s homes, %s trips, every one with Google's walk (pairs found in two Google files with different lengths: %s, the walking table's taken)",
                     fm(nw_home), fm(uniqueN(TK$home)), fm(nw_trip), fm(n_dup_diff))
stopifnot(all(TK[same_bldg %in% TRUE, walk_dist_m] %in% 0))   # same-building pairs walk 0
CH <- trip_choice(B, V, how = "by car")
stopifnot(all(B$routes$at_37_8[CH$ri[!is.na(CH$ri)]] %in% TRUE), all(B$routes_metro$at_37_8[CH$mri[!is.na(CH$mri) & !is.na(CH$mo)]] %in% TRUE))   # the route search's own marks
P("\n(1) TRIPS BY CAR: %s (same building %s; same stop and station %s; with a trip %s); the choice at %.1f km/h: multimodal %s, metro-only %s, best mode %s (metro-only %s, multimodal %s); the routes are those the route search marks at 37.8 km/h (checked)",
  fm(nrow(TK)), fm(TK[status == "same building (no trip)", .N]), fm(TK[status == "same stop and station (no trip)", .N]), fm(TK[status == "trip", .N]), V,
  fm(CH[!is.na(mm), .N]), fm(CH[!is.na(mo), .N]), fm(CH[!is.na(best), .N]), fm(CH[best == "Metro-only", .N]), fm(CH[best == "Multimodal", .N]))

# ---- the frame, in the table's fields ----
cnt_seq <- function(sq) {   # from the routes ridden, in order (rle of the route keys: going on round a loop stays one route): changes by kind, distinct routes and lines
  n <- length(sq); o <- data.table(bt = rep(NA_real_, n), mt = NA_real_, b2m = NA_real_, m2b = NA_real_, nbr = NA_real_, nml = NA_real_, first_met = NA, last_met = NA)
  ok <- which(!is.na(sq)); if (!length(ok)) return(o)
  s <- strsplit(sq[ok], ">", fixed = TRUE); L <- lengths(s)
  D <- data.table(id = rep.int(ok, L), rk = unlist(s, use.names = FALSE)); D[, met := startsWith(rk, "Line")]
  D[, `:=`(nmet = shift(met, -1L), pos = seq_len(.N), n = .N), by = id]
  set(o, i = ok, j = c("bt", "mt", "b2m", "m2b"), value = 0)
  T1 <- D[pos < n, .(bt = sum(!met & !nmet), mt = sum(met & nmet), b2m = sum(!met & nmet), m2b = sum(met & !nmet)), by = id]
  if (nrow(T1)) for (cn in c("bt", "mt", "b2m", "m2b")) set(o, i = T1$id, j = cn, value = as.numeric(T1[[cn]]))
  T2 <- D[, .(nbr = uniqueN(rk[!met]), nml = uniqueN(rk[met]), first_met = met[1], last_met = met[.N]), by = id]
  for (cn in c("nbr", "nml", "first_met", "last_met")) set(o, i = T2$id, j = cn, value = T2[[cn]])
  o }
j <- match(TK$tk, CH$tk)
x <- data.table(rp_id = TK$home, dest_type = TK$dest_type, k = TK$k, clinic = TK$clinic, status = TK$status, road_dist_m = TK$road_dist_m, walk_dist_m = TK$walk_dist_m,
                same_stn = TK$same_stn, same_stop = TK$same_stop, same_bldg = TK$same_bldg)
# metro-only: the chain on the metro alone
okm <- !is.na(CH$mo[j]); RMx <- B$routes_metro[ifelse(okm, CH$mri[j], NA_integer_)]; MOj <- B$metro_only[match(TK$tk, B$metro_only$tk)]
x[, `:=`(metro_L1_m = ifelse(okm, MOj$L1, NA_real_), metro_L2_m = RMx$acc + RMx$walk + RMx$met + RMx$ext, metro_L3_m = ifelse(okm, MOj$L3, NA_real_))]
x[, metro_only_total_m := metro_L1_m + metro_L2_m + metro_L3_m]
CM <- cnt_seq(RMx$seq)
x[, `:=`(metro_transfers = CM$mt, metro_lines = CM$nml, metro_dwell = RMx$nm - 1, metro_closer = metro_L1_m < road_dist_m, metro_same_stn = status != "trip" | same_stn %in% TRUE)]   # R7: the station nearest RP is the station nearest the clinic: the 'same' rows and the trips sharing only the station
chk_m <- all(CM$bt[okm] + CM$b2m[okm] + CM$m2b[okm] == 0) && all(CM$mt[okm] == RMx$np[okm])
# multimodal: the option chosen among the four
okf <- !is.na(CH$mm[j]); Oj <- B$options[ifelse(okf, CH$orow[j], NA_integer_)]; RFx <- B$routes[ifelse(okf, CH$ri[j], NA_integer_)]
x[, `:=`(multi_L1_m = Oj$L1 + Oj$dropw, multi_L2_m = RFx$acc + RFx$walk + RFx$std + RFx$brt + RFx$met + RFx$ext, multi_L3_m = Oj$L3, dropw_m = Oj$dropw)]
x[, multi_total_m := multi_L1_m + multi_L2_m + multi_L3_m]
CF <- cnt_seq(RFx$seq)
x[, `:=`(multi_path_type = CH$opt[j], mm_bus_tr = CF$bt, mm_metro_tr = CF$mt, mm_mode_sw = CF$b2m + CF$m2b, sw_b2m_ridden = CF$b2m, sw_m2b_ridden = CF$m2b,
         mm_bus_rt = CF$nbr, mm_metro_ln = CF$nml, mm_tot_stops = RFx$nb + RFx$nm - 1, mm_closer = (Oj$L1 + Oj$dropw) < road_dist_m, mm_same_acc = status != "trip",
         best_mode = CH$best[j], mm_min = CH$mm[j], mo_min = CH$mo[j], prio = CH$prio[j], rides = RFx$nb + RFx$nm, np = RFx$np, nl = RFx$nl,
         first_met = CF$first_met, last_met = CF$last_met, sb = Oj$sb, eb = Oj$eb, route_min = route_minutes(RFx, V, B$params))]
stopifnot(identical(!is.na(x$multi_total_m), okf), identical(!is.na(x$metro_only_total_m), okm))

# ---- (2) checks ----
P("\n(2) CHECKS")
P("   metro-only: every change on the metro alone is a line change and the changes counted from the lines ridden are the route's real changes: %s", if (chk_m) "yes" else "NO")
stopifnot(x[metro_same_stn %in% TRUE, all(is.na(metro_only_total_m))])   # a trip whose home and clinic share the station has no metro-only trip
P("   metro-only: the trips counted as sharing the station (R7) have no metro-only trip: yes; trips with no metro-only trip that do not share the station (R8, not reachable): %s", fm(x[is.na(metro_only_total_m) & !(metro_same_stn %in% TRUE), .N]))
P("   multimodal: the changes counted from the routes ridden (bus %s, metro %s, bus to metro %s, metro to bus %s) equal the route's real changes (np) on %s of %s chosen trips; routes going on round a loop (not a change) %s",
  fm(sum(x$mm_bus_tr, na.rm = TRUE)), fm(sum(x$mm_metro_tr, na.rm = TRUE)), fm(sum(x$sw_b2m_ridden, na.rm = TRUE)), fm(sum(x$sw_m2b_ridden, na.rm = TRUE)),
  fm(x[okf & mm_bus_tr + mm_metro_tr + mm_mode_sw == np, .N]), fm(sum(okf)), fm(x[okf & nl > 0, .N]))
xa <- add_switches(as.data.frame(x[okf, .(multi_path_type, mm_mode_sw)]))
P("   the switches by direction as ridden against their formula (from the total and the option's end modes): equal on %s of %s; the first ride is the option's first mode on %s, the last ride its last mode on %s",
  fm(sum(xa$sw_b2m == x$sw_b2m_ridden[okf] & xa$sw_m2b == x$sw_m2b_ridden[okf])), fm(sum(okf)),
  fm(x[okf & first_met == startsWith(multi_path_type, "Metro"), .N]), fm(x[okf & last_met == endsWith(multi_path_type, "Metro"), .N]))
P("   every chosen trip rides at least once (leg 2): %s (the fewest rides on a chosen route: %s)", if (all(x$rides[okf] >= 1)) "yes" else "NO", fm(min(x$rides[okf])))

# ---- (3) the table ----
tab_of <- function(z) { z <- as.data.frame(z); z$sw_b2m <- z$sw_b2m_ridden; z$sw_m2b <- z$sw_m2b_ridden; sapply(AN, function(a) column(z[z$dest_type == a, ], a)) }
TAB <- tab_of(x); rownames(TAB) <- ids
tname <- if (SAMPLE == 1L) "Table 1" else "Table 1 for sample 3"
OUTT <- data.frame(row = ids, label = unname(LABELS[ids]), TAB, check.names = FALSE)
F_T <- outp(sprintf("table1_s%d.csv", SAMPLE)); write.csv(OUTT, F_T, row.names = FALSE, fileEncoding = "UTF-8")
P("\n(3) %s AT %.1f km/h: written %s", toupper(tname), V, basename(F_T)); PT(noquote(TAB))
P("   the added walk row: %s; same-building trips walk 0: %s", WALK_NOTE, fm(x[same_bldg %in% TRUE, .N]))
RQ <- rbindlist(lapply(AN[!grepl("random", AN)], function(a) rbindlist(lapply(c("metro-only", "multimodal"), function(m) {   # the ratio rows (R18, R30): how far the short trips pull the mean
  d <- x[dest_type == a]; tot <- if (m == "metro-only") d$metro_only_total_m else d$multi_total_m; r <- tot / d$road_dist_m; ok <- is.finite(r) & !is.na(tot)
  data.table(target = a, mode = m, trips = sum(ok), median = round(median(r[ok]), 6), ratio_10_or_more = sum(r[ok] >= 10), ratio_100_or_more = sum(r[ok] >= 100),
             largest = if (RESTRICTED) NA_real_ else round(max(r[ok]), 1),   # sample 3: counts and the median only, no single trip's value
             road_m_of_those_100 = if (!RESTRICTED && any(r[ok] >= 100)) paste(round(range(d$road_dist_m[ok][r[ok] >= 100])), collapse = " to ") else "") }))))
P("   the ratio rows (total chain over the road distance), fixed targets%s:", if (RESTRICTED) " (sample 3: counts and medians only)" else ""); PT(RQ)
fwrite(RQ, outp(sprintf("table1_ratio_rows_s%d.csv", SAMPLE)))   # the footnote's numbers (city-wide; sample 3 without any single trip's value)
if (!RESTRICTED) { z <- x[dest_type == "nearest_priv" & is.finite(multi_total_m / road_dist_m)][order(-multi_total_m / road_dist_m)][1]
  P("   the largest ratio (nearest private, multimodal): home %s, road %s m, walk %s m; the trip: drive %s m, transit %s m, walk %s m, %s km in all",
    z$rp_id, fm(z$road_dist_m), fm(z$walk_dist_m), fm(z$multi_L1_m), fm(z$multi_L2_m), fm(z$multi_L3_m), sprintf("%.1f", z$multi_total_m / 1000)) }
ED <- rbindlist(lapply(c("metro-only", "multimodal"), function(m) rbindlist(lapply(c("random_priv", "random_pub"), function(a) {   # the random column's footnote numbers
  e <- x[dest_type == a, .(e = sum(!is.na(if (m == "metro-only") metro_only_total_m else multi_total_m))), by = rp_id]$e
  data.table(mode = m, target = a, mean_eligible = round(mean(e[e > 0]), 2), min_eligible = min(e[e > 0]), max_eligible = max(e), origins_with_one_or_more = sum(e > 0), origins = length(e)) }))))
P("   the random targets' eligible draws per origin (the footnote's numbers; a draw is eligible when it has that trip):"); PT(ED)
fwrite(ED, outp(sprintf("table1_eligible_draws_s%d.csv", SAMPLE)))

# ---- (4) further counts: walking between the two stops, the trips sharing only the station, the drop-off walks ----
P("\n(4) FURTHER COUNTS (trips by car with a trip; random targets: all draws)")
SWK <- readRDS(F44)$walk_dm; FC <- fread(F22, colClasses = list(character = c("a", "b")))
x[, wss := NA_real_]; kb <- which(okf & x$multi_path_type == "Bus-Bus")
x[kb, wss := SWK[cbind(match(sb, rownames(SWK)), match(eb, colnames(SWK)))] / 10]; rm(SWK); invisible(gc())
x[, walk_less := FALSE]; x[kb, walk_less := !is.na(wss) & wss * B$params$WALK_MIN_PER_M < route_min]
x[, facing := FALSE]; x[kb, facing := paste(sb, eb) %chin% c(paste(FC$a, FC$b), paste(FC$b, FC$a))]
x[, `:=`(target = sub("_.*$", "", dest_type), sector = fifelse(grepl("priv", dest_type), "private", "public"))]
WA <- x[status == "trip", .(trips = .N, multimodal_chosen = sum(!is.na(multi_total_m)), bus_bus_chosen = sum(multi_path_type == "Bus-Bus", na.rm = TRUE),
                             walk_across_rides_instead = sum(walk_less), of_them_facing_by_name = sum(walk_less & facing), facing_by_name_chosen = sum(facing)), by = .(target, sector)][order(sector, target)]
P("chosen bus-bus trips whose walk between the two stops (x 12, as the route choice) would cost less than the ride with its wait at %.1f km/h (every trip rides at least once, so they ride):", V)
PT(WA)
SS <- x[, .(trips_no_trip_same_place = sum(status != "trip"), same_building = sum(same_bldg %in% TRUE), trips_sharing_only_the_station = sum(status == "trip" & same_stn %in% TRUE),
            of_them_multimodal = sum(status == "trip" & same_stn %in% TRUE & !is.na(multi_total_m)), no_metro_only_route_otherwise = sum(status == "trip" & !(same_stn %in% TRUE) & is.na(metro_only_total_m))), by = .(target, sector)][order(sector, target)]
P("\nthe 'same' rows and the trips sharing only the station (no metro-only trip; counted in the metro-only row 'Station nearest RP = station nearest facility'; random targets: draws):"); PT(SS); fwrite(SS, outp(sprintf("table1_same_rows_s%d.csv", SAMPLE)))
DW <- x[!is.na(multi_total_m), .(chosen = .N, with_dropoff_walk = sum(dropw_m > 0), median_walk_m = if (any(dropw_m > 0)) round(median(dropw_m[dropw_m > 0]), 1) else NA_real_,
                                  mean_share_of_leg1 = if (any(dropw_m > 0)) sprintf("%.2f%%", 100 * mean(dropw_m[dropw_m > 0] / multi_L1_m[dropw_m > 0])) else "",
                                  mean_share_of_chain = if (any(dropw_m > 0)) sprintf("%.3f%%", 100 * mean(dropw_m[dropw_m > 0] / multi_total_m[dropw_m > 0])) else ""), by = .(target, sector)][order(sector, target)]
P("\nthe drop-off walk (in leg 1) on the chosen multimodal trips:"); PT(DW)

# ---- (5) save ----
F_F <- outp(sprintf("table1_frame_s%d.rds", SAMPLE))
saveRDS(list(frame = x, choice = CH, table = OUTT, speed = V, routes = md5(F50), note = c(
  sprintf("Made %s by Code/09_tables.R, sample %d, at %.1f km/h.", format(Sys.time(), "%d %b %Y %H:%M"), SAMPLE, V),
  "frame: one row per trip by car, in the table's fields (physical metres; leg 1 = the drive + the drop-off walk; leg 2 from the first stop or entrance to the last; leg 3 the walk to the clinic), the choice at 37.8 km/h (trip_choice.R), the counts from the routes ridden.",
  if (RESTRICTED) "Sample 3 (population-weighted homes): restricted, read in R only." else "Sample 1 (uniform homes).")), F_F)
P("\nwritten %s (%s MB, MD5 %s); table %s (MD5 %s); tables done in %.1f min", basename(F_F),
  fm(file.size(F_F) / 1e6, 1), md5(F_F), basename(F_T), md5(F_T), fmin())
writeLines(OUT, outp(sprintf("table1_s%d_log.txt", SAMPLE)))
