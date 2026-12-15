# trip_time.R: each trip's minutes, unweighted, at one traffic speed (functions only; sourced by the travel-time steps).
#   The option and the route are those trip_choice() picks at v on the weighted totals; they are then timed WITHOUT the weights
#   (the preference weights choose the route; they are not minutes):
#   leg 1    by car: 0.06 L1 / v (the drive, no parking) + the drop-off walk (dropw: rapid-bus stops in the road's middle, Dirab Road's
#            footbridge stops, the bus terminals) at 4 km/h; on foot: L1 at 4 km/h (for the homes with no walk on the walking network,
#            the walking length to the stop or entrance taken from Google Maps)
#   wait     every boarding's own average wait (by line; route 984 at 12.365 min): the first boarding, each change and each loop's
#            next run (the route search's wsum)
#   ride     metro: the hops' kinematic seconds + 0.5 min a station passed through; buses: the bus ride rule (bus_ride_rule.R), the
#            ride of each standard hop and rapid segment unweighted at v from the route's hops and segments (rest to rest at 1.0 m/s2,
#            rapid buses up to 100 km/h in their own lanes, at most 80 km/h on average over a segment), plus the rule's stop minutes at
#            each stop passed; no stop minutes where a ride starts or ends
#   walk_in  the walks inside leg 2 at 4 km/h: into the first platform and out of the last, platform changes and the walks between stops
#   change   0 (the minutes of a real change, CHANGE_MIN, and the walking weight, WALK_W / RATE, belong to the route choice alone)
#   leg 3    the walk to the clinic at 4 km/h
#   the metro-only trip the same way, with its own legs (no drop-off walk) and its route on the metro alone.
#   A routes file made without the bus ride rule (no params$RIDE_TIMING): standard bus metres at v, rapid-bus own-lane metres (busway and
#   red lane) at 40 + v / 2 km/h and the rest at v (the ride rule of the article as first published).
#   With the rapid-bus station platforms, the option's legs (L1, dropw, L3) are those of the platform row the choice takes (orow).
# Checked in every call: the chosen routes' weighted minutes rebuilt from the same parts (weights on, CHANGE_MIN a change) equal
#   trip_choice.R's route_minutes().
# Use: source("Code/lib/trip_time.R"); B <- readRDS(<speed-routes file>); TT <- trip_time(B, v, how = "by car")   (how: "by car", "on foot"
#   or NULL for both). Returns one row per trip and way to the first stop (tk), the columns listed in TT_COLUMNS below.

suppressMessages(library(data.table))
source(file.path(ROOT, "Code", "lib", "trip_choice.R"))   # the whole-trip choice (and the bus ride rule)
WALK_MIN_M <- 60 / 4000   # walking at 4 km/h: 0.015 min a metre

TT_COLUMNS <- c("tk", "trip", "home", "dest_type", "k", "clinic", "how", "v", "opt", "best",
  "mm_leg1", "mm_drop", "mm_wait", "mm_ride", "mm_ride_metro", "mm_ride_bus", "mm_walk_in", "mm_change", "mm_leg3", "mm_total", "mm_boardings", "mm_changes",
  "mo_leg1", "mo_wait", "mo_ride", "mo_walk_in", "mo_change", "mo_leg3", "mo_total", "mo_changes",
  "best_min", "mm_w", "mo_w", "best_w", "orow", "ri", "mri")

# leg2_min(): routes R[i] at traffic speed v, in unweighted minutes by part
ride_parts <- function(R, i, v, P) {   # the bus ride rule: routes R[i]'s bus rides at v from their hops and segments (bus_ride_min: weighted, std, brt)
  n <- length(i); hp <- R$hops[i]; sg <- R$segs[i]
  HL <- data.table(ri = rep.int(seq_len(n), lengths(hp)), L = as.numeric(unlist(hp, use.names = FALSE))); SL <- data.table(ri = rep.int(seq_len(n), lengths(sg)), seg = as.integer(unlist(sg, use.names = FALSE)))
  bus_ride_min(HL, SL, n, v, P$RIDE_TIMING$SP, P$RIDE_TIMING$SC, P) }
leg2_min <- function(R, i, v, P) {
  met <- R$met_s[i] / 60 + P$METRO_STOP * R$dwell_met_n[i]
  if (!is.null(P$RIDE_TIMING)) { br <- ride_parts(R, i, v, P); bus <- br$std + br$brt + P$BUS_STOP * R$dwell_bus_n[i]   # the bus ride rule
  } else { y <- 1 / (P$OWN_K * P$OWN_TOP + (1 - P$OWN_K) * v); bus <- 0.06 * (R$std[i] + R$sh[i]) / v + 0.06 * (R$bw[i] + R$red[i]) * y + P$BUS_STOP * R$dwell_bus_n[i] }
  list(wait = R$wsum[i], ride_metro = met, ride_bus = bus, ride = met + bus, walk_in = (R$walk[i] + R$acc[i] + R$ext[i]) * WALK_MIN_M,
       boardings = R$bb[i] + R$bm[i], changes = R$np[i]) }

# the same parts with the weights on, as the route search builds the routes' minutes: must equal route_minutes() for the routes used
leg2_weighted <- function(R, i, v, P) { W <- P$PREF_WEIGHTS; CHG <- if (is.null(P$CHANGE_MIN)) 5 else P$CHANGE_MIN
  a <- W[["MET"]] * R$met_s[i] / 60 + P$BUS_STOP * R$dwell_bus_n[i] + P$METRO_STOP * R$dwell_met_n[i] + R$wsum[i] + CHG * R$np[i] + P$WALK_MIN_PER_M * (R$walk[i] + R$acc[i] + R$ext[i])
  if (!is.null(P$RIDE_TIMING)) return(a + ride_parts(R, i, v, P)$weighted)   # the bus ride rule
  y <- 1 / (P$OWN_K * P$OWN_TOP + (1 - P$OWN_K) * v); a + 0.06 * (W[["STD"]] * R$std[i] + W[["SH"]] * R$sh[i]) / v + 0.06 * W[["OWN"]] * (R$bw[i] + R$red[i]) * y }

trip_time <- function(B, v, how = NULL, CH = NULL) {
  P <- B$params; stopifnot(identical(P$RULE, "published_w") || !is.null(P$RIDE_TIMING), !is.null(P$PREF_WEIGHTS))
  if (is.null(CH)) CH <- trip_choice(B, v, how)
  X <- CH[, .(tk, trip, home, dest_type, k, clinic, how, v = v, opt, best, mm_w = mm, mo_w = mo, best_w = best_total, orow, ri, mri)]
  # the multimodal trip: the option chosen and its route
  okm <- !is.na(X$mm_w); o <- X$orow; i <- ifelse(okm, X$ri, NA_integer_)
  p <- leg2_min(B$routes, i, v, P)
  chk <- abs(leg2_weighted(B$routes, i[okm], v, P) - route_minutes(B$routes[i[okm]], v, P)); stopifnot(all(chk < 1e-9))
  car <- B$options$how[o] == "by car"
  X[, mm_drop := ifelse(okm, ifelse(car, B$options$dropw[o] * WALK_MIN_M, 0), NA_real_)]
  X[, mm_leg1 := ifelse(okm, ifelse(car, 0.06 * B$options$L1[o] / v, B$options$L1[o] * WALK_MIN_M), NA_real_) + mm_drop]
  X[, `:=`(mm_wait = p$wait, mm_ride = p$ride, mm_ride_metro = p$ride_metro, mm_ride_bus = p$ride_bus, mm_walk_in = p$walk_in, mm_change = ifelse(okm, 0, NA_real_),
           mm_leg3 = ifelse(okm, B$options$L3[o] * WALK_MIN_M, NA_real_), mm_boardings = p$boardings, mm_changes = p$changes)]
  X[, mm_total := mm_leg1 + mm_wait + mm_ride + mm_walk_in + mm_leg3]
  # the metro-only trip: its route on the metro alone
  okmo <- !is.na(X$mo_w); jm <- match(X$tk, B$metro_only$tk); mi <- ifelse(okmo, X$mri, NA_integer_)
  q <- leg2_min(B$routes_metro, mi, v, P)
  chk <- abs(leg2_weighted(B$routes_metro, mi[okmo], v, P) - route_minutes(B$routes_metro[mi[okmo]], v, P)); stopifnot(all(chk < 1e-9))
  stopifnot(all(abs(q$ride_bus[okmo]) < 1e-12))   # no bus on the metro alone
  carm <- B$metro_only$how[jm] == "by car"
  X[, `:=`(mo_leg1 = ifelse(okmo, ifelse(carm, 0.06 * B$metro_only$L1[jm] / v, B$metro_only$L1[jm] * WALK_MIN_M), NA_real_),
           mo_wait = q$wait, mo_ride = q$ride, mo_walk_in = q$walk_in, mo_change = ifelse(okmo, 0, NA_real_),
           mo_leg3 = ifelse(okmo, B$metro_only$L3[jm] * WALK_MIN_M, NA_real_), mo_changes = q$changes)]
  X[, mo_total := mo_leg1 + mo_wait + mo_ride + mo_walk_in + mo_leg3]
  X[, best_min := fifelse(best == "Metro-only", mo_total, fifelse(best == "Multimodal", mm_total, NA_real_))]
  stopifnot(identical(is.na(X$mm_total), is.na(X$mm_w)), identical(is.na(X$mo_total), is.na(X$mo_w)))
  setcolorder(X, TT_COLUMNS); X[] }
