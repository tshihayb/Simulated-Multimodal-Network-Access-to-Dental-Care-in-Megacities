# trip_choice.R: the whole-trip choice at one traffic speed (functions only; sourced by the tables step, the trip times, the
#   sensitivity and the hour-of-the-week steps). One definition, shared by the tables at 37.8 km/h and the travel times at
#   every speed: the route chosen at each traffic speed, on the preference weights of the riding minutes.
# At traffic speed v (km/h), each option's total in minutes, weighted as the route choice is (rides at their preference weights,
#   every walk at the walking weight):
#   leg 1 by car:   0.06 L1 / v (the drive, no parking, unweighted) + the drop-off walk (dropw: rapid-bus stops in the road's middle,
#                   Dirab Road's footbridge stops, the bus terminals) x WALK_MIN_PER_M (the walking weight / RATE);
#                   leg 1 on foot: L1 x WALK_MIN_PER_M
#   leg 2:          the route least at v among the pair's routes from the route search (each least somewhere from 5 to 80 km/h): A + the
#                   bus rides' weighted minutes at v (bus_ride_rule.R); A holds every wait (the first one too), the stop minutes, the
#                   minutes of a real change (CHANGE_MIN) and the walks inside, into the first platform and out of the last
#   leg 3:          L3 x WALK_MIN_PER_M
#   the metro-only trip the same way, with its own legs (no drop-off walk) and its route on the metro alone.
#   A routes file made without the bus ride rule (no params$RIDE_TIMING): leg 2 is A + B / v + Bo / (OWN_K OWN_TOP + (1 - OWN_K) v),
#   that is A + B / v + Bo / (40 + v / 2) (the ride rule of the article as first published).
# The rapid-bus station platforms: in a routes file whose options have the columns base and var, an option whose first or last stop is
#   one platform of a rapid-bus station with another usable platform has one row per platform, each with its own legs; at speed v the
#   option takes the row with the least total (leg 1 + the route's weighted minutes + leg 3), and on a tie (within TIE, below) the base
#   platform (the nearest); then the choice among the options as before. A file without these columns: one row per option.
# The option among the four: pick() (within 10% of the least total, by the priority of the route types boarded first and left last,
#   then the total, then the option order); the best mode: best_mode_c(), its 1 mm tie read as 1 mm at RATE, in minutes.
#   trip_choice(B, v, how, tol, rank): tol, the margin of the pick (0.10); rank = FALSE, every option's priority 0 in the pick (the
#   'total only' sensitivity row), the best mode as before (the chosen option's own priority).
# Use: source("Code/lib/trip_choice.R"); CH <- trip_choice(B, v, how = "by car"), B = a speed-routes file of the route search (readRDS).
#   Returns one row per trip and way to the first stop (tk): the option chosen (orow: its row in B$options, the platform row taken; ri:
#   its route's row in B$routes), its total (mm, minutes), priority and type; the metro-only route (mri: its row in B$routes_metro) and
#   total (mo); the best mode and its total.

prio_of <- function(l1m, l3m, l1rt, l3rt) { bs <- l1rt == "Rapid Transit"; be <- l3rt == "Rapid Transit"   # the priority of the route types
  ifelse(l1m == "metro" & l3m == "metro", 10, ifelse((l1m == "bus" & l3m == "metro" & bs) | (l1m == "metro" & l3m == "bus" & be), 20,
  ifelse((l1m == "bus" & l3m == "metro" & !bs) | (l1m == "metro" & l3m == "bus" & !be), 30,
  ifelse(l1m == "bus" & l3m == "bus" & bs & be, 40, ifelse(l1m == "bus" & l3m == "bus" & xor(bs, be), 50, ifelse(l1m == "bus" & l3m == "bus", 60, 999)))))) }
pick <- function(trip, total, prio, ord, tol = 0.10) { i <- which(!is.na(total)); if (!length(i)) return(integer(0))
  mn <- tapply(total[i], trip[i], min); keep <- i[total[i] <= mn[as.character(trip[i])] * (1 + tol)]
  keep <- keep[order(trip[keep], prio[keep], total[keep], ord[keep])]; keep[!duplicated(trip[keep])] }
best_mode_c <- function(mo, mm, pr, TIE_TOL) { N <- length(mo); bm <- rep(NA_character_, N); bt <- rep(NA_real_, N)   # the best mode (TIE_TOL passed in)
  o1 <- is.na(mm) & !is.na(mo); bm[o1] <- "Metro-only"; bt[o1] <- mo[o1]; o2 <- !is.na(mm) & is.na(mo); bm[o2] <- "Multimodal"; bt[o2] <- mm[o2]
  o3 <- !is.na(mm) & !is.na(mo); mn <- pmin(mo, mm); okmo <- mo <= mn * 1.1; okmm <- mm <= mn * 1.1
  win <- o3 & okmm & (!okmo | (pr < 10) | (pr == 10 & mm < mo - TIE_TOL)); bm[o3] <- ifelse(win[o3], "Multimodal", "Metro-only"); bt[o3] <- ifelse(win[o3], mm[o3], mo[o3])
  list(mode = bm, total = bt) }

source(file.path(ROOT, "Code", "lib", "bus_ride_rule.R"))   # the bus ride rule: the rides' minutes from each route's hops and segments

route_minutes <- function(R, v, P) {   # the route's (weighted) minutes at traffic speed v
  if (is.null(P$RIDE_TIMING)) return(R$A + R$B / v + R$Bo / (P$OWN_K * P$OWN_TOP + (1 - P$OWN_K) * v))   # the ride rule of the article as first published
  n <- nrow(R); RT <- P$RIDE_TIMING   # the bus ride rule: A + the rides' weighted minutes at v
  HL <- data.table::data.table(ri = rep.int(seq_len(n), lengths(R$hops)), L = as.numeric(unlist(R$hops, use.names = FALSE)))
  SL <- data.table::data.table(ri = rep.int(seq_len(n), lengths(R$segs)), seg = as.integer(unlist(R$segs, use.names = FALSE)))
  R$A + bus_ride_min(HL, SL, n, v, RT$SP, RT$SC, P)$weighted }

# route_at(): for each start and end pair of a routes table (the route search's routes or routes_metro), the row of its route least at v:
#   the least minutes at v among the pair's routes (exact: every route least anywhere from 5 to 80 km/h is a row); equal minutes (a change
#   speed): the route whose speed range holds v, then the lower candidate number. Checked: the row found holds v in its speed range. A pair
#   with no route: its one row (A NA).
route_at <- function(R, v, P, tol = 1e-9, m = route_minutes(R, v, P)) {   # (m: every route's minutes at v, if already reckoned)
  stopifnot(is.numeric(v), length(v) == 1L, v >= P$V_LO - tol, v <= P$V_HI + tol)
  stopifnot(length(m) == nrow(R)); inr <- !is.na(R$v_from) & R$v_from <= v + tol & R$v_to >= v - tol
  key <- paste(R$skey, R$ekey, sep = "|"); g <- match(key, unique(key))
  o <- order(g, is.na(m), round(m, 9), !inr, R$cand); first <- o[!duplicated(g[o])]
  X <- data.table::data.table(skey = R$skey[first], ekey = R$ekey[first], ri = first, minutes = m[first])
  stopifnot(nrow(X) == max(g), all(is.na(X$minutes) | inr[first]))   # the least route at v holds v in its speed range
  X }

# platform_rows(): for options with one row per platform (sorted by trip, option and var; var 1 = base = the nearest platform), the row
#   each option takes at the totals given: the least total, unless it is not lower than the base row's by more than TIE (then the base
#   row); equal totals among the others: the lower var. Returns the rows kept (indices, in order), one per trip and option.
platform_rows <- function(O, tot, TIE) {
  t <- ifelse(is.na(tot), Inf, tot); g <- data.table::rleid(O$tk, O$ord); first <- !duplicated(g)
  stopifnot(identical(first, O$var == 1L), identical(first, O$base))   # each option's rows together, the base row first
  better <- !first & t < t[first][g] - TIE; cand <- which(better)
  if (!length(cand)) return(which(first))
  oc <- cand[order(g[cand], t[cand], O$var[cand])]; win <- oc[!duplicated(g[oc])]
  sort(c(which(first & !(g %in% g[win])), win)) }

# trip_choice(): the choice of every trip (and way to the first stop) at traffic speed v; how: "by car", "on foot" or both (NULL)
trip_choice <- function(B, v, how = NULL, tol = 0.10, rank = TRUE) {
  P <- B$params; WM <- P$WALK_MIN_PER_M; TIE <- 0.001 / P$RATE          # 1 mm at RATE metres a minute
  hw <- if (is.null(how)) c("by car", "on foot") else how
  io <- which(B$options$how %chin% hw); O <- B$options[io]; MO <- B$metro_only[how %chin% hw]; TK <- B$trips[status == "trip" & how %chin% hw]
  mR <- route_minutes(B$routes, v, P); mM <- route_minutes(B$routes_metro, v, P)   # every route's minutes at v
  RF <- route_at(B$routes, v, P, m = mR); RM <- route_at(B$routes_metro, v, P, m = mM)
  ri <- RF$ri[match(paste(O$skey, O$ekey, sep = "|"), paste(RF$skey, RF$ekey, sep = "|"))]; stopifnot(!anyNA(ri))
  leg1 <- ifelse(O$how == "by car", 0.06 * O$L1 / v + O$dropw * WM, O$L1 * WM)
  tot <- leg1 + mR[ri] + O$L3 * WM
  if ("base" %in% names(O)) { kp <- platform_rows(O, tot, TIE); io <- io[kp]; O <- O[kp]; ri <- ri[kp]; tot <- tot[kp] }   # the platforms: one row per option
  rtf <- B$routes$rtf[ri]; rtl <- B$routes$rtl[ri]; rtf[is.na(rtf)] <- "Standard"; rtl[is.na(rtl)] <- "Standard"   # no bus ride: Standard
  prio <- prio_of(O$l1, O$l3, rtf, rtl)
  ch <- pick(O$tk, tot, if (rank) prio else rep(0, length(prio)), O$ord, tol)   # (rank FALSE: the 'total only' row)
  mri <- RM$ri[match(paste(MO$skey, MO$ekey, sep = "|"), paste(RM$skey, RM$ekey, sep = "|"))]; stopifnot(!anyNA(mri))
  mo_tot <- ifelse(MO$how == "by car", 0.06 * MO$L1 / v, MO$L1 * WM) + mM[mri] + MO$L3 * WM
  X <- data.table::data.table(tk = TK$tk, trip = TK$trip, home = TK$home, dest_type = TK$dest_type, k = TK$k, clinic = TK$clinic, how = TK$how)
  j <- match(X$tk, O$tk[ch]); r <- ch[j]
  X[, `:=`(orow = io[r], ri = ri[r], opt = O$type[r], mm = tot[r], prio = prio[r])]   # orow: the option's row in B$options
  jm <- match(X$tk, MO$tk); X[, `:=`(mri = mri[jm], mo = mo_tot[jm])]
  bm <- best_mode_c(X$mo, X$mm, X$prio, TIE); X[, `:=`(best = bm$mode, best_total = bm$total)]
  X[]
}
