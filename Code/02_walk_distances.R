# 02_walk_distances.R: the walks on the walking network between the homes, the dental facilities, the bus stops and the metro entrances.
#
# What it measures (every pair):
#   (a) the walk from where each home joins the walking network to where each of the 766 dental facilities joins it;
#   (b) the walk from where each facility joins the walking network to where each bus stop (standard and rapid-bus) and each metro
#       entrance joins it, and to the stop itself or the entrance's door; with it, for each facility, the walk to the stop and the
#       entrance nearest it by car road (from the earlier car run), by straight line and on foot.
# (a) gives the trip on foot alone (the walking rows of Table 1 and the appendix tables of walking distances) and each home's nearest
# facility on foot; (b) gives the walk at a trip's end, from the last stop or entrance to the facility (the route search reads it).
# The network and the joins of the homes, facilities, stops and entrances: Code/lib/walk_network.R (shared with 05_home_stop_walks.R).
# How a walk is measured:
#   - from the facility's join to the home's join along the network; home and facility on the same line: the direct way along it;
#   - the pavements of private streets only at a walk's start or end: one search per facility on one directed graph, with the open arcs
#     and every arc into a point outside the facility's open piece (the connected part of the open network it joins); this equals the
#     two-phase search exactly (first the open network, then from every point it reached the arcs into the points it did not reach);
#   - the step from the building to its line is not counted (homes and facilities);
#   - a stop is measured two ways: to where it joins the pavement (_join: its own short join, from the kerb place to the pavement, is not
#     counted) and to the stop itself (_full); rapid-bus stops at their platform points; a stop joined to the facility's own line: the
#     direct way along it. An entrance: to its door (_full) and to where it joins (_join: the door itself where the drawn walks reach it,
#     else the join point on the pavement, whichever is nearer).
# Checks (printed; the run stops if one fails): (1) for three facilities, the one search against the two-phase search, at every point;
#   (2) the walks stored with the walking network for facilities 2, 420 and 877 (check_D_*.f64: computed by a separate program in Python
#   when the network was exported, on the network without the drawn roads) against the same search here; (3) each facility's walk to its
#   nearest stop, from the pairs, against one search from all stops at once.
# Storage: integer decimetres (divide by 10 for metres), NA = no walk.
# Inputs (data record): networks/walk/ (the walking network, drawn_roads.csv, drawn_links.csv, street_types.txt), points/facility_centres.csv,
#   points/homes_uniform_s1.csv, networks/car/clinic_nearest_stops_by_car.csv (each facility's stop and metro entrance nearest by car road,
#   from the earlier car run on the network before the one-way corrections; it names the stops and entrances whose walks are reported),
#   networks/car/car_end_points.csv (the metro entrances' names and stations)
# Outputs (output folder):
#   walk_distances_s1.rds       walk_home_facility_dm (homes x facilities), homes (each home's join), facilities (each facility's join)
#   walk_home_joins_s1.csv      each home's join (outcome, kind of line, step to it in metres, not counted) and its nearest private and
#                               public facility on foot and in a straight line, with the walk to each (metres)
#   walk_clinic_joins_s1.csv    each facility's join: distance (m), line, position on it, open piece
#   walk_clinic_stops_s1.rds    the facility x stop and facility x entrance walks (stop_join, stop_full, entrance_join, entrance_full)
#   walk_clinic_nearest_s1.csv  each facility's walk to its stop and entrance chosen by straight line, by car road and on foot
# Run from the repository's top folder:
#   Rscript Code/02_walk_distances.R 1                 (about 6 minutes, about 2 GB of memory)
#   Rscript Code/02_walk_distances.R 1 --homes 200     (a test on 200 homes spread over the sample; every facility)
# Another sample of homes can be run with its number, from points/homes_s<n>.csv (id, x, y in UTM zone 38N).
source("Code/paths.R")
suppressMessages({ library(data.table); library(igraph) }); options(warn = 1)
ARGS <- commandArgs(TRUE); SAMPLE <- if (length(ARGS) && !startsWith(ARGS[1], "--")) as.integer(ARGS[1]) else 1L
NHOMES <- if ("--homes" %in% ARGS) as.integer(ARGS[match("--homes", ARGS) + 1L]) else NA_integer_; stopifnot(!is.na(SAMPLE), is.na(NHOMES) || NHOMES >= 1L)
F_HOMES <- if (SAMPLE == 1L) drec("points", "homes_uniform_s1.csv") else drec("points", sprintf("homes_s%d.csv", SAMPLE))
F_NEAR <- drec("networks", "car", "clinic_nearest_stops_by_car.csv"); F_CEP <- drec("networks", "car", "car_end_points.csv")
F_ALL <- outp(sprintf("walk_distances_s%d.rds", SAMPLE)); F_HOME <- outp(sprintf("walk_home_joins_s%d.csv", SAMPLE)); F_CJ <- outp(sprintf("walk_clinic_joins_s%d.csv", SAMPLE))
F_CS <- outp(sprintf("walk_clinic_stops_s%d.rds", SAMPLE)); F_CN <- outp(sprintf("walk_clinic_nearest_s%d.csv", SAMPLE))
T0 <- Sys.time(); say <- function(...) { m <- paste0(...); cat(sprintf("[%5.0f s] ", as.numeric(difftime(Sys.time(), T0, units = "secs"))), m, "\n", sep = ""); flush.console() }
tick <- function(...) { cat(sprintf("[%5.0f s] ", as.numeric(difftime(Sys.time(), T0, units = "secs"))), ..., "\n", sep = ""); flush.console() }
fm <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
toi <- function(x) { y <- round(x * 10); y[!is.finite(y)] <- NA; storage.mode(y) <- "integer"; y }
STEP <- "start"
run <- function() {
  say("02_walk_distances.R, sample ", SAMPLE, if (!is.na(NHOMES)) sprintf(" (test: %d homes)", NHOMES) else "", ", run of ", format(Sys.time(), "%d %b %Y, %H:%M"))
  source("Code/lib/walk_network.R", local = TRUE)   # the network; the joins of the facilities (FC, FCH), stops (SJ), entrances (EJ) and homes (H, HJ)
  TGT <- unique(c(ia, ib, SJ$node, ED$door_node, EP$a, EP$b)); m_a <- match(ia, TGT); m_b <- match(ib, TGT); m_s <- match(SJ$node, TGT)
  m_d <- match(ED$door_node, TGT); m_pa <- match(EP$a, TGT); m_pb <- match(EP$b, TGT)
  WH <- matrix(NA_integer_, nrow(H), nrow(FCH), dimnames = list(H$id, as.character(FCH$id)))
  WSJ <- WSF <- matrix(NA_integer_, nrow(FCH), length(SCODE), dimnames = list(as.character(FCH$id), SCODE))
  WEJ <- WEF <- matrix(NA_integer_, nrow(FCH), length(ECODE), dimnames = list(as.character(FCH$id), ECODE))
  SBN <- split(seq_len(nrow(SJ)), as.character(SJ$node)); SAME_S <- SAME_E <- integer(nrow(FCH))
  STEP <<- "the walks"
  t2 <- Sys.time(); done <- 0L
  for (C in unique(cfh)) {
    keep <- OPEN | comp[VV] != C   # every open arc, and every arc into a point outside the facility's open piece (the second phase)
    fi <- which(cfh == C); nv <- length(fi)
    g <- make_graph(as.vector(rbind(c(UU[keep], nB + seq_len(nv), nB + seq_len(nv)), c(VV[keep], LB$sa[FCH$ck[fi]], LB$sb[FCH$ck[fi]]))), n = nB + nv, directed = TRUE)
    wg <- c(WW[keep], FCH$ct[fi] * LB$sw[FCH$ck[fi]], (1 - FCH$ct[fi]) * LB$sw[FCH$ck[fi]])
    for (ch in split(seq_len(nv), ceiling(seq_len(nv) / 32))) {
      Dm <- distances(g, v = nB + ch, to = TGT, mode = "out", weights = wg, algorithm = "dijkstra")
      for (r in seq_along(ch)) {
        f <- fi[ch[r]]; d <- Dm[r, ]
        v <- pmin(d[m_a] + ht * hw, d[m_b] + (1 - ht) * hw)
        sl <- which(hk[hl] == FCH$ck[f]); if (length(sl)) v[sl] <- pmin(v[sl], abs(ht[sl] - FCH$ct[f]) * hw[sl])   # home and facility on the same line: the direct way along it
        WH[which(hl), f] <- toi(v)
        full <- d[m_s] + SJ$full_m; join <- full - SJ$stretch_m
        fa <- LB$sa[FCH$ck[f]]; fb <- LB$sb[FCH$ck[f]]; fw <- LB$sw[FCH$ck[f]]; ft <- FCH$ct[f]
        for (ra_ in SBN[[as.character(fa)]]) for (rb_ in SBN[[as.character(fb)]]) {   # a stop joined to the facility's own line: the direct way along it
          s_ <- SJ$stretch_m[ra_]
          if (SJ$code[rb_] == SJ$code[ra_] && abs(SJ$stretch_m[rb_] - s_) < 1e-9 && abs((SJ$full_m[ra_] - s_) + (SJ$full_m[rb_] - s_) - fw) < 1e-6) {
            dj <- abs((SJ$full_m[ra_] - s_) - ft * fw); join[ra_] <- min(join[ra_], dj); full[ra_] <- min(full[ra_], dj + s_); SAME_S[f] <- SAME_S[f] + 1L } }
        WSF[f, ] <- toi(vapply(SIDX, function(ix) min(full[ix]), 0)); WSJ[f, ] <- toi(vapply(SIDX, function(ix) min(join[ix]), 0))
        door <- d[m_d]; q <- pmin(d[m_pa] + EP$t * EP$w, d[m_pb] + (1 - EP$t) * EP$w)
        sl_e <- which(EP$a == fa & EP$b == fb & abs(EP$w - fw) < 1e-6)   # an entrance joined to the facility's own line
        if (length(sl_e)) { dj <- abs(EP$t[sl_e] - ft) * fw; q[sl_e] <- pmin(q[sl_e], dj); ie <- match(EP$entry[sl_e], ECODE); door[ie] <- pmin(door[ie], dj + EP$stretch_m[sl_e] + EP$extra_m[sl_e]); SAME_E[f] <- SAME_E[f] + length(sl_e) }
        WEF[f, ] <- toi(door); WEJ[f, ] <- toi(pmin(door, vapply(EPI, function(ix) if (length(ix)) min(q[ix]) else Inf, 0)))
      }
      done <- done + length(ch); el <- as.numeric(difftime(Sys.time(), t2, units = "secs"))
      tick(sprintf("   walks from %d of %d facilities (%.0f s; about %.0f s to go)", done, nrow(FCH), el, el / done * (nrow(FCH) - done)))
    }
    rm(g, wg, keep); gc(verbose = FALSE)
  }
  say(sprintf("walks measured from %d facilities (%.0f s); a stop joined to the facility's own line (the direct way along it counted): %d facilities; an entrance: %d facilities",
              nrow(FCH), as.numeric(difftime(Sys.time(), t2, units = "secs")), sum(SAME_S > 0), sum(SAME_E > 0)))
  STEP <<- "the summaries"
  crowm <- function(i) sqrt((hx[i] - FCH$x)^2 + (hy[i] - FCH$y)^2)
  priv <- FCH$sector == "Private"; pub <- !priv
  nearest <- function(M, cols) { x <- M[, cols, drop = FALSE]; v <- suppressWarnings(apply(x, 1, min, na.rm = TRUE)); v[!is.finite(v)] <- NA; v / 10 }
  argn <- function(M, cols) { x <- M[, cols, drop = FALSE]; apply(x, 1, function(r) if (all(is.na(r))) NA_character_ else colnames(x)[which.min(r)]) }
  CR <- t(vapply(seq_len(nrow(H)), crowm, numeric(nrow(FCH))))   # homes x facilities, straight line between the two centres
  pp <- WH; np <- sum(!is.na(pp))
  say(sprintf("PAIRS, home to facility: %s; with a walk %s (%.1f%%); walk within 500 m %s, 1 km %s, 2 km %s; median walk %.0f m; the walk against the straight line between the two buildings' centres: median %.2f times",
              fm(length(pp)), fm(np), 100 * np / length(pp), fm(sum(pp <= 5000, na.rm = TRUE)), fm(sum(pp <= 10000, na.rm = TRUE)), fm(sum(pp <= 20000, na.rm = TRUE)),
              median(pp, na.rm = TRUE) / 10, median(pp / 10 / CR, na.rm = TRUE)))
  for (sec in c("Private", "Public")) {
    cols <- which(FCH$sector == sec); v <- nearest(WH, cols); a <- argn(WH, cols)
    sl <- cols[apply(CR[, cols, drop = FALSE], 1, which.min)]; vs <- WH[cbind(seq_len(nrow(H)), sl)] / 10
    say(sprintf("   %s: homes with a walk to one %s; the nearest on foot: within 500 m %s, 1 km %s, 2 km %s, median %.0f m; to the facility nearest in a straight line: median %.0f m, the same facility as the nearest on foot for %s homes",
                sec, fm(sum(!is.na(v))), fm(sum(v <= 500, na.rm = TRUE)), fm(sum(v <= 1000, na.rm = TRUE)), fm(sum(v <= 2000, na.rm = TRUE)), median(v, na.rm = TRUE),
                median(vs, na.rm = TRUE), fm(sum(a == colnames(WH)[sl], na.rm = TRUE))))
    HJ[, paste0(tolower(sec), c("_foot_id", "_foot_m", "_line_id", "_line_walk_m")) := list(a, round(v, 1), colnames(WH)[sl], round(vs, 1))] }
  # the facilities' walks to the stops and entrances
  NR <- fread(need(F_NEAR, "ef71c984"), colClasses = c(id = "character", stop_line = "character", stop_to = "character", stop_from = "character", stop_both = "character"))
  CEP <- fread(need(F_CEP, "01c3643d"), colClasses = c(code = "character"))[kind == "metro entrance", .(code, name, station)]; stopifnot(!anyDuplicated(CEP$name))
  NR <- NR[match(as.character(FCH$id), id)]; fidx <- seq_len(nrow(FCH))
  at <- function(M, cols) { v <- rep(NA_real_, length(cols)); ok <- !is.na(cols); v[ok] <- M[cbind(fidx[ok], cols[ok])] / 10; v }
  sc <- function(code) match(code, SCODE); ec <- function(name) match(CEP$code[match(name, CEP$name)], ECODE)
  st_near <- function(M, station) vapply(fidx, function(i) { ix <- which(CEP$station[match(ECODE, CEP$code)] == station[i]); if (!length(ix)) return(NA_real_)
    x <- M[i, ix]; if (all(is.na(x))) NA_real_ else min(x, na.rm = TRUE) / 10 }, 0)
  ksj <- apply(WSJ, 1, function(x) if (all(is.na(x))) NA_integer_ else which.min(x)); kej <- apply(WEJ, 1, function(x) if (all(is.na(x))) NA_integer_ else which.min(x))
  CN <- data.table(id = FCH$id, sector = FCH$sector, join_m = round(FCH$cd, 2),
    stop_line = NR$stop_line, stop_line_name = NR$stop_line_name, stop_line_walk = at(WSJ, sc(NR$stop_line)), stop_line_walk_to_stop = at(WSF, sc(NR$stop_line)),
    stop_car_to = NR$stop_to, stop_car_to_name = NR$stop_to_name, stop_car_to_m = NR$stop_to_m, stop_car_to_walk = at(WSJ, sc(NR$stop_to)), stop_car_to_walk_to_stop = at(WSF, sc(NR$stop_to)),
    stop_car_from = NR$stop_from, stop_car_from_name = NR$stop_from_name, stop_car_from_m = NR$stop_from_m, stop_car_from_walk = at(WSJ, sc(NR$stop_from)), stop_car_from_walk_to_stop = at(WSF, sc(NR$stop_from)),
    stop_car_both = NR$stop_both, stop_car_both_name = NR$stop_both_name, stop_car_both_walk = at(WSJ, sc(NR$stop_both)), stop_car_both_walk_to_stop = at(WSF, sc(NR$stop_both)),
    stop_foot = SCODE[ksj], stop_foot_name = SNAME[ksj], stop_foot_walk = at(WSJ, ksj), stop_foot_walk_to_stop = at(WSF, ksj),
    entrance_car_to = NR$station_to_entrance, entrance_car_to_m = NR$station_to_m, entrance_car_to_walk = at(WEJ, ec(NR$station_to_entrance)), entrance_car_to_walk_to_door = at(WEF, ec(NR$station_to_entrance)),
    entrance_car_from = NR$station_from_entrance, entrance_car_from_m = NR$station_from_m, entrance_car_from_walk = at(WEJ, ec(NR$station_from_entrance)), entrance_car_from_walk_to_door = at(WEF, ec(NR$station_from_entrance)),
    station_line = NR$station_line, station_line_walk = st_near(WEJ, NR$station_line), station_car_both = NR$station_both, station_car_both_walk = st_near(WEJ, NR$station_both),
    entrance_foot = CEP$name[match(ECODE[kej], CEP$code)], entrance_foot_code = ECODE[kej], entrance_foot_walk = at(WEJ, kej), entrance_foot_walk_to_door = at(WEF, kej))
  stopifnot(all(is.na(NR$stop_to) | !is.na(sc(NR$stop_to))), all(is.na(NR$station_to_entrance) | !is.na(ec(NR$station_to_entrance))))
  qs <- function(v) sprintf("median %.0f m (25th %.0f, 75th %.0f; largest %.0f); no walk %d", median(v, na.rm = TRUE), quantile(v, .25, na.rm = TRUE), quantile(v, .75, na.rm = TRUE), max(v, na.rm = TRUE), sum(is.na(v)))
  say("FACILITIES to their stop (walk between the two joins; the stop's own join not counted):")
  for (w in c("line", "car_to", "car_from", "car_both", "foot")) say(sprintf("   chosen %-9s %s", paste0(sub("_", " ", w), ":"), qs(CN[[paste0("stop_", w, "_walk")]])))
  say(sprintf("   the stop nearest on foot is the stop nearest by car road (to it) for %d of %d facilities, (from it) %d, (both ways) %d, the one nearest in a straight line %d",
              sum(CN$stop_foot == CN$stop_car_to, na.rm = TRUE), nrow(CN), sum(CN$stop_foot == CN$stop_car_from, na.rm = TRUE), sum(CN$stop_foot == CN$stop_car_both, na.rm = TRUE), sum(CN$stop_foot == CN$stop_line, na.rm = TRUE)))
  say("FACILITIES to their metro entrance (walk between the two joins):")
  for (w in c("car_to", "car_from", "foot")) say(sprintf("   chosen %-9s %s", paste0(sub("_", " ", w), ":"), qs(CN[[paste0("entrance_", w, "_walk")]])))
  for (w in c("line", "car_both")) say(sprintf("   station chosen %-9s (its nearest entrance on foot) %s", paste0(sub("_", " ", w), ":"), qs(CN[[paste0("station_", w, "_walk")]])))
  say(sprintf("   the entrance nearest on foot is the entrance nearest by car road (to it) for %d of %d facilities, (from it) %d; its station is the station nearest in a straight line for %d",
              sum(CN$entrance_foot == CN$entrance_car_to, na.rm = TRUE), nrow(CN), sum(CN$entrance_foot == CN$entrance_car_from, na.rm = TRUE),
              sum(CEP$station[match(CN$entrance_foot_code, CEP$code)] == CN$station_line, na.rm = TRUE)))
  STEP <<- "the files"
  saveRDS(list(walk_home_facility_dm = WH, homes = HJ[, .(id = H$id, outcome = out, line_kind = kind, step_m = round(d, 2))], facilities = FCH[, .(id, sector, join_m = round(cd, 2))],
               note = "integer decimetres; NA = no walk; rows homes, columns facilities (the ids of points/facility_centres.csv); the walk between the two walking joins on the walking network (02_walk_distances.R)"), F_ALL)
  HJ[, id := H$id]; fwrite(HJ[, .(id, outcome = out, line_kind = kind, step_m = round(d, 2), private_foot_id, private_foot_m, private_line_id, private_line_walk_m, public_foot_id, public_foot_m, public_line_id, public_line_walk_m)], F_HOME)
  fwrite(FCH[, .(id, sector, join_m = round(cd, 2), line = ck, t = round(ct, 6), open_piece = cfh)], F_CJ)
  saveRDS(list(stop_join = WSJ, stop_full = WSF, entrance_join = WEJ, entrance_full = WEF, stops = data.table(code = SCODE, name = SNAME, kind = SKIND), entrances = data.table(code = ECODE, name = CEP$name[match(ECODE, CEP$code)]),
               note = "integer decimetres; NA = no walk; rows facilities; _join: to where the stop or entrance joins the walking network; _full: to the stop itself or the entrance door"), F_CS)
  fwrite(CN, F_CN)
  for (p in c(F_ALL, F_HOME, F_CJ, F_CS, F_CN)) say("written ", basename(p), ": ", fm(round(file.size(p) / 1e6, 1)), " MB, MD5 ", unname(tools::md5sum(p)))
  STEP <<- "the checks"
  # (1) one search per facility (as above) against the two-phase search, on this network, at every point, for three facilities
  for (f in head(which(cfh == cfh[1]), 3)) {
    keep <- OPEN | comp[VV] != cfh[f]
    g1 <- make_graph(as.vector(rbind(c(UU[keep], nB + 1L, nB + 1L), c(VV[keep], LB$sa[FCH$ck[f]], LB$sb[FCH$ck[f]]))), n = nB + 1L, directed = TRUE)
    D1 <- as.numeric(distances(g1, v = nB + 1L, mode = "out", weights = c(WW[keep], FCH$ct[f] * LB$sw[FCH$ck[f]], (1 - FCH$ct[f]) * LB$sw[FCH$ck[f]]), algorithm = "dijkstra")[1, seq_len(nB)])
    D2 <- phases(nB, UU[OPEN], VV[OPEN], WW[OPEN], UU, VV, WW, c(LB$sa[FCH$ck[f]], LB$sb[FCH$ck[f]]), c(FCH$ct[f] * LB$sw[FCH$ck[f]], (1 - FCH$ct[f]) * LB$sw[FCH$ck[f]]))$D2
    fin <- is.finite(D1) | is.finite(D2)
    say(sprintf("CHECK 1, facility %s: one search against the two-phase search, every point (%s): reach differs at %d points, largest gap %.2e m",
                FCH$id[f], fm(nB), sum(is.finite(D1) != is.finite(D2)), max(abs(D1[fin & is.finite(D1) & is.finite(D2)] - D2[fin & is.finite(D1) & is.finite(D2)]))))
    stopifnot(all(is.finite(D1) == is.finite(D2)), max(abs(D1[is.finite(D1)] - D2[is.finite(D2)])) < 1e-6) }
  # (2) against the walks stored with the walking network (computed in Python when it was exported, on the network without the drawn roads)
  comp0 <- components(make_graph(as.vector(rbind(AU[ph1], AV[ph1])), n = n, directed = TRUE), mode = "weak")$membership
  for (fid in names(MAN$check)) {
    ck <- MAN$check[[fid]]; i <- match(fid, as.character(FC$id))
    stopifnot(FC$ck[i] == ck$line, abs(FC$ct[i] - ck$t) < 1e-9, abs(FC$cd[i] - ck$d) < 1e-9)
    keep <- ph1 | comp0[AV] != comp0[SA[FC$ck[i]]]
    g0 <- make_graph(as.vector(rbind(c(AU[keep], n + 1L, n + 1L), c(AV[keep], SA[FC$ck[i]], SB[FC$ck[i]]))), n = n + 1L, directed = TRUE)
    Dr <- as.numeric(distances(g0, v = n + 1L, mode = "out", weights = c(AW[keep], FC$ct[i] * SW[FC$ck[i]], (1 - FC$ct[i]) * SW[FC$ck[i]]), algorithm = "dijkstra")[1, seq_len(n)])
    Dp <- rb(sprintf("check_D_%s.f64", fid), "double", 8); ok <- is.finite(Dr) & is.finite(Dp)
    say(sprintf("CHECK 2, facility %s: against the walks stored with the walking network (without the drawn roads, %s points): the same join; reach differs at %d points; largest gap %.2e m",
                fid, fm(n), sum(is.finite(Dr) != is.finite(Dp)), max(abs(Dr[ok] - Dp[ok]))))
    stopifnot(all(is.finite(Dr) == is.finite(Dp)), max(abs(Dr[ok] - Dp[ok])) < 1e-6) }
  # (3) the walk to the nearest stop: from the stops to the facility in one search (all stops as sources) against the pairs above
  ssrc <- SJ[, .(d = min(full_m)), by = node]
  Ds <- phases(nB, UU[OPEN], VV[OPEN], WW[OPEN], UU, VV, WW, ssrc$node, ssrc$d)$D1
  vs <- pmin(Ds[LB$sa[FCH$ck]] + FCH$ct * LB$sw[FCH$ck], Ds[LB$sb[FCH$ck]] + (1 - FCH$ct) * LB$sw[FCH$ck])
  mine <- apply(WSF, 1, function(x) if (all(is.na(x))) NA_real_ else min(x, na.rm = TRUE)) / 10; o3 <- SAME_S == 0
  say(sprintf("CHECK 3: the walk from each facility to its nearest stop, from the pairs against one search from all stops (facilities with no stop on their own line, %d): largest gap %.2f m (pairs stored to 0.1 m); with a stop on their own line (%d): the pairs shorter by up to %.1f m",
              sum(o3), max(abs(mine - vs)[o3], na.rm = TRUE), sum(!o3), if (any(!o3)) max((vs - mine)[!o3], na.rm = TRUE) else 0))
  stopifnot(max(abs(mine - vs)[o3], na.rm = TRUE) <= 0.051, all(is.na(mine) == !is.finite(vs)), all((mine <= vs + 0.051)[!o3], na.rm = TRUE))
  say("done")
}
tryCatch(run(), error = function(e) { cat("STOPPED at step:", STEP, ":", conditionMessage(e), "\n"); quit(status = 1) })
