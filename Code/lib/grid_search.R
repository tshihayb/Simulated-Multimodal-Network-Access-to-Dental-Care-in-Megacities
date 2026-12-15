# grid_search.R: the route search at every traffic speed under the bus ride rule (functions only, and a few vectors made from the route
# search's objects when sourced; sourced by 08_route_search.R).
#
# Needs, from the route search and the bus ride rule (bus_ride_rule.R): S (the state graph), C0 (each link's fixed minutes), Mstd (each
# standard-bus link's metres), segA (each rapid-bus link's segment, a row of SP), isStdA, brA, SP and SC (the segments' pieces and their
# stretch to each ride's length), WT (the preference weights), RU (the rule), loop1(), loop_places(), std_s(), seg_tv(), RIDE_KMH; and,
# before a search, the grid of speeds VG and each link's minutes at each grid speed WM (WM <- vapply(VG, Wv, numeric(nA))).
#   A route's minutes at traffic speed v: its fixed minutes + each standard hop's seconds at v (std_s) x the standard-bus weight + each rapid
#   segment's weighted seconds at v (seg_tv), over 60. Every link's minutes fall as v rises (or stay), but not along 1 / v, so the least
#   route is searched on a grid of speeds and between them. THE SEARCH, one start at a time (each start alone: the result does not depend on
#   how the starts are shared out among the workers):
#   (1) at every grid speed, the least minutes from the start to each of its ends with no way back into the start's place (the loop rule: a
#       route may not pass a place twice). Where a kept route gives those minutes, it is the least there. Else that least route: if it passes
#       no place twice, it is the least route (kept); else the least with no way out of the end's place either, then with the places passed
#       twice recorded (the places kept for the pair's next speeds): each is a bound below every route the loop rule allows, so a kept route
#       reaching it is the least, and the first route found that passes no place twice is the least route (kept).
#   (2) each pair's kept routes' lower envelope from VG[1] to VG[K]: where the least kept route differs between two neighbouring grid speeds,
#       the speed where the two are equal (Illinois regula falsi, to 1e-9 km/h) and the same check there (1); a better route found there is
#       kept and that stretch done again on each side.
#   Checked on 40 starts of sample 1 drawn at random (5,783 start and end pairs): against direct searches at 30 speeds (10 on the grid, 20
#   drawn at random) and at every speed where a route changes and 0.01 km/h either side, largest gap 1.1e-13 min; grids of 0.25, 1 and
#   2.5 km/h give the same least minutes as 0.5 km/h on every pair at every 0.01 km/h from 5 to 80 (where two grids keep different routes,
#   the two routes have the same minutes: igraph keeps the first it meets).
#   A pair whose every route passes a place twice, so that the loop rule allows none, has no route (counted apart: N_NOLF).

BIGW <- 1e9
iStd <- which(isStdA); MstdS <- Mstd[iStd]; segB <- segA[brA]
rparts <- function(e) list(A0 = sum(C0[e]), hops = Mstd[e][Mstd[e] > 0], segs = segA[e][segA[e] > 0])   # a route's parts: fixed minutes, standard hops' metres, rapid segments (ride order)
TWv <- function(v) seg_tv(SP, v, SC, w = WT[c("OWN", "SH")], RU$TOP_OWN, RU$CAP_AVG, RU$ACC, RU$BRK, isTRUE(RU$RED_AT_V))$TW   # each segment's weighted seconds at v
ROUTE_MIN <- function(rp, v, TW) rp$A0 + WT[["STD"]] * sum(std_s(rp$hops, v, RU$ACC, RU$BRK)) / 60 + (if (length(rp$segs)) sum(TW[rp$segs]) / 60 else 0)
Wv <- function(v, TW = TWv(v)) { w <- C0; w[iStd] <- w[iStd] + WT[["STD"]] * std_s(MstdS, v, RU$ACC, RU$BRK) / 60; w[brA] <- w[brA] + TW[segB] / 60; w }   # every link's minutes at v
TOLR <- function(x) 1e-9 * pmax(1, abs(x))   # "better" means better by more than this (as before)
route_min_rows <- function(A, hops, segs, v, TW = TWv(v)) {   # many routes' minutes at one speed (A: fixed minutes; hops, segs: list columns; a route may have none of either)
  n <- length(A); out <- A; if (!n) return(out)
  h <- unlist(hops, use.names = FALSE); if (length(h)) { r <- rowsum(std_s(h, v, RU$ACC, RU$BRK), rep.int(seq_len(n), lengths(hops))); x <- numeric(n); x[as.integer(rownames(r))] <- r[, 1]; out <- out + WT[["STD"]] * x / 60 }
  g <- unlist(segs, use.names = FALSE); if (length(g)) { r <- rowsum(TW[g], rep.int(seq_len(n), lengths(segs))); x <- numeric(n); x[as.integer(rownames(r))] <- r[, 1]; out <- out + x / 60 }
  out }

# where two routes' minutes are equal between va and vb (fa = Ma - Mb at va, fb at vb, of opposite signs): Illinois regula falsi, to 1e-9 km/h
cross_v <- function(ra, rb, va, vb, fa, fb) {
  if (fa == 0) return(va); if (fb == 0) return(vb); stopifnot(sign(fa) != sign(fb)); side <- 0L
  needTW <- !identical(sort(ra$segs), sort(rb$segs)); TW0 <- numeric(SP$NSG)   # the same rapid segments: their minutes cancel
  for (it in 1:100) { vc <- (va * fb - vb * fa) / (fb - fa); if (!(vc > va && vc < vb)) vc <- (va + vb) / 2
    TW <- if (needTW) TWv(vc) else TW0; fc <- ROUTE_MIN(ra, vc, TW) - ROUTE_MIN(rb, vc, TW); N_EVAL <<- N_EVAL + 1L
    if (abs(vb - va) < 1e-9 || fc == 0) return(vc)
    if (sign(fc) == sign(fb)) { vb <- vc; fb <- fc; if (side == -1L) fa <- fa / 2; side <- -1L } else { va <- vc; fa <- fc; if (side == 1L) fb <- fb / 2; side <- 1L } }
  (va + vb) / 2 }

# the copy of the graph for a set of recorded places (as lf_search in the route search): a route may not come back to a recorded place once it has left it
lf_graph <- function(crit) { N <- length(S$VP); nE <- length(S$TL); K <- length(crit); Bn <- 2L^K
  bitv <- integer(length(S$PLC) + 1L); bitv[crit + 1L] <- seq_len(K); hb <- bitv[S$VP[S$HD] + 1L]; ent <- hb > 0L & S$VP[S$TL] != S$VP[S$HD]
  b <- rep(0:(Bn - 1L), each = nE); ei <- rep(seq_len(nE), times = Bn)
  mask <- ifelse(ent[ei], bitwShiftL(1L, pmax(hb[ei], 1L) - 1L), 0L); keep <- bitwAnd(b, mask) == 0L; b2 <- bitwOr(b, mask)
  list(crit = crit, gp = make_graph(rbind(S$TL[ei][keep] + b[keep] * N, S$HD[ei][keep] + b2[keep] * N), n = N * Bn, directed = TRUE), eik = ei[keep], Bn = Bn, N = N) }

# one start: every route that is the least somewhere from VG[1] to VG[K], with its speed range (per end, a list of pieces: links, speed from, speed to; slower first)
search_start <- function(s, ue) {
  vs <- S$VID[[paste0("SRC|", s)]]; ves <- unname(S$VID[paste0("SNK|", ue)]); ne <- length(ue); K <- length(VG); SE <- environment()
  ps <- unique(S$VP[S$HD[S$TL == vs]]); stopifnot(length(ps) == 1L, ps > 0L); INP <- S$INTO[[ps]]
  pe <- vapply(ves, function(x) { q <- unique(S$VP[S$TL[S$HD == x]]); stopifnot(length(q) == 1L, q > 0L); q }, 0L)
  t <- proc.time()[[3]]; D <- matrix(NA_real_, K, ne)
  for (k in seq_len(K)) { Wk <- WM[, k]; Wk[INP] <- BIGW; D[k, ] <- distances(S$gA, v = vs, to = ves, weights = Wk, mode = "out")[1, ] }
  T_D <<- T_D + proc.time()[[3]] - t
  CE <- vector("list", ne); RPj <- vector("list", ne); CM <- vector("list", ne); BEST <- matrix(Inf, K, ne); LF <- vector("list", ne); GPC <- list(); NOLF <- logical(ne)   # NOLF: a pair whose least route passed a place twice with none the loop rule allows (or more than 5 places)
  add <- function(j, e) {   # keep a route (unless the same links are kept); its minutes at every grid speed
    if (!is.null(CE[[j]])) for (q in CE[[j]]) if (identical(q, e)) return(FALSE)
    m <- colSums(WM[e, , drop = FALSE]); CE[[j]] <<- c(CE[[j]], list(e)); RPj[[j]] <<- c(RPj[[j]], list(rparts(e))); CM[[j]] <<- rbind(CM[[j]], m); BEST[, j] <<- pmin(BEST[, j], m); TRUE }
  path1 <- function(W, js) {   # the least routes at W with no way back into the start's place, to ends js: their links and minutes (one search)
    WI <- W; WI[INP] <- BIGW; N_P1 <<- N_P1 + 1L
    ep <- lapply(shortest_paths(S$gA, from = vs, to = ves[js], weights = WI, mode = "out", output = "epath")$epath, as.integer)
    list(ep = ep, d = vapply(ep, function(p) if (length(p)) sum(WI[p]) else Inf, 0)) }
  lf_step <- function(j, W, lo, crit0 = LF[[j]]) {   # pair j, whose least route with no way back into the start's place passes a place twice; lo: its kept
    #   routes' least minutes (Inf: none). NULL: a kept route is the least; integer(0): no route the loop rule allows; NA: more than 5 places; else
    #   the least route's links (better than every kept one)
    w <- W; w[INP] <- BIGW; w[S$OUTOF[[pe[j]]]] <- BIGW; crit <- if (is.null(crit0)) integer(0) else crit0
    repeat {
      if (!length(crit)) { ep <- as.integer(shortest_paths(S$gA, from = vs, to = ves[j], weights = w, mode = "out", output = "epath")$epath[[1]]); N_D2 <<- N_D2 + 1L }
      else { key <- paste(sort(crit), collapse = ","); ent <- GPC[[key]]; if (is.null(ent)) { ent <- lf_graph(sort(crit)); GPC[[key]] <<- ent; N_GPB <<- N_GPB + 1L }
        cand <- shortest_paths(ent$gp, from = vs, to = ves[j] + (0:(ent$Bn - 1L)) * ent$N, weights = w[ent$eik], mode = "out", output = "epath")$epath; N_GPD <<- N_GPD + 1L
        wt <- vapply(cand, function(q) if (length(q)) sum(w[ent$eik[as.integer(q)]]) else Inf, 0); kk <- which.min(wt)
        ep <- if (length(kk) && is.finite(wt[kk])) ent$eik[as.integer(cand[[kk]])] else integer(0) }
      dd <- if (length(ep)) sum(w[ep]) else Inf
      if (!(dd < BIGW / 2)) { stopifnot(!is.finite(lo)); return(integer(0)) }   # (a kept route passes no place twice: it would be found)
      if (lo <= dd + TOLR(dd)) { N_BND <<- N_BND + 1L; return(NULL) }   # the bound: a kept route is the least
      rp <- loop_places(S, ep); if (!length(rp)) { N_LFNEW <<- N_LFNEW + 1L; return(ep) }
      rn <- setdiff(rp, crit); stopifnot(length(rn) > 0L)
      if (length(crit) + length(rn) > 5L) { if (length(crit0)) return(lf_step(j, W, lo, integer(0))); CAPPED <<- CAPPED + 1L; return(NA_integer_) }   # (kept places: once again from none)
      crit <- c(crit, rn); LF[[j]] <<- crit } }
  for (k in seq_len(K)) {
    d <- D[k, ]; need <- which(BEST[k, ] > d + TOLR(d) & d < BIGW / 2)
    if (!length(need)) next
    t <- proc.time()[[3]]; Wk <- WM[, k]; P1 <- path1(Wk, need); stopifnot(all(abs(P1$d - d[need]) <= 1e-6 * pmax(1, d[need])))
    for (i in seq_along(need)) { j <- need[i]; ep <- P1$ep[[i]]; if (!length(ep)) next
      if (!loop1(ep)) { N_NEW1 <<- N_NEW1 + 1L; if (!add(j, ep)) N_LK <<- N_LK + 1L; next }
      r <- lf_step(j, Wk, BEST[k, j]); if (is.null(r) || anyNA(r) || !length(r)) { if (!is.null(r)) NOLF[j] <- TRUE; next }
      if (!add(j, r)) N_LK <<- N_LK + 1L }
    T_MP <<- T_MP + proc.time()[[3]] - t }
  out <- vector("list", ne)
  for (j in seq_len(ne)) { if (is.null(CE[[j]])) { stopifnot(all(D[, j] >= BIGW / 2) || NOLF[j]); if (NOLF[j]) N_NOLF <<- N_NOLF + 1L; out[[j]] <- list(list(p = integer(0), v1 = VG[1], v2 = VG[K])); next }   # no route at any speed (none at all, or none the loop rule allows)
    t <- proc.time()[[3]]; M <- CM[[j]]
    if (nrow(M) == 1L) { out[[j]] <- list(list(p = CE[[j]][[1]], v1 = VG[1], v2 = VG[K])); T_SW <<- T_SW + proc.time()[[3]] - t; next }
    mn <- apply(M, 2, min); isl <- M <= rep(mn + TOLR(mn), each = nrow(M)); LC <- apply(isl, 2, which.max)   # the least kept route at each grid speed
    for (k in which(colSums(isl) > 1L & seq_len(K) < K)) { c1 <- which(isl[, k]); m2 <- M[c1, k + 1L]; LC[k] <- c1[m2 <= min(m2) + TOLR(min(m2))][1] }   # (equal minutes: the one least at the next faster speed, then the first kept)
    pcs <- list()
    for (k in seq_len(K - 1L)) {
      if (LC[k] == LC[k + 1L]) { pcs[[length(pcs) + 1L]] <- c(LC[k], VG[k], VG[k + 1L]); next }
      pcs <- c(pcs, stretch(j, LC[k], LC[k + 1L], VG[k], VG[k + 1L], CM[[j]][, k], CM[[j]][, k + 1L], 0L, SE)) }
    T_SW <<- T_SW + proc.time()[[3]] - t
    P_ <- do.call(rbind, pcs); r <- rle(P_[, 1]); hi <- cumsum(r$lengths); lo <- hi - r$lengths + 1L
    out[[j]] <- lapply(seq_along(r$values), function(q) list(p = CE[[j]][[r$values[q]]], v1 = P_[lo[q], 2], v2 = P_[hi[q], 3])) }
  out }

# one stretch [va, vb] where kept route a is least at va and b at vb: their crossing, the same check there, and again on each side if a better route
#   appears there or another kept route is least there (env: search_start's frame, the pair's kept routes)
stretch <- function(j, a, b, va, vb, ma, mb, depth, env) {
  rp <- get("RPj", envir = env)[[j]]
  vx <- cross_v(rp[[a]], rp[[b]], va, vb, ma[a] - ma[b], mb[a] - mb[b]); N_SW <<- N_SW + 1L
  TW <- TWv(vx); allm <- vapply(rp, function(r) ROUTE_MIN(r, vx, TW), 0); lo <- min(allm)
  W <- Wv(vx, TW); P1 <- get("path1", envir = env)(W, j); dd <- P1$d[1]; ep <- P1$ep[[1]]; new <- NULL
  if (dd < lo - TOLR(lo)) { N_SWS <<- N_SWS + 1L   # a route better than every kept one with no way back into the start's place: the least route the loop rule allows
    if (!loop1(ep)) new <- ep else { r <- get("lf_step", envir = env)(j, W, lo); if (!is.null(r) && !anyNA(r) && length(r)) new <- r } }
  if (!is.null(new)) { N_SWNEW <<- N_SWNEW + 1L; stopifnot(depth < 30L)   # a better route: kept, and each side done again
    stopifnot(get("add", envir = env)(j, new)); rp <- get("RPj", envir = env)[[j]]; cn <- length(rp)
    TWa <- TWv(va); TWb <- TWv(vb); ma <- vapply(rp, function(r) ROUTE_MIN(r, va, TWa), 0); mb <- vapply(rp, function(r) ROUTE_MIN(r, vb, TWb), 0)
    stopifnot(ma[cn] >= min(ma[-cn]) - TOLR(min(ma[-cn])), mb[cn] >= min(mb[-cn]) - TOLR(min(mb[-cn])))   # not better at either end (each end searched)
    mx <- vapply(rp, function(r) ROUTE_MIN(r, vx, TW), 0)
    return(c(stretch(j, a, cn, va, vx, ma, mx, depth + 1L, env), stretch(j, cn, b, vx, vb, mx, mb, depth + 1L, env))) }
  c_ <- which.min(allm); if (allm[c_] < min(allm[a], allm[b]) - TOLR(lo)) {   # another kept route is the least at the crossing: each side done again with it
    N_THIRD <<- N_THIRD + 1L; stopifnot(depth < 30L)
    return(c(stretch(j, a, c_, va, vx, ma, allm, depth + 1L, env), stretch(j, c_, b, vx, vb, allm, mb, depth + 1L, env))) }
  list(c(a, va, vx), c(b, vx, vb)) }

# every start of PAIRS (skey, ekey) searched, in NWK R workers at once; returns, per start, its ends and each end's pieces, and the counts summed over
#   the workers (igraph hands back plain numbers while it runs: return.vs.es and add.vertex.names off; the same routes)
SEARCH_EXPORTS <- c("S", "WM", "VG", "C0", "Mstd", "segA", "SC", "SP", "WT", "RU", "isStdA", "brA", "iStd", "MstdS", "segB", "RIDE_KMH", "BIGW", "std_s", "seg_tv",
  "rparts", "ROUTE_MIN", "TWv", "Wv", "TOLR", "cross_v", "lf_graph", "search_start", "stretch", "loop1", "loop_places")
CNT_NAMES <- c("T_D", "T_MP", "N_P1", "N_NEW1", "N_D2", "N_GPB", "N_GPD", "N_BND", "N_LFNEW", "N_LK", "CAPPED", "N_SW", "T_SW", "N_SWS", "N_SWNEW", "N_THIRD", "N_EVAL", "N_NOLF")
grid_chunk <- function(ch) {   # one share of the starts (ch: each start's ends, named by start), in one R process; defined at the top so that only the share is sent to a worker
  igraph::igraph_options(return.vs.es = FALSE, add.vertex.names = FALSE); for (nm in CNT_NAMES) assign(nm, 0, envir = globalenv())
  res <- lapply(names(ch), function(s) list(s = s, ue = ch[[s]], r = search_start(s, ch[[s]])))
  list(res = res, cnt = vapply(CNT_NAMES, function(nm) as.numeric(get(nm, envir = globalenv())), 0)) }
grid_run <- function(PAIRS, NWK = 1L, CHUNK = 2L) {
  SPL <- split(PAIRS$ekey, PAIRS$skey); ss <- names(SPL); chunks <- lapply(split(ss, ceiling(seq_along(ss) / CHUNK)), function(ch) SPL[ch]); rm(SPL)
  if (NWK > 1L) { cl <- parallel::makeCluster(NWK); on.exit(parallel::stopCluster(cl), add = TRUE)
    parallel::clusterExport(cl, c(SEARCH_EXPORTS, "CNT_NAMES", "grid_chunk"), envir = globalenv())
    parallel::clusterEvalQ(cl, suppressMessages({ library(data.table); library(igraph) }))
    out <- parallel::parLapplyLB(cl, chunks, grid_chunk, chunk.size = 1L)   # each share its own task, handed to the next free worker
  } else { op <- igraph::igraph_opt("return.vs.es"); oa <- igraph::igraph_opt("add.vertex.names"); keep <- mget(CNT_NAMES, envir = globalenv(), ifnotfound = list(NULL))
    on.exit({ igraph::igraph_options(return.vs.es = op, add.vertex.names = oa); for (nm in CNT_NAMES) if (!is.null(keep[[nm]])) assign(nm, keep[[nm]], envir = globalenv()) }, add = TRUE)
    out <- lapply(chunks, grid_chunk) }
  list(res = unlist(lapply(out, `[[`, "res"), recursive = FALSE), cnt = Reduce(`+`, lapply(out, `[[`, "cnt"))) }
