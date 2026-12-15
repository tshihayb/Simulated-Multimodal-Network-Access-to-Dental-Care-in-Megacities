# bus_ride_rule.R: the bus ride rule (functions only; sourced by the route search, the trip choice and the trip times).
#
# Every bus, standard and rapid, speeds up and brakes at a steady 1.0 m/s2 (Karekla 2020, Accident Analysis and
# Prevention 148:105790; Keller and Krasna 2023, Frontiers in Future Transportation 4:931780), from rest at each stop or
# station it passes and where its ride starts and ends; it stands 30 s at each stop or station passed (none where a ride
# starts or ends; these stop minutes are added by the route search as BUS_STOP); there are no traffic lights; the metro
# is timed separately.
#   Standard bus, top speed v (the traffic speed): a hop of L metres between two stops takes L / V + V / 2 (1 / ACC +
#     1 / BRK) seconds when the bus reaches V (L >= V^2 / 2 (1 / ACC + 1 / BRK)), else (p / ACC + p / BRK) with
#     p = sqrt(2 ACC BRK L / (ACC + BRK)); V = v / 3.6 m/s. At 1.0 and 1.0: L / V + V if L >= V^2, else 2 sqrt(L).
#   Rapid bus, each segment (station to station) as its lane pieces in order (the segment pieces file of the rapid-bus
#     lane survey; runs of one lane class joined: 'road' = bus-only way or busway not mapped, 'red' = red lane,
#     'traffic' = no dedicated lane, 'unclear'; runs under half a metre dropped): top speed TOP_OWN (100 km/h) in its
#     own lanes (road and red), v in traffic, the unclear metres at the segment's blended speed 1 / (own share /
#     TOP_OWN + traffic share / v) (shares of the segment's known metres); solved exactly piece by piece (a forward and a
#     backward pass give the speed where two pieces meet); a segment's average moving speed is at most CAP_AVG
#     (80 km/h): moving time = max(physics, metres / 80 km/h). Each ride's pieces are stretched to its own length in the
#     network (every distance stays as in the network; scale 0.99917 to 1.00029). RED_AT_V (a sensitivity row, not the
#     main rule): the red-lane pieces at v (top) and in the blend.
#   Preference weights (route choice only; the travel times are unweighted): each piece's riding seconds times its
#     weight: standard bus W_STD (1.1); rapid bus in its own lanes W_OWN (1.0), in traffic W_SH (1.1), the unclear
#     metres at the blend of the two by their cruise seconds; the extra seconds of the 80 km/h cap at 1.0; the metro
#     x W_MET (0.9, applied in the route search). Standing, waits, walks and changes are unweighted.
# Checked: all 114 rapid-bus segments, moving plus 30 s standing at each, take 292.3 / 250.4 / 208.9 min at 24.8 / 37.8 /
#   80 km/h; route 12 direction 2 (22 segments, 21 stations passed) 50.7 / 43.2 min at 24.8 / 37.8 km/h; the standard
#   buses' 3,015 hops with 30 s at each average 22.66 km/h at 37.8 km/h; the vectorised code (seg_tv) and a piece-by-piece
#   loop (seg_t1) differ by at most 1.1e-13 s.

RIDE_KMH <- 1 / 3.6

# a standard hop of L metres, rest to rest, top speed v km/h: seconds (vectorised over L or v)
std_s <- function(L, v, ACC = 1, BRK = 1) { V <- v * RIDE_KMH; dV <- V^2 / 2 * (1 / ACC + 1 / BRK)
  ifelse(L >= dV, L / V + V / 2 * (1 / ACC + 1 / BRK), { p <- sqrt(2 * ACC * BRK * L / (ACC + BRK)); p / ACC + p / BRK }) }

# the 114 segments' pieces, in the order of the rows of the segment table SG (direction, from_code, to_code), as matrices
#   (segment x piece, padded): PL metres, PC class ('pad' after the last piece); OWNS and TRS the segment's own-lane and
#   traffic shares of its known metres (SRED: the red share alone); TOTM the metres of all its runs (none dropped).
#   fpc: the segment pieces file (JSON).
ride_segments <- function(fpc, SG) {
  J <- jsonlite::fromJSON(fpc, simplifyVector = FALSE)
  ROADK <- c("bus-only way", "busway not mapped"); CLS <- c(`red lane` = "red", `no dedicated lane` = "traffic", unclear = "unclear")
  PCS <- lapply(names(J), function(key) { k <- vapply(J[[key]], function(p) p$k, ""); m <- vapply(J[[key]], function(p) as.numeric(p$m), 0)
    stopifnot(all(k %in% c(ROADK, names(CLS)))); cl <- ifelse(k %in% ROADK, "road", unname(CLS[k])); r <- rle(cl); g <- rep(seq_along(r$lengths), r$lengths)
    data.table::data.table(cls = r$values, m = as.numeric(tapply(m, g, sum))) })
  kz <- do.call(rbind, strsplit(names(J), "|", fixed = TRUE))
  js <- match(paste(kz[, 2], kz[, 3], kz[, 4]), paste(SG$direction, SG$from_code, SG$to_code)); stopifnot(!anyNA(js), !anyDuplicated(js), length(js) == nrow(SG))
  PCS <- PCS[order(js)]
  kn <- t(vapply(PCS, function(p) c(road = sum(p$m[p$cls == "road"]), red = sum(p$m[p$cls == "red"]), traffic = sum(p$m[p$cls == "traffic"])), numeric(3)))
  kt <- rowSums(kn); sh <- kn / ifelse(kt > 0, kt, 1); if (any(kt == 0)) sh[kt == 0, ] <- matrix(c(0, 0, 1), sum(kt == 0), 3, byrow = TRUE)   # (no segment has none)
  P2 <- lapply(PCS, function(p) p[m >= 0.5]); NMX <- max(vapply(P2, nrow, 0L)); NSG <- length(P2)
  PL <- matrix(0, NSG, NMX); PC <- matrix("pad", NSG, NMX)
  for (i in seq_len(NSG)) { n <- nrow(P2[[i]]); stopifnot(n >= 1L); PL[i, seq_len(n)] <- P2[[i]]$m; PC[i, seq_len(n)] <- P2[[i]]$cls }
  mk <- function(own, atv) list(own = own * 1, atv = atv * 1, unc = (PC == "unclear") * 1, pad = (PC == "pad") * 1)   # 0/1 masks: at the own-lane top, at v, blended, padding
  list(PL = PL, PC = PC, OWNS = sh[, "road"] + sh[, "red"], SRED = sh[, "red"], TRS = sh[, "traffic"], TOTM = vapply(PCS, function(p) sum(p$m), 0), NSG = NSG, NMX = NMX,
       MK = mk(PC == "road" | PC == "red", PC == "traffic"), MK_RED = mk(PC == "road", PC == "traffic" | PC == "red"), runs = PCS) }

# every segment at one traffic speed v (km/h): moving seconds (the 80 km/h cap applied: T), weighted riding seconds (TW), moving seconds before the cap (mv)
#   SP: ride_segments(); sc: each segment's stretch to its ride's length; w: the preference weights (OWN, SH; 1 for unweighted)
seg_tv <- function(SP, v, sc = rep(1, SP$NSG), w = c(OWN = 1, SH = 1), TOP_OWN = 100, CAP_AVG = 80, ACC = 1, BRK = 1, RED_AT_V = FALSE) {
  stopifnot(length(v) == 1L, v > 0)
  L <- SP$PL * sc; M <- if (RED_AT_V) SP$MK_RED else SP$MK
  own <- if (RED_AT_V) SP$OWNS - SP$SRED else SP$OWNS; tr <- 1 - own   # each segment's shares at the own-lane top and at v (of its known metres)
  den <- own / TOP_OWN + tr / v; bl <- 1 / den; wbl <- (own / TOP_OWN * w[["OWN"]] + tr / v * w[["SH"]]) / den   # the unclear metres: the blend
  V <- (M$own * TOP_OWN + M$atv * v + M$unc * bl + M$pad) * RIDE_KMH   # (per segment vectors fill each piece column)
  W <- M$own * w[["OWN"]] + M$atv * w[["SH"]] + M$unc * wbl
  NS <- nrow(L); NM <- ncol(L); f <- g <- matrix(0, NS, NM + 1L)
  for (j in seq_len(NM)) f[, j + 1L] <- pmin(V[, j], sqrt(pmin(f[, j], V[, j])^2 + 2 * ACC * L[, j]))
  for (j in NM:1) g[, j] <- pmin(V[, j], sqrt(pmin(g[, j + 1L], V[, j])^2 + 2 * BRK * L[, j]))
  sb <- pmin(f, g); sb[, 1L] <- 0   # (the padding has no length: the backward pass ends at rest at each segment's last real piece)
  u <- sb[, -(NM + 1L), drop = FALSE]; ww <- sb[, -1L, drop = FALSE]; p <- sqrt((2 * ACC * BRK * L + BRK * u^2 + ACC * ww^2) / (ACC + BRK))
  Tp <- ifelse(p >= V - 1e-9, (V - u) / ACC + pmax(0, L - (V^2 - u^2) / (2 * ACC) - (V^2 - ww^2) / (2 * BRK)) / V + (V - ww) / BRK, (p - u) / ACC + (p - ww) / BRK)
  Tp <- Tp * (1 - M$pad); mv <- rowSums(Tp); cp <- pmax(mv, rowSums(L) / (CAP_AVG * RIDE_KMH))
  list(T = cp, TW = rowSums(Tp * W) + (cp - mv), mv = mv) }

# the same for one segment, piece by piece (a loop; written separately to check seg_tv; unweighted, at 1.0 and 1.0)
seg_t1 <- function(SP, i, v, sc = 1, TOP_OWN = 100, CAP_AVG = 80) { p <- SP$runs[[i]]; p <- p[p$m >= 0.5]; n <- nrow(p); L <- p$m * sc
  bl <- 1 / (SP$OWNS[i] / TOP_OWN + SP$TRS[i] / v); t <- 0; f <- numeric(n + 1L); g <- numeric(n + 1L)
  Vv <- vapply(p$cls, function(c) switch(c, road = , red = TOP_OWN, traffic = v, unclear = bl), 0) * RIDE_KMH
  for (j in seq_len(n)) f[j + 1L] <- min(Vv[j], sqrt(min(f[j], Vv[j])^2 + 2 * L[j]))
  for (j in n:1) g[j] <- min(Vv[j], sqrt(min(g[j + 1L], Vv[j])^2 + 2 * L[j]))
  sb <- pmin(f, g); sb[1] <- 0; sb[n + 1L] <- 0
  for (j in seq_len(n)) { u <- sb[j]; w <- sb[j + 1L]; V <- Vv[j]; pp <- sqrt((2 * L[j] + u * u + w * w) / 2)
    t <- t + if (pp >= V - 1e-9) (V - u) + max(0, L[j] - (V * V - u * u) / 2 - (V * V - w * w) / 2) / V + (V - w) else (pp - u) + (pp - w) }
  max(t, sum(L) / (CAP_AVG * RIDE_KMH)) }

# the riding minutes of routes at traffic speed v, from their parts: HL a table (ri, L) of every standard hop of every route, SL (ri, seg) of every
#   rapid segment ridden; n the number of routes. Returns weighted (route choice) and unweighted riding minutes of the buses, by route (standing not included).
bus_ride_min <- function(HL, SL, n, v, SP, sc, P) {
  RR <- P$RIDE; wt <- P$PREF_WEIGHTS
  hs <- std_s(HL$L, v, RR$ACC, RR$BRK); sw <- seg_tv(SP, v, sc, w = wt[c("OWN", "SH")], RR$TOP_OWN, RR$CAP_AVG, RR$ACC, RR$BRK, isTRUE(RR$RED_AT_V))
  su <- seg_tv(SP, v, sc, w = c(OWN = 1, SH = 1), RR$TOP_OWN, RR$CAP_AVG, RR$ACC, RR$BRK, isTRUE(RR$RED_AT_V))
  s_std <- numeric(n); s_brt <- numeric(n); w_brt <- numeric(n)
  if (nrow(HL)) { r <- rowsum(hs, HL$ri); s_std[as.integer(rownames(r))] <- r[, 1] }
  if (nrow(SL)) { r <- rowsum(cbind(su$T[SL$seg], sw$TW[SL$seg]), SL$ri); k <- as.integer(rownames(r)); s_brt[k] <- r[, 1]; w_brt[k] <- r[, 2] }
  list(weighted = (wt[["STD"]] * s_std + w_brt) / 60, std = s_std / 60, brt = s_brt / 60) }
