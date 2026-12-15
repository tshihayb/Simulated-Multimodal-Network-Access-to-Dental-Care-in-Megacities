# walk_network.R: the walking network and the walking joins of the dental facilities, bus stops, metro entrances and homes,
# shared by 02_walk_distances.R and 05_home_stop_walks.R.
#
# Both scripts source this file inside their run() with source(..., local = TRUE), so everything it makes belongs to that run.
# Before sourcing, the script sets SAMPLE, NHOMES (NA: every home) and F_HOMES, and the helpers say(), tick(), fm() and toi().
#
# The walking network (data record, networks/walk/; NETWORKS.md describes how it was built and corrected):
#   points (node_x, node_y: metres east and north of 46.7 E, 24.7 N; numbered from 0 in the files, from 1 here); directed arcs
#   (adj_u, adj_v, adj_w in metres; adj_phase 1 for the open network, 2 for the pavements of private streets and what lies behind them);
#   joinable lines (seg_a, seg_b, seg_w: the first n_seg_open are open, the rest the pavements of private streets); the lines of stretches
#   cut off from the network (cut_xy); the street lines (street_xy) with their OpenStreetMap types (street_types.txt); each stop's and
#   metro entrance's joins (stop_joins.csv, entrance_joins.csv). manifest.json lists every file's size and MD5.
# Added here: the access roads drawn by hand for homes far from any mapped street (drawn_roads.csv), walkable both ways, and the three
#   drawn links between drawn roads (drawn_links.csv), joined as the drawn roads are; each drawn road's end joins every other drawn road
#   within 5 m, and, where a street line lies within 5 m, the nearest open line within 30 m. Homes do not join the drawn links.
# The joins:
#   a facility joins the nearest open line on its own side of the street (no street line between), within 30, 80, 200 or 400 m;
#   a home joins the nearest walkable line on its own side, searched outwards with no limit (to 12.8 km); a home whose nearest line is a
#   stretch cut off from the network has no walk; a home with nothing on its side within 12.8 km (a road on every side) joins the nearest
#   joinable line across the road within 400 m whose straight line from the home crosses no motorway or trunk road, unless a cut-off line
#   is nearer with no such road between (then it has no walk). The step from the building to its line is not counted.
#   Stops and entrances join as stop_joins.csv and entrance_joins.csv give: a stop where its own short join (from its kerb place) meets the
#   pavement, a rapid-bus stop at its platform point; an entrance at its door, or at its join point on the pavement.

K0 <- 46.7; L0 <- 24.7; KX <- 111320 * cos(24.7 * (pi / 180)); KY <- 110540.0   # the walking network's metres: x = (lon - K0) * KX, y = (lat - L0) * KY
utm_ll <- function(E, N, zone = 38) {   # UTM zone 38N to latitude and longitude, term by term
  a <- 6378137.0; f <- 1 / 298.257223563; k0 <- 0.9996; e2 <- f * (2 - f); ep2 <- e2 / (1 - e2); x <- E - 500000.0; M <- N / k0
  mu <- M / (a * (1 - e2 / 4 - 3 * e2^2 / 64 - 5 * e2^3 / 256)); e1 <- (1 - sqrt(1 - e2)) / (1 + sqrt(1 - e2))
  p1 <- mu + (3 * e1 / 2 - 27 * e1^3 / 32) * sin(2 * mu) + (21 * e1^2 / 16 - 55 * e1^4 / 32) * sin(4 * mu) + (151 * e1^3 / 96) * sin(6 * mu) + (1097 * e1^4 / 512) * sin(8 * mu)
  N1 <- a / sqrt(1 - e2 * sin(p1)^2); T1 <- tan(p1)^2; C1 <- ep2 * cos(p1)^2; R1 <- a * (1 - e2) / (1 - e2 * sin(p1)^2)^1.5; D_ <- x / (N1 * k0)
  lat <- p1 - (N1 * tan(p1) / R1) * (D_^2 / 2 - (5 + 3 * T1 + 10 * C1 - 4 * C1^2 - 9 * ep2) * D_^4 / 24 + (61 + 90 * T1 + 298 * C1 + 45 * T1^2 - 252 * ep2 - 3 * C1^2) * D_^6 / 720)
  lon <- (D_ - (1 + 2 * T1 + C1) * D_^3 / 6 + (5 - 2 * C1 + 28 * T1 - 3 * C1^2 + 8 * ep2 + 24 * T1^2) * D_^5 / 120) / cos(p1)
  list(lat = lat * (180 / pi), lon = (((zone - 1) * 6 - 180 + 3) * (pi / 180) + lon) * (180 / pi)) }
hyp <- function(a, b) Mod(complex(real = a, imaginary = b))
segd <- function(px, py, x1, y1, x2, y2) {   # the nearest point of each line (x1, y1)-(x2, y2) to (px, py): distance d, position t (0 to 1), point qx, qy
  dx <- x2 - x1; dy <- y2 - y1; L2 <- dx * dx + dy * dy; t <- ((px - x1) * dx + (py - y1) * dy) / L2; t <- pmax(0, pmin(1, t)); t[L2 == 0] <- 0
  qx <- x1 + t * dx; qy <- y1 + t * dy; list(d = hyp(px - qx, py - qy), t = t, qx = qx, qy = qy) }
mkidx <- function(x1, y1, x2, y2, cs) {   # a grid index of lines (cells of cs metres)
  cx0 <- floor(pmin(x1, x2) / cs); cx1 <- floor(pmax(x1, x2) / cs); cy0 <- floor(pmin(y1, y2) / cs); cy1 <- floor(pmax(y1, y2) / cs)
  nx <- cx1 - cx0 + 1; k <- as.integer(nx * (cy1 - cy0 + 1)); i <- rep.int(seq_along(x1), k); off <- sequence(k) - 1L
  D <- data.table(cell = (cx0[i] + off %% nx[i]) * 1e5 + (cy0[i] + off %/% nx[i]), sid = i); setorder(D, cell, sid)
  u <- D[, .(start = .I[1], len = .N), by = cell]; list(cell = u$cell, start = u$start, len = u$len, sid = D$sid) }
lookup <- function(IX, cells) {   # the lines in the given cells
  j <- findInterval(cells, IX$cell); hit <- j > 0; j <- j[hit]; j <- j[IX$cell[j] == cells[hit]]
  if (!length(j)) return(integer(0)); IX$sid[sequence(IX$len[j], from = IX$start[j])] }
cells_around <- function(px, py, rmax, cs) { r <- rmax %/% cs + 1; as.vector(outer((floor(px / cs) + (-r:r)) * 1e5, floor(py / cs) + (-r:r), "+")) }
dij <- function(nn, from, to, w, src, srcd) {   # the walk to every point from a set of sources, each with its starting distance
  g <- make_graph(as.vector(rbind(c(from, rep.int(nn + 1L, length(src))), c(to, src))), n = nn + 1L, directed = TRUE)
  as.numeric(distances(g, v = nn + 1L, mode = "out", weights = c(w, srcd), algorithm = "dijkstra")[1, seq_len(nn)]) }
phases <- function(nn, U1, V1, W1, U, V, W, src, srcd) {   # the two-phase search: the open network first; then, from every point it reached, the arcs into the points it did not reach
  D1 <- dij(nn, U1, V1, W1, src, srcd); re <- is.finite(D1); keep <- !re[V]
  D2 <- dij(nn, U[keep], V[keep], W[keep], which(re), D1[re]); D2[re] <- D1[re]; list(D1 = D1, D2 = D2) }
RADII <- c(30, 80, 200, 400, 800, 1600, 3200, 6400, 12800)

STEP <<- "the network"
XO <- drec("networks", "walk")
MAN <- jsonlite::fromJSON(need(file.path(XO, "manifest.json"), "4e7232e8")); say("walking network: manifest MD5 ", md5_8(file.path(XO, "manifest.json")))
rb <- function(name, what, size, signed = TRUE) { m <- MAN[[name]]; p <- need(file.path(XO, name), m$md5)
  v <- readBin(p, what, n = m$n + 1L, size = size, endian = "little", signed = signed); stopifnot(length(v) == m$n); v }
n <- MAN$n_nodes; nseg <- MAN$n_seg; nsego <- MAN$n_seg_open
X <- rb("node_x.f64", "double", 8); Y <- rb("node_y.f64", "double", 8)
AU <- rb("adj_u.i32", "integer", 4) + 1L; AV <- rb("adj_v.i32", "integer", 4) + 1L; AW <- rb("adj_w.f64", "double", 8); AP <- rb("adj_phase.u8", "integer", 1, signed = FALSE)
SA <- rb("seg_a.i32", "integer", 4) + 1L; SB <- rb("seg_b.i32", "integer", 4) + 1L; SW <- rb("seg_w.f64", "double", 8)
CU <- matrix(rb("cut_xy.f64", "double", 8), ncol = 4, byrow = TRUE); ST <- matrix(rb("street_xy.f64", "double", 8), ncol = 4, byrow = TRUE)
ph1 <- AP == 1L
SL <- mkidx(ST[, 1], ST[, 2], ST[, 3], ST[, 4], 80); CI <- mkidx(CU[, 1], CU[, 2], CU[, 3], CU[, 4], 40)
OFF9 <- as.vector(outer(c(-1e5, 0, 1e5), c(-1, 0, 1), "+"))
STY <- readLines(need(file.path(XO, "street_types.txt"), "f189ea71")); stopifnot(length(STY) == nrow(ST)); UNC <- STY %in% c("motorway", "motorway_link", "trunk", "trunk_link")   # roads a home's join may not cross
crossed <- function(px, py, qx, qy) {   # the street lines that the straight line p-q crosses
  n <- max(1L, as.integer(ceiling(hyp(qx - px, qy - py) / 20))); tt <- (0:n) / n
  cc <- unique(floor((px + tt * (qx - px)) / 80) * 1e5 + floor((py + tt * (qy - py)) / 80))
  ids <- unique(lookup(SL, unique(as.vector(outer(cc, OFF9, "+"))))); if (!length(ids)) return(integer(0))
  ax <- ST[ids, 1]; ay <- ST[ids, 2]; bx <- ST[ids, 3]; by <- ST[ids, 4]
  d1 <- (bx - ax) * (py - ay) - (by - ay) * (px - ax); d2 <- (bx - ax) * (qy - ay) - (by - ay) * (qx - ax)
  d3 <- (qx - px) * (ay - py) - (qy - py) * (ax - px); d4 <- (qx - px) * (by - py) - (qy - py) * (bx - px)
  ids[(d1 > 0) != (d2 > 0) & (d3 > 0) != (d4 > 0)] }
across <- function(px, py, L, rmax = 400) {   # a home with a road on every side: the nearest line whose straight line from the home crosses no motorway or trunk road
  ks <- unique(lookup(L$IX, cells_around(px, py, rmax, 40))); if (!length(ks)) return(NULL)
  s <- segd(px, py, L$x1[ks], L$y1[ks], L$x2[ks], L$y2[ks]); w <- which(s$d <= rmax); if (!length(w)) return(NULL)
  for (j in w[order(s$d[w], ks[w])]) { cr <- if (s$d[j] < 0.5) integer(0) else crossed(px, py, s$qx[j], s$qy[j])
    if (!any(UNC[cr])) return(list(d = s$d[j], k = ks[j], t = s$t[j], cr = cr)) }
  NULL }
street_between <- function(px, py, qx, qy) {   # does the straight line p-q cross a street line?
  n <- max(1L, as.integer(ceiling(hyp(qx - px, qy - py) / 20))); tt <- (0:n) / n
  cc <- unique(floor((px + tt * (qx - px)) / 80) * 1e5 + floor((py + tt * (qy - py)) / 80))
  ids <- lookup(SL, unique(as.vector(outer(cc, OFF9, "+"))))
  if (!length(ids)) return(FALSE)
  ax <- ST[ids, 1]; ay <- ST[ids, 2]; bx <- ST[ids, 3]; by <- ST[ids, 4]
  d1 <- (bx - ax) * (py - ay) - (by - ay) * (px - ax); d2 <- (bx - ax) * (qy - ay) - (by - ay) * (qx - ax)
  d3 <- (qx - px) * (ay - py) - (qy - py) * (ax - px); d4 <- (qx - px) * (by - py) - (qy - py) * (bx - px)
  any((d1 > 0) != (d2 > 0) & (d3 > 0) != (d4 > 0)) }
crosses_any <- function(px, py, qx, qy, ids) {   # for many points q at once: does the straight line p-q cross any of the street lines ids?
  hit <- logical(length(qx)); live <- seq_along(qx)
  for (b in split(ids, ceiling(seq_along(ids) / 16))) { if (!length(live)) break
    x <- qx[live]; y <- qy[live]; h <- logical(length(live))
    for (i in b) { ax <- ST[i, 1]; ay <- ST[i, 2]; bx <- ST[i, 3]; by <- ST[i, 4]
      d1 <- (bx - ax) * (py - ay) - (by - ay) * (px - ax); d2 <- (bx - ax) * (y - ay) - (by - ay) * (x - ax)
      d3 <- (x - px) * (ay - py) - (y - py) * (ax - px); d4 <- (x - px) * (by - py) - (y - py) * (bx - px)
      h <- h | ((d1 > 0) != (d2 > 0) & (d3 > 0) != (d4 > 0)) }
    hit[live[h]] <- TRUE; live <- live[!h] }
  hit }
advance <- function(px, py, rmax, rprev, L, ok = NULL, side = TRUE) {   # the nearest line farther than rprev and within rmax, on the point's own side (side = FALSE: any side); ok: the lines allowed
  ks <- lookup(L$IX, cells_around(px, py, rmax, 40)); if (!length(ks)) return(NULL); ks <- unique(ks); if (!is.null(ok)) ks <- ks[ok[ks]]
  if (!length(ks)) return(NULL)
  s <- segd(px, py, L$x1[ks], L$y1[ks], L$x2[ks], L$y2[ks]); w <- which(s$d <= rmax & s$d > rprev); if (!length(w)) return(NULL)
  w <- w[order(s$d[w], ks[w])]; ans <- function(j) list(d = s$d[j], k = ks[j], t = s$t[j], qx = s$qx[j], qy = s$qy[j])
  if (!side) return(ans(w[1]))
  for (j in head(w, 16)) if (s$d[j] < 0.5 || !street_between(px, py, s$qx[j], s$qy[j])) return(ans(j))
  w <- w[-seq_len(min(16L, length(w)))]; if (!length(w)) return(NULL)
  ns <- unique(lookup(SL, cells_around(px, py, min(rmax, 800), 80)))
  if (length(ns)) { ns <- ns[order(segd(px, py, ST[ns, 1], ST[ns, 2], ST[ns, 3], ST[ns, 4])$d)]; w <- w[s$d[w] < 0.5 | !crosses_any(px, py, s$qx[w], s$qy[w], ns)] }
  for (j in w) if (s$d[j] < 0.5 || !street_between(px, py, s$qx[j], s$qy[j])) return(ans(j))
  NULL }
CL <- list(IX = CI, x1 = CU[, 1], y1 = CU[, 2], x2 = CU[, 3], y2 = CU[, 4])
mkL <- function(sa, sb, sw, XX, YY) list(IX = mkidx(XX[sa], YY[sa], XX[sb], YY[sb], 40), x1 = XX[sa], y1 = YY[sa], x2 = XX[sb], y2 = YY[sb], sa = sa, sb = sb, sw = sw)
LA <- mkL(SA, SB, SW, X, Y); okA <- seq_len(nseg) <= nsego
say(sprintf("walking network: %s points (open network %s), %s arcs, %s joinable lines (open %s), %s cut-off lines",
            fm(n), fm(MAN$n_nodes_phase1), fm(length(AU)), fm(nseg), fm(nsego), fm(nrow(CU))))
STEP <<- "the drawn roads"
RP <- fread(need(file.path(XO, "drawn_roads.csv"), "48b5cfb1"))
DR <- RP[, .(rid = paste("m", place, road), k, lat1, lon1, lat2, lon2)]
DL <- fread(need(file.path(XO, "drawn_links.csv"), "35416c66")); stopifnot(nrow(DL) == 3L, identical(sort(DL$link), c("D1", "D3", "G1")), all(c(DL$end1_drawn_road, DL$end2_drawn_road) %in% DR$rid))
DR <- rbind(DR, DL[, .(rid = paste("w", link), k = 1L, lat1, lon1, lat2, lon2)])   # the three drawn links, as two-point drawn roads
setorder(DR, rid, k)
stopifnot(DR[, all(k == seq_len(.N)) && all(head(lat2, -1) == tail(lat1, -1)) && all(head(lon2, -1) == tail(lon1, -1)), by = rid]$V1)
V0 <- DR[, .(la = c(lat1[1], lat2), lo = c(lon1[1], lon2), j = 0:.N), by = rid]; V0[, node := n + seq_len(.N)]
V0[, `:=`(x = (lo - K0) * KX, y = (la - L0) * KY)]
S0 <- V0[, .(a = head(node, -1), b = tail(node, -1)), by = rid]; XB <- c(X, V0$x); YB <- c(Y, V0$y); S0[, w := hyp(XB[b] - XB[a], YB[b] - YB[a])]
nB <- n + nrow(V0); ENDS <- V0[, .SD[c(1, .N)], by = rid]
JE <- list()
for (e in seq_len(nrow(ENDS))) {   # each drawn road's end: joined to every other drawn road within 5 m, and, with a street line within 5 m, to the nearest open line within 30 m
  E <- ENDS[e]; O <- S0[rid != E$rid]; s <- segd(E$x, E$y, XB[O$a], YB[O$a], XB[O$b], YB[O$b])
  m <- data.table(r = O$rid, i = seq_len(nrow(O)), d = s$d, t = s$t)[d <= 5][order(d, i)][, .SD[1], by = r]
  for (q in seq_len(nrow(m))) { o <- O[m$i[q]]; JE[[length(JE) + 1]] <- data.table(u = E$node, v = c(o$a, o$b), w = m$d[q] + c(m$t[q] * o$w, (1 - m$t[q]) * o$w)) }
  ids <- lookup(SL, cells_around(E$x, E$y, 5, 80))
  if (length(ids) && min(segd(E$x, E$y, ST[ids, 1], ST[ids, 2], ST[ids, 3], ST[ids, 4])$d) <= 5) { o <- advance(E$x, E$y, 30, -1, LA, okA, side = FALSE)
    if (!is.null(o)) JE[[length(JE) + 1]] <- data.table(u = E$node, v = c(SA[o$k], SB[o$k]), w = o$d + c(o$t * SW[o$k], (1 - o$t) * SW[o$k])) }
}
JE <- rbindlist(JE)
BU <- c(S0$a, S0$b, JE$u, JE$v); BV <- c(S0$b, S0$a, JE$v, JE$u); BW <- c(S0$w, S0$w, JE$w, JE$w)
UU <- c(AU, BU); VV <- c(AV, BV); WW <- c(AW, BW); OPEN <- c(ph1, rep(TRUE, length(BU)))   # every arc; OPEN: the open network's arcs and the drawn roads'
NL <- !startsWith(S0$rid, "w "); stopifnot(sum(!NL) == 3L, all(NL[seq_len(sum(NL))]))   # the drawn links' pieces come last ("w" sorts after "m"); homes do not join them
LB <- mkL(c(SA, S0$a[NL]), c(SB, S0$b[NL]), c(SW, S0$w[NL]), XB, YB); okB <- c(okA, rep(TRUE, sum(NL)))
say(sprintf("the three drawn links: %s m, joined as the drawn roads are (their ends' joins: %d); not joinable by homes", paste(sprintf("%.1f", S0$w[!NL]), collapse = " m and "), sum(JE$u %in% ENDS[startsWith(rid, "w "), node]) + sum(JE$v %in% ENDS[startsWith(rid, "w "), node])))
say(sprintf("drawn access roads: %d (%s pieces); walkable both ways", uniqueN(DR$rid[!startsWith(DR$rid, "w ")]), fm(sum(NL))))
STEP <<- "the open pieces"
comp <- components(make_graph(as.vector(rbind(UU[OPEN], VV[OPEN])), n = nB, directed = TRUE), mode = "weak")$membership
STEP <<- "the facilities"
FC <- fread(need(drec("points", "facility_centres.csv"), "cf5353ce"), select = c("id", "sector", "centre_lat", "centre_lon"))
stopifnot(nrow(FC) == 766L, all(FC$sector %in% c("Private", "Public")))
FC[, `:=`(x = (centre_lon - K0) * KX, y = (centre_lat - L0) * KY)]
J <- rbindlist(lapply(seq_len(nrow(FC)), function(i) { o <- NULL; rp <- -1   # the nearest open line on its own side, within 30, 80, 200 or 400 m
  for (rmax in c(30, 80, 200, 400)) { o <- advance(FC$x[i], FC$y[i], rmax, rp, LA, okA); if (!is.null(o)) break; rp <- rmax }
  if (is.null(o)) data.table(ck = NA_integer_, ct = NA_real_, cd = NA_real_) else data.table(ck = o$k, ct = o$t, cd = o$d) }))
FC <- cbind(FC, J); stopifnot(!anyNA(FC$ck))
jb <- table(cut(FC$cd, c(-Inf, 30, 80, 200, 400)))
say(sprintf("facilities %d (private %d, public %d); walking join: within 30 m %d, 30-80 m %d, 80-200 m %d, 200-400 m %d",
            nrow(FC), sum(FC$sector == "Private"), sum(FC$sector == "Public"), jb[1], jb[2], jb[3], jb[4]))
cf <- comp[LB$sa[FC$ck]]; stopifnot(all(comp[LB$sb[FC$ck]] == cf))
say(sprintf("facilities' open pieces: %s", paste(sprintf("piece %d: %d facilities", as.integer(names(table(cf))), as.integer(table(cf))), collapse = "; ")))
FCH <- FC; cfh <- cf   # the facilities walked from: all 766
STEP <<- "the stops and entrances"
SJ <- fread(need(file.path(XO, "stop_joins.csv"), MAN[["stop_joins.csv"]]$md5), colClasses = c(code = "character"))
EJ <- fread(need(file.path(XO, "entrance_joins.csv"), MAN[["entrance_joins.csv"]]$md5))
SCODE <- unique(SJ$code); SIDX <- split(seq_len(nrow(SJ)), factor(SJ$code, levels = SCODE)); SNAME <- SJ$name[match(SCODE, SJ$code)]; SKIND <- SJ$kind[match(SCODE, SJ$code)]
ED <- EJ[is.na(a)]; EP <- EJ[!is.na(a)]; ECODE <- ED$entry; EPI <- split(seq_len(nrow(EP)), factor(EP$entry, levels = ECODE))
say(sprintf("stops %s (standard %s, BRT %s; join ends %s; own join, kerb to pavement: median %.1f m, largest %.1f m); entrances %d (joined to a line %d; their own join median %.1f m)",
            fm(length(SCODE)), fm(sum(SKIND == "standard")), fm(sum(SKIND == "BRT")), fm(nrow(SJ)), median(SJ[kind == "standard", stretch_m]), max(SJ$stretch_m),
            length(ECODE), uniqueN(EP$entry), median(EP$stretch_m + EP$extra_m)))
STEP <<- "the homes"
H <- fread(need(F_HOMES, if (SAMPLE == 1L) "2609d250"), colClasses = c(id = "character", x = "double", y = "double")); stopifnot(nrow(H) == 10000L)
if (!is.na(NHOMES)) H <- H[unique(round(seq(1, nrow(H), length.out = min(NHOMES, nrow(H)))))]   # a test on part of the homes, spread over the sample
ll <- utm_ll(H$x, H$y); hx <- (ll$lon - K0) * KX; hy <- (ll$lat - L0) * KY; t1 <- Sys.time()
HJ <- rbindlist(lapply(seq_len(nrow(H)), function(i) {   # each home's join
  if (i %% 2000 == 0) tick("   homes joined: ", i)
  om <- oc <- NULL; rp <- -1
  for (rmax in RADII) { om <- advance(hx[i], hy[i], rmax, rp, LB); oc <- advance(hx[i], hy[i], rmax, rp, CL); if (!is.null(om) || !is.null(oc)) break; rp <- rmax }
  if (!is.null(oc) && (is.null(om) || oc$d < om$d)) return(data.table(out = "cut off", k = NA_integer_, t = NA_real_, d = oc$d, rule = FALSE))
  if (is.null(om)) {   # nothing on its side within 12.8 km: the nearest joinable line with no motorway or trunk road between, within 400 m
    om <- across(hx[i], hy[i], LB); oc <- across(hx[i], hy[i], CL)
    if (!is.null(oc) && (is.null(om) || oc$d < om$d)) return(data.table(out = "cut off", k = NA_integer_, t = NA_real_, d = oc$d, rule = TRUE))
    if (is.null(om)) return(data.table(out = "nothing on its side within 12.8 km", k = NA_integer_, t = NA_real_, d = NA_real_, rule = TRUE))
    return(data.table(out = "line", k = om$k, t = om$t, d = om$d, rule = TRUE)) }
  data.table(out = "line", k = om$k, t = om$t, d = om$d, rule = FALSE) }))
HJ[, kind := fifelse(is.na(k), NA_character_, fifelse(k <= nsego, "open pavement or path", fifelse(k <= nseg, "private street's pavement", "drawn access road")))]
say(sprintf("sample %d homes joined (%.0f s): %s", SAMPLE, as.numeric(difftime(Sys.time(), t1, units = "secs")), paste(names(table(HJ$out)), table(HJ$out), sep = " ", collapse = "; ")))
say(sprintf("   homes with a road on every side: %d homes had nothing on their side within 12.8 km; of these %d join a line across the road, %d are cut off by a nearer cut-off line, %d have no line within 400 m without a motorway or trunk road between",
            sum(HJ$rule), sum(HJ$rule & HJ$out == "line"), sum(HJ$rule & HJ$out == "cut off"), sum(HJ$rule & HJ$out != "line" & HJ$out != "cut off")))
say(sprintf("   line joined: %s; the step to it (not counted): median %.1f m, 90th percentile %.1f m, largest %.1f m",
            paste(names(table(HJ$kind)), table(HJ$kind), sep = " ", collapse = "; "), median(HJ$d[HJ$out == "line"]), quantile(HJ$d[HJ$out == "line"], 0.9), max(HJ$d[HJ$out == "line"])))
hk <- HJ$k; hl <- !is.na(hk); ia <- LB$sa[hk[hl]]; ib <- LB$sb[hk[hl]]; ht <- HJ$t[hl]; hw <- LB$sw[hk[hl]]
