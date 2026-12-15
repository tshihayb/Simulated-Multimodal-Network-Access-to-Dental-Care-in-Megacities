# Supplementary Appendix Table 1, the rows of the uniform sample and of the facilities: the modelled distances against Google Maps.
#
# What it does. For each request (a pair of points, by car or on foot) it sets the model's distance beside the shortest of the routes
# Google Maps offered for the same two points, and computes, for each kind of trip: the ratio model / Google Maps (both zero = 1; Google
# zero and the model above zero = infinite), its median, its 2.5th and 97.5th percentiles (the 95% limits of agreement, by linear
# interpolation), the share within 10% and within 20% (inclusive), Lin's concordance correlation on the original scale (population
# variances), the median absolute gap and the median Google Maps distance. A request without a modelled distance counts as "no modelled
# distance"; otherwise one without an OK answer counts as "no Google route"; otherwise it is compared. Google's first route is reported
# beside the shortest as a check (the model measures the shortest route).
#
# The requests (repo/Data/validation/): 1,000 of the uniform sample's homes that have a walk and a drive to every facility, drawn at
# random (125 for each pairing of the nearest, median, farthest or a random facility by the drive with the private or public sector);
# each home asks for the drive there, the drive back and the walk to the same facility, and for its first leg (half drive to the bus
# stop nearest by the drive and walk to the metro entrance nearest on foot, the other half the reverse). Every facility asks for its last
# walk from the stop and from the metro entrance nearest it on foot, and for its drives to and from its nearest bus stop and metro
# entrance; every transfer walk between stops and stations is asked too. Google Maps gets the model's own points: where the home and the
# facility join the road (drives) or the pavement (walks), the stop's drop-off point (drives) or kerb place (walks), and the entrance.
#   google_check_requests.csv        the requests of the homes, the facilities' walks and the transfers, with the model's distance
#   google_check_clinic_drives.csv   the facilities' drives to and from their nearest bus stop and metro entrance (requests d2_05001 on,
#                                    in file order)
#   google_check_walks_final.csv     the walks measured again on the final walking network (two corner crossings were added after the
#                                    requests were made; each request keeps its own two ends, the places Google Maps was asked about);
#                                    these distances replace the first ones, request by request (only walks change, all shorter)
#
# Google Maps' answers are NOT deposited (Google's terms do not allow it). To run this script, ask Google Maps for every request with
# Code/records/validation/01_make_request_sheets.R and 02_ask_google_maps.gs (see README.md), and put the downloaded sheets (.xlsx or
# .csv, with the columns req, google_min_m and status among others) in the folder named by the environment variable CDOE_GOOGLE_ANSWERS
# (default Data/google_answers). A request answered twice keeps its OK answer, the later file winning between two OK answers.
# Google Maps changes over time, so new answers will not give exactly the article's numbers.
#
# Output (output folder, validation/): google_check_rows.csv (one row per request, joined to the answer) and google_check_summary.csv
# (every kind of trip: the article's measures).
# Run from the repository's top folder:  Rscript Code/records/validation/03_compare_with_google.R   (under a minute)
source("Code/paths.R")
suppressPackageStartupMessages({ library(data.table); library(readxl) })
md5 <- function(f) unname(tools::md5sum(f))
LOG <- character(); say <- function(...) { s <- sprintf(...); cat(s, "\n", sep = ""); LOG <<- c(LOG, s) }
fm <- function(x) formatC(x, format = "d", big.mark = ",")
# the walks measured again on the final walking network replace the first ones, request by request (each to the place Google Maps was asked about)
final_walks <- function(M, X, lab) {
  X <- as.data.table(X); stopifnot(nrow(X) == nrow(M), !anyDuplicated(X$req), setequal(X$req, M$req)); X <- X[match(M$req, X$req)]
  s9 <- (is.na(X$model_m_first) & is.na(M$model_m)) | (!is.na(X$model_m_first) & !is.na(M$model_m) & abs(X$model_m_first - M$model_m) <= 0.05)
  stopifnot(all(s9))   # the file's first column is the request file's model distance, request by request
  ch <- !((is.na(X$model_m_final) & is.na(M$model_m)) | (!is.na(X$model_m_final) & !is.na(M$model_m) & abs(X$model_m_final - M$model_m) <= 0.05))
  stopifnot(all(M$mode[ch] == "walking"), all(!is.na(X$model_m_final[ch]) & !is.na(M$model_m[ch]) & X$model_m_final[ch] < M$model_m[ch]))
  say("%s: the model's first distances replaced by those on the final walking network: %s of %s requests differ, all of them walks, all shorter",
      lab, fm(sum(ch)), fm(nrow(M)))
  for (p in unique(M$part[ch])) { q <- ch & M$part == p; say("%s:    %s: %s shorter (median %.1f m, most %.1f m)", lab, p, fm(sum(q)), median((M$model_m - X$model_m_final)[q]), max((M$model_m - X$model_m_final)[q])) }
  M[, model_m := X$model_m_final]; M }
say("Comparison with Google Maps, run %s", format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
GDIR <- Sys.getenv("CDOE_GOOGLE_ANSWERS", dat("google_answers"))

# ---------------- Google's answers ----------------
NUMC <- c("origin_lat", "origin_lon", "dest_lat", "dest_lon", "google_first_m", "google_min_m", "google_first_s", "google_min_s", "n_routes",
          "g_start_lat", "g_start_lon", "g_end_lat", "g_end_lon")
read_answers <- function(files) {
  rbindlist(lapply(seq_along(files), function(k) { f <- files[k]
    one <- function(d, s) { d <- as.data.table(d); if (!all(c("req", "google_min_m", "status") %in% names(d))) return(NULL)
      d <- d[, intersect(c("req", "part", "mode", NUMC, "all_routes_m", "status", "checked_at", "polyline"), names(d)), with = FALSE]
      d[, `:=`(file_no = k, file = basename(f), sheet = s)]; d }
    if (grepl("\\.xlsx$", f, ignore.case = TRUE)) rbindlist(lapply(excel_sheets(f), function(s) one(read_excel(f, sheet = s, col_types = "text"), s)), fill = TRUE)
    else one(fread(f, colClasses = "character"), "")
  }), fill = TRUE)
}
GF <- list.files(GDIR, pattern = "\\.(xlsx|csv)$", full.names = TRUE, ignore.case = TRUE)
stopifnot(length(GF) > 0)
for (f in GF) say("  Google file: %s (MD5 %s)", basename(f), md5(f))
G <- read_answers(GF)
for (v in intersect(NUMC, names(G))) set(G, j = v, value = suppressWarnings(as.numeric(G[[v]])))
G[is.na(status), status := ""]
say("  answer rows read: %s (%s)", fm(nrow(G)), paste(G[, .N, by = .(file, sheet)][, sprintf("%s [%s] %s", file, sheet, fm(N))], collapse = "; "))
G[, ok := status == "OK"]; setorder(G, req, -ok, -file_no); G <- G[!duplicated(req)]
say("  requests with an answer: %s; status: %s", fm(nrow(G)), paste(G[, .N, by = .(s = substr(status, 1, 40))][order(-N)][, sprintf("%s %s", s, fm(N))], collapse = "; "))

# ---------------- the model's distances ----------------
cc <- c(req = "character", place = "character", home = "character", clinic = "character", group = "character", sector = "character", sample = "character")
f1 <- need(dat("validation", "google_check_requests.csv"), "bfcc4b6a"); M <- fread(f1, colClasses = cc)
fw <- need(dat("validation", "google_check_walks_final.csv"), "0d78048a")
M <- final_walks(M, fread(fw, colClasses = c(req = "character", home = "character", clinic = "character", place_asked = "character", nearest_now = "character")), "homes, walks and transfers")
fc <- need(dat("validation", "google_check_clinic_drives.csv"), "d5625abc"); CD <- fread(fc, colClasses = cc)
CD[, req := sprintf("d2_%05d", 5000L + seq_len(.N))]   # the facilities' drives are requests d2_05001 on, in file order
# only the facilities' drives that were asked are compared
M <- rbind(M, CD[req %in% G$req], use.names = TRUE, fill = TRUE)
say("  model requests: %s (%s)", fm(nrow(M)), paste(M[, .N, by = part][, sprintf("%s %s", part, fm(N))], collapse = "; "))
J <- merge(M, G[, !c("part", "mode"), with = FALSE], by = "req", all.x = TRUE, sort = FALSE)
J[is.na(status), status := "not asked yet"]
# the sheet must hold the same points as the model's file
dd <- J[status != "not asked yet", max(abs(c(origin_lat - olat, origin_lon - olon, dest_lat - dlat, dest_lon - dlon)), na.rm = TRUE)]
say("  points in the sheet against the model's file: largest difference %.1e degrees", dd); stopifnot(dd < 1e-6)
KX <- 111320 * cos(24.7 * pi / 180); KY <- 110540
J[, snap_o := sqrt(((g_start_lon - olon) * KX)^2 + ((g_start_lat - olat) * KY)^2)]
J[, snap_d := sqrt(((g_end_lon - dlon) * KX)^2 + ((g_end_lat - dlat) * KY)^2)]
J[, g := google_min_m][, g1 := google_first_m]
J[, ratio := fifelse(g == 0, fifelse(model_m == 0, 1, Inf), model_m / g)]
J[, unit := fifelse(is.na(model_m), "no modelled distance", fifelse(status == "OK", "compared", fifelse(status == "not asked yet", "not asked yet", "no Google route")))]

# ---------------- measures ----------------
ccc <- function(x, y) { mx <- mean(x); my <- mean(y); vx <- mean((x - mx)^2); vy <- mean((y - my)^2); 2 * mean((x - mx) * (y - my)) / (vx + vy + (mx - my)^2) }
within <- function(a, b, t) ifelse(b > 0, abs(a / b - 1) <= t, a == 0)
meas <- function(D, gcol = "g") {
  X <- D[unit == "compared"]; a <- X$model_m; b <- X[[gcol]]; r <- ifelse(b == 0, ifelse(a == 0, 1, Inf), a / b)
  if (!length(a)) return(data.table(sampled = nrow(D), no_model = sum(D$unit == "no modelled distance"), no_route = sum(D$unit == "no Google route"), compared = 0L))
  q <- quantile(r, c(.025, .975), type = 7, names = FALSE)
  data.table(sampled = nrow(D), no_model = sum(D$unit == "no modelled distance"), no_route = sum(D$unit == "no Google route"),
             not_asked = sum(D$unit == "not asked yet"), compared = length(a), median_ratio = round(median(r), 3), lim_lo = round(q[1], 2), lim_hi = round(q[2], 2),
             w10 = sum(within(a, b, .1)), w10_pct = round(100 * mean(within(a, b, .1)), 1), w20 = sum(within(a, b, .2)), w20_pct = round(100 * mean(within(a, b, .2)), 1),
             over_1_5 = sum(r > 1.5), under_0_67 = sum(r < 1 / 1.5), ccc = round(ccc(a, b), 3), median_gap_m = round(median(abs(a - b)), 1),
             median_google_km = round(median(b) / 1000, 3), median_model_km = round(median(a) / 1000, 3))
}
line <- function(lbl, D, gcol = "g") { m <- meas(D, gcol); m <- cbind(data.table(row = lbl), m); m }
show <- function(T) { for (i in seq_len(nrow(T))) { x <- T[i]
  if (x$compared == 0) { say("  %-58s sampled %s, compared 0", x$row, fm(x$sampled)); next }
  say("  %-58s n %5s | no model %3d, no route %3d%s | median %.3f | limits %.2f to %.2f | within 10%% %s (%.1f%%), 20%% %s (%.1f%%) | >1.5x %d, <0.67x %d | CCC %.3f | gap %.0f m | Google %.2f km",
      x$row, fm(x$compared), x$no_model, x$no_route, if (isTRUE(x$not_asked > 0)) sprintf(", not asked %d", x$not_asked) else "", x$median_ratio, x$lim_lo, x$lim_hi,
      fm(x$w10), x$w10_pct, fm(x$w20), x$w20_pct, x$over_1_5, x$under_0_67, x$ccc, x$median_gap_m, x$median_google_km) } }

PARTS <- c("drive there", "drive back", "walk to clinic", "drive to stop", "drive to entrance", "walk to stop", "walk to entrance",
           "clinic walk from stop", "clinic walk from entrance", "transfer walk", "clinic drive to stop", "clinic drive from stop",
           "clinic drive to entrance", "clinic drive from entrance")
PARTS <- PARTS[PARTS %in% J$part]
say(""); say("== 1. Each part (Google's shortest route) ==")
T1 <- rbindlist(lapply(PARTS, function(p) line(p, J[part == p]))); show(T1)
say(""); say("== 1b. The same with Google's FIRST route (a check: the model measures the shortest) ==")
T1b <- rbindlist(lapply(PARTS, function(p) line(paste(p, "(first route)"), J[part == p], "g1"))); show(T1b)

say(""); say("== 2. The rows of Supplementary Appendix Table 1 ==")
T2 <- rbindlist(list(
  line("Car: home to clinic (drive there)", J[part == "drive there"]),
  line("Car: clinic to home (drive back)", J[part == "drive back"]),
  line("Car: home to nearest stop or entrance (drop-off)", J[part %in% c("drive to stop", "drive to entrance")]),
  if (any(grepl("^clinic drive", J$part))) line("Car: clinic and its nearest stop or station, both ways", J[grepl("^clinic drive", part)]),
  line("Walk: home to clinic", J[part == "walk to clinic"]),
  line("Walk: home to nearest stop or entrance on foot", J[part %in% c("walk to stop", "walk to entrance")]),
  line("Walk: clinic's nearest stop or entrance on foot to the clinic", J[part %in% c("clinic walk from stop", "clinic walk from entrance")]),
  line("Walk: transfers (the transfer walks the transit network uses)", J[part == "transfer walk"])))
show(T2)

say(""); say("== 3. Home-to-clinic rows by clinic (group x sector) ==")
for (p in intersect(c("drive there", "drive back", "walk to clinic"), PARTS)) {
  say("-- %s", p)
  show(rbindlist(lapply(c("nearest", "median", "farthest", "random"), function(gr) rbindlist(lapply(c("Private", "Public"), function(se)
    line(sprintf("%s %s", gr, se), J[part == p & group == gr & sector == se]))))))
}
say(""); say("== 4. By distance band (Google's shortest route) ==")
BANDS <- c(0, 500, 1000, 2000, 5000, 10000, 20000, Inf); BL <- c("under 0.5 km", "0.5-1 km", "1-2 km", "2-5 km", "5-10 km", "10-20 km", "20 km and over")
J[, band := cut(g, BANDS, labels = BL, right = FALSE)]
for (p in PARTS) { say("-- %s", p); X <- J[part == p & unit == "compared"]
  show(rbindlist(lapply(BL, function(b) if (X[band == b, .N]) line(b, X[band == b])))) }
say(""); say("== 5. The 500 m line (walks to the nearest stop or entrance; model and Google each on the same side?) ==")
for (p in intersect(c("walk to stop", "walk to entrance", "clinic walk from stop", "clinic walk from entrance"), PARTS)) {
  X <- J[part == p & unit == "compared"]
  t <- X[, .N, by = .(model = fifelse(model_m <= 500, "model within 500 m", "model over 500 m"), google = fifelse(g <= 500, "Google within 500 m", "Google over 500 m"))]
  agree <- X[, sum((model_m <= 500) == (g <= 500))]
  say("  %-28s n %d: same side %d (%.1f%%); %s", p, nrow(X), agree, 100 * agree / nrow(X), paste(t[order(model, google)][, sprintf("[%s, %s] %d", model, google, N)], collapse = "; "))
}
say(""); say("== 6. Drive back against drive there (one-way streets) ==")
if (all(c("drive there", "drive back") %in% PARTS)) {
  W <- merge(J[part == "drive there" & unit == "compared", .(home, clinic, mt = model_m, gt = g)], J[part == "drive back" & unit == "compared", .(home, clinic, mb = model_m, gb = g)], by = c("home", "clinic"))
  W[, `:=`(dm = mb - mt, dg = gb - gt)]
  say("  homes with both answers %d; back minus there: model median %.0f m (IQR %.0f to %.0f), Google median %.0f m (IQR %.0f to %.0f); Lin's concordance of the two differences %.3f",
      nrow(W), median(W$dm), quantile(W$dm, .25), quantile(W$dm, .75), median(W$dg), quantile(W$dg, .25), quantile(W$dg, .75), ccc(W$dm, W$dg))
  W[, `:=`(asym_m = abs(dm) > 0.1 * pmin(mt, mb), asym_g = abs(dg) > 0.1 * pmin(gt, gb))]
  say("  back and there differ by more than 10%%: model %d, Google %d, both %d; when both, the same longer direction: %d",
      sum(W$asym_m), sum(W$asym_g), sum(W$asym_m & W$asym_g), W[asym_m & asym_g, sum(sign(dm) == sign(dg))])
}
say(""); say("== 7. Where Google started and ended (distance from the model's points) ==")
for (p in PARTS) { X <- J[part == p & unit == "compared"]
  say("  %-28s start: median %.1f m, 95th %.1f m, over 50 m %d | end: median %.1f m, 95th %.1f m, over 50 m %d", p,
      median(X$snap_o), quantile(X$snap_o, .95), sum(X$snap_o > 50), median(X$snap_d), quantile(X$snap_d, .95), sum(X$snap_d > 50)) }
say(""); say("== 8. Requests without a Google route ==")
say("  %s", paste(J[unit == "no Google route", .N, by = .(part, s = substr(status, 1, 30))][, sprintf("%s: %s %d", part, s, N)], collapse = "; "))

NWR <- J[part == "home with no walk"]
if (nrow(NWR)) { say(""); say("== 9. Homes with no walk on the walking network (Google asked from the home itself to its nearest private clinic by the drive) ==")
  for (i in seq_len(nrow(NWR))) say("  %s %s (%s) to clinic %s: Google %s (shortest %s m, first %s m, %s routes)", NWR$req[i], NWR$home[i], NWR$place[i], NWR$clinic[i], NWR$status[i],
                                    fm(NWR$g[i]), fm(NWR$g1[i]), NWR$n_routes[i]) }
OUT <- J[, .(req, part, sample, home, group, sector, clinic, place, place_name, place_kind, end_no, model_m, google_min_m = g, google_first_m = g1, n_routes, ratio = round(ratio, 4),
             status, unit, snap_o = round(snap_o, 1), snap_d = round(snap_d, 1), olat, olon, dlat, dlon, g_start_lat, g_start_lon, g_end_lat, g_end_lon, all_routes_m, polyline)]
fwrite(OUT, outp("validation", "google_check_rows.csv")); fwrite(rbind(T1, T1b, T2, fill = TRUE), outp("validation", "google_check_summary.csv"))
say(""); say("written %s, %s", outp("validation", "google_check_rows.csv"), outp("validation", "google_check_summary.csv"))
