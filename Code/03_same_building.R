# 03_same_building.R: the drive between a home and a clinic in the same building is 0.
#
# A home and a clinic are in the same building when the home's building point lies within 1 cm of the clinic's building centre (the
# clinics' centres are stored to the centimetre, so such pairs lie 0 to 8 mm apart). For every such pair the car distance is set to 0
# both ways (car_home_to_clinic and car_clinic_to_home) in a copy of the car distance tables of 01_car_distances.R; nothing else changes.
# The walk is checked: it is already 0 for every such pair (02_walk_distances.R joins both to the same point). Also printed: whether
# any home's nearest clinic of each sector by the drive there changes.
# Inputs: car_distances_before_same_building_s<n>.rds (step 01; output folder, else the data record's checkpoints/),
#   walk_distances_s<n>.rds (step 02, for the check), points/facility_centres.csv (the clinics' sectors)
# Outputs (output folder): car_distances_s<n>.rds (the car distance tables used by every later step),
#   same_building_pairs_s<n>.csv (the pairs, with their car distances before)
# Run from the repository's top folder:  Rscript Code/03_same_building.R 1   (about 1 minute; reads a 330 MB file)
#   Rscript Code/03_same_building.R 1 --shortest   (the same for the shortest drives of the sensitivity analysis: reads and writes
#   outputs/sensitivity/car_distances_shortest_before_same_building_s1.rds, car_distances_shortest_s1.rds and same_building_pairs_shortest_s1.csv)
source("Code/paths.R")
suppressMessages(library(data.table)); options(width = 200, warn = 1)
ARGS <- commandArgs(trailingOnly = TRUE); SAMPLE <- if (length(ARGS) && !startsWith(ARGS[1], "--")) as.integer(ARGS[1]) else 1L; stopifnot(!is.na(SAMPLE))
SHORTEST <- "--shortest" %in% ARGS   # the shortest drives of the sensitivity analysis (01_car_distances.R --shortest)
IN  <- if (SHORTEST) ckpt(sprintf("sensitivity/car_distances_shortest_before_same_building_s%d.rds", SAMPLE)) else
  ckpt(sprintf("car_distances_before_same_building_s%d.rds", SAMPLE), if (SAMPLE == 1L) "2806bbd6")
FW  <- ckpt(sprintf("walk_distances_s%d.rds", SAMPLE))
F25 <- need(drec("points", "facility_centres.csv"), "cf5353ce")
OUT <- if (SHORTEST) outp("sensitivity", sprintf("car_distances_shortest_s%d.rds", SAMPLE)) else outp(sprintf("car_distances_s%d.rds", SAMPLE))
OUTP <- if (SHORTEST) outp("sensitivity", sprintf("same_building_pairs_shortest_s%d.csv", SAMPLE)) else outp(sprintf("same_building_pairs_s%d.csv", SAMPLE))
say <- function(...) { writeLines(paste0(...)); flush.console() }
run <- function() {
  say("03_same_building.R sample ", SAMPLE, if (SHORTEST) " --shortest" else "", ", run of ", format(Sys.time(), "%d %b %Y, %H:%M"))
  say("input ", basename(IN), " (MD5 ", md5_8(IN), ")")
  A <- readRDS(IN); H <- as.character(A$homes$id); C <- as.character(A$clinics$id)
  hx <- A$homes$x; hy <- A$homes$y; cx <- A$clinics$x; cy <- A$clinics$y
  P <- list()
  for (s in split(seq_along(hx), ceiling(seq_along(hx) / 1000))) {
    D <- sqrt(outer(hx[s], cx, "-")^2 + outer(hy[s], cy, "-")^2); w <- which(D < 0.01, arr.ind = TRUE)
    if (nrow(w)) P[[length(P) + 1]] <- data.table(h = s[w[, 1]], c = w[, 2], gap_mm = 1000 * D[w]) }
  P <- rbindlist(P); stopifnot(nrow(P) > 0)
  P[, `:=`(home = H[h], clinic = C[c], there_dm = A$car_home_to_clinic[cbind(h, c)], back_dm = A$car_clinic_to_home[cbind(c, h)])]
  sec <- fread(F25, select = c("id", "sector"), colClasses = list(character = "id")); P[, sector := sec$sector[match(clinic, sec$id)]]
  say(sprintf("same-building pairs: %d (%d homes, %d clinics; largest gap %.2f mm); car there over 0: %d (largest %.1f m); car back over 0: %d (largest %.1f m); no car route: %d",
              nrow(P), uniqueN(P$home), uniqueN(P$clinic), max(P$gap_mm), sum(P$there_dm > 0, na.rm = TRUE), max(P$there_dm, na.rm = TRUE) / 10,
              sum(P$back_dm > 0, na.rm = TRUE), max(P$back_dm, na.rm = TRUE) / 10, sum(is.na(P$there_dm) | is.na(P$back_dm))))
  say("the pairs:"); for (r in seq_len(nrow(P))) say(sprintf("  %-7s clinic %-4s %-7s gap %.2f mm; car there %.1f m, back %.1f m", P$home[r], P$clinic[r], P$sector[r], P$gap_mm[r], P$there_dm[r] / 10, P$back_dm[r] / 10))
  # ---- the walk: already 0
  WK <- readRDS(FW)$walk_home_facility_dm; wi <- match(P$home, rownames(WK)); wj <- match(P$clinic, colnames(WK)); stopifnot(!anyNA(wi), !anyNA(wj))
  wv <- WK[cbind(wi, wj)]; rm(WK); invisible(gc())
  say(sprintf("the walk between the same-building pairs: 0 for %d of %d; over 0: %d; no walk: %d", sum(wv == 0, na.rm = TRUE), length(wv), sum(wv > 0, na.rm = TRUE), sum(is.na(wv))))
  # ---- nearest clinic of each sector by the drive there, before and after
  near_of <- function(M, hs, cs) vapply(hs, function(i) { v <- M[i, cs]; if (all(is.na(v))) NA_integer_ else cs[which.min(v)] }, 1L)
  ch <- 0L; aff <- unique(P$h)
  for (s in c("Private", "Public")) { cs <- which(sec$sector[match(C, sec$id)] == s)
    b <- near_of(A$car_home_to_clinic, aff, cs)
    M2 <- A$car_home_to_clinic[aff, , drop = FALSE]; pp <- P[h %in% aff]; M2[cbind(match(pp$h, aff), pp$c)] <- 0L
    a <- near_of(M2, seq_along(aff), cs); n <- sum(b != a, na.rm = TRUE); ch <- ch + n
    say(sprintf("%s: homes whose nearest %s clinic by the drive there changes: %d of the %d same-building homes", s, tolower(s), n, length(aff)))
    if (n) for (k in which(b != a)) say(sprintf("    %s: clinic %s -> %s", H[aff[k]], C[b[k]], C[a[k]])) }
  # ---- apply
  A$car_home_to_clinic[cbind(P$h, P$c)] <- 0L; A$car_clinic_to_home[cbind(P$c, P$h)] <- 0L
  stopifnot(all(A$car_home_to_clinic[cbind(P$h, P$c)] == 0L), all(A$car_clinic_to_home[cbind(P$c, P$h)] == 0L))
  A$about <- c(A$about, sprintf(paste0("The %d home-clinic pairs in the same building (the home's building point within 1 cm of the clinic's building centre) are set to 0 ",
    "both ways in car_home_to_clinic and car_clinic_to_home; everything else is as in %s."), nrow(P), basename(IN)))
  saveRDS(A, OUT)
  fwrite(P[, .(home, clinic, sector, gap_mm = round(gap_mm, 2), car_there_m_before = there_dm / 10, car_back_m_before = back_dm / 10)], OUTP)
  say("written ", basename(OUT), " (MD5 ", md5_8(OUT), ") and ", basename(OUTP), " (MD5 ", md5_8(OUTP), ")")
}
tryCatch(run(), error = function(e) { message("STOPPED: ", conditionMessage(e)); quit(status = 1) })
