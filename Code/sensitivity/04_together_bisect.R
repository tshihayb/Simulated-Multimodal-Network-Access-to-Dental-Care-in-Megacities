# 04_together_bisect.R: the "all together" row of the break-even sensitivity analysis (Supplementary Appendix Figure 21), step 2 of 3:
#   the break-evens at the row's ends. For one route search, the curves that 03_together_ends.R (step 'pick') named as able to hold the
#   row's lowest or highest break-even, for each re-pick named: the bisection to 1e-6 km/h inside the curve's bracket (the bracket from
#   that route search's grid, 02_together_grids.R), exactly as 01_row_travel_times.R's section 5 (the target's trips and way only, the
#   share recomputed at each midpoint). Each break-even is then checked with trip_time() itself on both ends of its last bracket.
#   The trips, the drives and the fast copy come from Code/lib/sensitivity_rows.R with the route search and its end's walking speed and
#   parking; the re-pick (the pick's margin, the ranking) is set before each curve, as --tol and --rank would set it.
# Check: run on the main routes for the main analysis's re-pick with every curve (--routes main --all-curves t10on), it must give the main
#   row's break-evens of 01_row_travel_times.R exactly (check_together_bisect.R).
# Writes outputs/sensitivity/together/breakeven_speeds_<tag>_s<n>.csv.
# Usage, from the repository's top folder:
#   Rscript Code/sensitivity/04_together_bisect.R 1 --routes C6-2 --walk-kmh 2 --park-station 15   (the runs 03_together_ends.R pick lists)
#   Rscript Code/sensitivity/04_together_bisect.R 1 --routes main --all-curves t10on                (the check run)
# From about 15 minutes to about 70 minutes a route search (the check run on the main routes: about 5 minutes).
source("Code/paths.R")
cat("Break-even sensitivity analysis, all together: the break-evens at the row's ends.\n")
source(file.path(ROOT, "Code", "lib", "sensitivity_rows.R"))   # the options, the trips, the drives, the homes' groups and the fast copy
source(file.path(ROOT, "Code", "lib", "sensitivity_measures.R"))   # MODES, INITS
ALL18 <- arg("--all-curves", "")
SPD <- seq(5, 80, 2.5)
tog <- function(name) chk(file.path("sensitivity", "together", name))   # outputs/ first, then the data record's checkpoints
BR <- fread(need(tog(sprintf("brackets_%s_s%d.csv", if (ALL18 != "") "main" else TAG, SAMPLE))))
if (ALL18 != "") { CAND <- BR[repick == ALL18 & status == "bracket", .(repick, anchor, Mode, Init)]
} else { CA <- fread(need(tog(sprintf("candidates_s%d.csv", SAMPLE)))); CAND <- unique(CA[tag == TAG & kind == "bisect", .(repick, anchor, Mode, Init)]) }
CAND <- merge(CAND, BR[, .(repick, tol, rank, anchor, Mode, Init, lo, hi, status)], by = c("repick", "anchor", "Mode", "Init"), sort = FALSE)
stopifnot(nrow(CAND) > 0L, all(CAND$status == "bracket"))
cat(sprintf("\ncurves to bisect: %d (re-picks %s)\n", nrow(CAND), paste(unique(CAND$repick), collapse = ", ")))
SUB <- list(); RES <- list(); ok_ref <- logical(0)
for (q in unique(CAND$repick)) { cq <- CAND[repick == q]; TOL <- cq$tol[1]; RANK <- cq$rank[1]   # the re-pick, as --tol and --rank set them
  stopifnot(identical(TOL, as.numeric(paste0("0.", substr(q, 2, 3)))))
  for (i in seq_len(nrow(cq))) {   # 01_row_travel_times.R's section 5, for one curve (the bracket from the grid)
    key <- paste(cq$anchor[i], cq$Init[i])
    if (is.null(SUB[[key]])) { tr <- TR[anchor == cq$anchor[i]]; tr <- copy(tr); tr[, og := as.integer(factor(home))]
      tks <- B$trips[trip %in% tr$trip & how == INITS[[cq$Init[i]]] & status == "trip", tk]
      SUB[[key]] <- list(tr = tr, C = mk_codes(tr), F = mk_fast(B, keep_tk = tks), tks = tks) }
    S <- SUB[[key]]; col <- MODES[[cq$Mode[i]]]; ini <- cq$Init[i]
    pf <- function(s) { X <- at_speed(S$F, s); t <- rep(NA_real_, NT); t[X$trip] <- X[[col]]; t <- t[S$tr$trip] + park_t(ini); car <- S$tr$road_km / s * 60 + park_c(ini)
      re <- !is.na(t) & !is.na(car); 100 * agg2(as.numeric(re & t < car), as.numeric(re), S$tr$og, S$C)$val }
    lo <- cq$lo[i]; hi <- cq$hi[i]; stopifnot(pf(lo) >= 50, pf(hi) < 50)
    while (hi - lo > 1e-6) { m <- (lo + hi) / 2; if (pf(m) >= 50) lo <- m else hi <- m }
    be <- (lo + hi) / 2
    Bs <- list(trips = B$trips[tk %in% S$tks], options = B$options[tk %in% S$tks], metro_only = B$metro_only[tk %in% S$tks],
               routes = B$routes[S$F$jr], routes_metro = B$routes_metro[S$F$jq], params = P)
    colr <- c("Metro-only" = "mo_total", "Multimodal" = "mm_total", "Best mode" = "best_min")[[cq$Mode[i]]]
    pr <- function(s) { X <- trip_time(Bs, s, CH = trip_choice(Bs, s, NULL, TOL, RANK == "on")); t <- rep(NA_real_, NT); t[X$trip] <- X[[colr]]; t <- t[S$tr$trip] + park_t(ini); car <- S$tr$road_km / s * 60 + park_c(ini)
      re <- !is.na(t) & !is.na(car); 100 * agg2(as.numeric(re & t < car), as.numeric(re), S$tr$og, S$C)$val }
    ok_ref <- c(ok_ref, pr(lo) >= 50 && pr(hi) < 50)
    RES[[length(RES) + 1L]] <- data.table(tag = TAG, repick = q, tol = TOL, rank = RANK, anchor = cq$anchor[i], Mode = cq$Mode[i], Init = ini, be = be, lo0 = lo, hi0 = hi)
    rm(Bs) }
  cat(sprintf("   re-pick %s: %d curves bisected [%s]\n", q, nrow(cq), el())) }
stopifnot(all(ok_ref))
FO <- outp("sensitivity", "together", sprintf("breakeven_speeds_%s_s%d.csv", TAG, SAMPLE))
RES <- rbindlist(RES); fwrite(RES, FO)
cat(sprintf("checked with trip_time() itself: at the low end of each last bracket the share is at least 50%%, at the high end below 50%% (%d of %d).\n", sum(ok_ref), length(ok_ref)))
cat(sprintf("\nWritten (outputs/sensitivity/together): %s %s. Run time %s.\n", basename(FO), md5_8(FO), el()))
