# sensitivity_measures.R: the measures at one traffic speed, as the article's travel-time step computes them (functions only; sourced
#   after Code/lib/sensitivity_rows.R by the sensitivity and hour-of-the-week steps). For each target (nearest, median, farthest and
#   random, private and public), transit kind and way to the first stop (by car, "car"; on foot, "walk"):
#     mean_time  the mean travel time (min): each home's mean over its trips in the comparison, then the mean over homes (two stages;
#                random targets: a home's 10 draws);
#     pct        the share faster than the car (%), the same two stages;  saved: the time saved by the trips faster than the car
#                (hours), the same two stages over those trips;  n_reach: homes with a trip in the comparison;  n_win: homes with one faster;
#     the car row (Mode "Car"): the two-stage mean drive time.
#   A trip is in the comparison when it has a transit trip of that kind and a drive. Each kind is compared with its own time: metro-only
#   with the metro-only minutes, multimodal with the multimodal minutes, and the best mode (the kind with the lower weighted minutes, as
#   in Table 1) with the best mode's minutes. Parking minutes (park_t(), park_c()) are added as the row's settings say.
MODES <- c("Metro-only" = "mo_t", "Multimodal" = "mm_t", "Best mode" = "best_t"); INITS <- c(car = "by car", walk = "on foot")
times_of <- function(X, col, how, NT) { i <- which(X$how == how); t <- rep(NA_real_, NT); t[X$trip[i]] <- X[[col]][i]; t }
eval_one <- function(t, car, og, C, md, ini, v) {   # one kind and way at a time (the article's step), kept as the check of measures_at()
  re <- !is.na(t) & !is.na(car); win <- re & t < car
  mt <- agg2(ifelse(re, t, 0), as.numeric(re), og, C); pc <- agg2(as.numeric(win), as.numeric(re), og, C); sv <- agg2(ifelse(win, car - t, 0), as.numeric(win), og, C)
  d <- data.frame(anchor = mt$anchor, Mode = md, Init = ini, speed = v, mean_time = mt$val, n_reach = mt$n_orig, stringsAsFactors = FALSE)
  d$pct <- 100 * pc$val[match(d$anchor, pc$anchor)]; d$saved <- sv$val[match(d$anchor, sv$anchor)] / 60
  d$n_win <- sv$n_orig[match(d$anchor, sv$anchor)]; d$n_win[is.na(d$n_win)] <- 0
  d[, c("anchor", "Mode", "Init", "speed", "mean_time", "pct", "saved", "n_reach", "n_win")] }
measures_at <- function(X, v) {   # eval_one() for the 6 kinds and ways at once: agg2's two rowsum stages on one matrix each (the same sums, column by column)
  car0 <- TR$road_km / v * 60; cols <- vector("list", 24L); k <- 0L; tg <- list()
  for (md in names(MODES)) for (ini in names(INITS)) { t <- times_of(X, MODES[[md]], INITS[[ini]], NT) + park_t(ini); car <- car0 + park_c(ini); re <- !is.na(t) & !is.na(car); win <- re & t < car
    cols[[k + 1L]] <- ifelse(re, t, 0); cols[[k + 2L]] <- as.numeric(re); cols[[k + 3L]] <- as.numeric(win); cols[[k + 4L]] <- ifelse(win, car - t, 0); k <- k + 4L
    tg[[length(tg) + 1L]] <- c(md, ini) }
  S <- rowsum(do.call(cbind, cols), TR$og, reorder = TRUE); MU <- matrix(0, nrow(S), 18L); OK <- matrix(0, nrow(S), 18L)
  for (c in 1:6) { b <- 4L * (c - 1L)
    mus <- list(ifelse(S[, b + 2L] > 0, S[, b + 1L] / S[, b + 2L], NA_real_), ifelse(S[, b + 2L] > 0, S[, b + 3L] / S[, b + 2L], NA_real_),
                ifelse(S[, b + 3L] > 0, S[, b + 4L] / S[, b + 3L], NA_real_))   # mean time; share faster; time saved
    for (q in 1:3) { ok <- is.finite(mus[[q]]); MU[, 3L * (c - 1L) + q] <- ifelse(ok, mus[[q]], 0); OK[, 3L * (c - 1L) + q] <- as.numeric(ok) } }
  N2 <- rowsum(MU, C0$oai, reorder = TRUE); D2 <- rowsum(OK, C0$oai, reorder = TRUE); VAL <- ifelse(D2 > 0, N2 / D2, NA_real_)
  out <- list(data.frame(anchor = roadm$anchor, Mode = "Car", Init = "car", speed = v, mean_time = roadm$val / v * 60, pct = NA_real_, saved = NA_real_,
                         n_reach = roadm$n_orig, n_win = NA_real_, stringsAsFactors = FALSE))
  for (c in 1:6) { i <- 3L * (c - 1L)
    out[[c + 1L]] <- data.frame(anchor = C0$ua, Mode = tg[[c]][1], Init = tg[[c]][2], speed = v, mean_time = unname(VAL[, i + 1L]), pct = 100 * unname(VAL[, i + 2L]),
                                saved = unname(VAL[, i + 3L]) / 60, n_reach = unname(D2[, i + 1L]), n_win = unname(D2[, i + 3L]), stringsAsFactors = FALSE) }
  rbindlist(out) }
