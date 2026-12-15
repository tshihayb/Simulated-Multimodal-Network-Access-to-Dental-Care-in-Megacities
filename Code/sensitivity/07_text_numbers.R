# 07_text_numbers.R: the sensitivity analysis's numbers in the article's text (Results and Discussion), for one sample, from the finished
#   outputs. City-wide values only (shares of trips, medians, break-even speeds of whole curves, counts).
#   A. The two restrictions (05_restrictions.R): the share of each target's trips within a short walk, and the largest change of the
#      break-even for each restriction (curves with a break-even with and without the trips set aside).
#   B. The shortest car route (01_row_travel_times.R, row carshort): the change of each break-even against the main analysis, and the
#      change in drive length: each trip's drive at 24.8 km/h in the main analysis and on the shortest route (drive minutes are length /
#      speed, so the percentage is the length's).
#   C. The bars (06_tornado_figure.R's values): each setting's lowest and highest change, and how many changes reach an end with no
#      break-even (a bound).
#   D. All together (03_together_ends.R): the lowest and highest break-even of the median, farthest and random targets, both sectors, the
#      two transit kinds, by trip start; the nearest target's ends; the highest ends against the two reference speeds (24.8 and 37.8 km/h).
#   The article states these numbers for both samples; the population-weighted sample's are made from population data that cannot be
#   shared, so this script gives the uniform sample's.
# A section whose files are missing is skipped with a note. Inputs: outputs/ first, then the data record's checkpoints (MD5 checked).
# Writes outputs/sensitivity/text_numbers_s<n>.txt (what it prints).
# Usage, from the repository's top folder: Rscript Code/sensitivity/07_text_numbers.R 1 [--light]
#   (--light: without the drive lengths, which read the two large trip files)      About 1 minute.
source("Code/paths.R")
suppressMessages(library(data.table))
ARGS <- commandArgs(TRUE); LIGHT <- "--light" %in% ARGS; SAMPLE <- as.integer(ARGS[1]); stopifnot(!is.na(SAMPLE))
source(file.path(ROOT, "Code", "lib", "sensitivity_checkpoints.R"))   # ckpt(): outputs/ first, then the deposited copy (MD5 checked)
OUT <- outp("sensitivity", sprintf("text_numbers_s%d.txt", SAMPLE))
zz <- file(OUT, open = "wt"); sink(zz, split = TRUE)
fin <- function(name) if (file.exists(chk(name))) ckpt(name) else { cat("   not found:", name, "\n"); NA_character_ }   # an input, or NA (the section is skipped)
have <- function(...) all(!is.na(c(...)))
f2 <- function(x) formatC(x, format = "f", digits = 2)
TG <- function(anchor) sub("_.*", "", anchor)
sec <- function(name, expr) tryCatch(expr, error = function(e) cat(sprintf("   %s: FAILED (%s)\n", name, conditionMessage(e))))
cat(sprintf("The sensitivity analysis's numbers in the text, sample %d\n", SAMPLE))

# ---- A. the restrictions
cat("\n(A) THE TWO RESTRICTIONS\n")
sec("A", {
  lg <- fin(sprintf("sensitivity/restrictions/walk_shares_s%d.csv", SAMPLE)); fb <- fin(sprintf("sensitivity/restrictions/breakeven_speeds_s%d.csv", SAMPLE))
  cat(sprintf("sample %d:\n", SAMPLE))
  if (have(lg, fb)) {
    w <- fread(lg); stopifnot(nrow(w) == 8L); pc <- grep("^pct_", names(w), value = TRUE)
    cat(sprintf("   share of each target's trips within a short walk (%%; %s), at %s m:\n", md5_8(lg), paste(sub("pct_", "", pc), collapse = ", ")))
    for (a in w$anchor) cat(sprintf("     %-14s %s\n", a, paste(f2(unlist(w[anchor == a, ..pc])), collapse = "  ")))
    b <- fread(fb); stopifnot(nrow(b) == 480L, setequal(unique(b$kind), c("none", "short", "quicker")))
    stopifnot(all(abs(b[!is.na(be) & !is.na(be_main), change - (be - be_main)]) < 1e-9), all(b[kind == "none" & !is.na(be_main), abs(be - be_main)] < 1e-9))
    cat(sprintf("   the break-even with the trips set aside (%s; curves with a break-even with and without; the change in km/h):\n", md5_8(fb)))
    for (k in c("short", "quicker")) {
      x <- b[kind == k]; y <- x[!is.na(be) & !is.na(be_main)]; i <- which.max(abs(y$change))
      cat(sprintf("     %-7s versions %d, curve-versions compared %d; largest change %+.4f km/h (%s, %s, %s, %s); gain a break-even %d, lose one %d\n", k,
                  uniqueN(x$version), nrow(y), y$change[i], y$version[i], y$anchor[i], y$Mode[i], y$Init[i],
                  sum(!is.na(x$be) & is.na(x$be_main)), sum(is.na(x$be) & !is.na(x$be_main))))
    }
  }
})

# ---- B. the shortest car route
cat("\n(B) THE SHORTEST CAR ROUTE\n")
drives <- function(f) {   # each trip's drive (minutes at 24.8 km/h) and, for transit started by car, the drives to the first stop
  m <- readRDS(f); setDT(m); stopifnot(all(c(24.8, 37.8) %in% m$v))
  x <- unique(m[v == 24.8, .(trip, dest_type, clinic, drive_min)]); stopifnot(!anyDuplicated(x$trip))
  l <- m[v == 24.8 & how == "by car", .(trip, mm_leg1, mo_leg1)]; stopifnot(!anyDuplicated(l$trip))
  r <- unique(m[v == 37.8, .(trip, drive_min)])[x, on = "trip", nomatch = NULL]
  stopifnot(nrow(r) == nrow(x), all(abs(r$i.drive_min / r$drive_min - 37.8 / 24.8) < 1e-9 | r$i.drive_min == 0))   # minutes = length / speed
  rm(m, r); invisible(gc()); list(x = x, l = l) }
sec("B", {
  fm <- fin(sprintf("breakeven_speeds_s%d.csv", SAMPLE)); fs <- fin(sprintf("sensitivity/rows/breakeven_speeds_carshort_s%d.csv", SAMPLE))
  cat(sprintf("sample %d:\n", SAMPLE))
  if (have(fm, fs)) {
    k <- merge(fread(fm)[, .(anchor, Mode, Init, be_main = be)], fread(fs)[, .(anchor, Mode, Init, be_short = be)], by = c("anchor", "Mode", "Init"))
    stopifnot(nrow(k) == 48L); y <- k[!is.na(be_main) & !is.na(be_short)]; y[, ch := be_short - be_main]
    cat(sprintf("   break-evens (%s against the main %s): with one in both %d, main only %d, shortest only %d; change %+.2f to %+.2f km/h, largest in size %.2f\n",
                md5_8(fs), md5_8(fm), nrow(y), k[!is.na(be_main) & is.na(be_short), .N], k[is.na(be_main) & !is.na(be_short), .N], min(y$ch), max(y$ch), max(abs(y$ch))))
    for (md in c("Metro-only", "Multimodal")) for (ii in c("car", "walk")) { z <- y[Mode == md & Init == ii]
      cat(sprintf("     %-10s %-4s %+.2f to %+.2f\n", md, ii, min(z$ch), max(z$ch))) }
  }
  if (LIGHT) cat("   drive lengths left out (--light)\n") else {
    tm <- fin(sprintf("trips_at_24_8_and_37_8_s%d.rds", SAMPLE)); ts <- fin(sprintf("sensitivity/rows/trips_at_24_8_and_37_8_carshort_s%d.rds", SAMPLE))
    if (have(tm, ts)) {
      M <- drives(tm); S <- drives(ts)
      J <- merge(M$x, S$x, by = "trip", suffixes = c("_m", "_s"))
      cat(sprintf("   drives (%s, %s): trips in the main %d, on the shortest route %d, in both %d; of them with a drive (not the same building) %d\n",
                  md5_8(tm), md5_8(ts), nrow(M$x), nrow(S$x), nrow(J), J[drive_min_m > 0, .N]))
      J <- J[drive_min_m > 0]; J[, pct := 100 * (1 - drive_min_s / drive_min_m)]; J[, g := TG(dest_type_m)]
      q <- quantile(J$pct, c(0.25, 0.5, 0.75), names = FALSE)
      cat(sprintf("   each trip's drive, %% shorter on the shortest route: median %.2f (quartiles %.2f and %.2f); mean %.2f; shorter %.1f%%, the same %.1f%%, longer %.1f%% of trips\n",
                  q[2], q[1], q[3], mean(J$pct), 100 * mean(J$pct > 1e-9), 100 * mean(abs(J$pct) <= 1e-9), 100 * mean(J$pct < -1e-9)))
      cat(sprintf("   the median drive: %.2f km in the main analysis, %.2f km on the shortest route (%.2f%% shorter); facility changed for %.1f%% of trips\n",
                  median(J$drive_min_m) * 24.8 / 60, median(J$drive_min_s) * 24.8 / 60, 100 * (1 - median(J$drive_min_s) / median(J$drive_min_m)), 100 * mean(J$clinic_m != J$clinic_s)))
      for (gg in c("nearest", "median", "farthest", "random")) { z <- J[g == gg]
        cat(sprintf("     %-8s trips %7d: median %% shorter %.2f; facility changed %.1f%%\n", gg, nrow(z), median(z$pct), 100 * mean(z$clinic_m != z$clinic_s))) }
      L <- merge(M$l, S$l, by = "trip", suffixes = c("_m", "_s"))
      for (cc in c("mm_leg1", "mo_leg1")) { a <- L[[paste0(cc, "_m")]]; b <- L[[paste0(cc, "_s")]]; ok <- !is.na(a) & !is.na(b) & a > 0
        cat(sprintf("   the drive to the first stop (%s, transit started by car), %% shorter: median %.2f over %d trips (median %.1f min main, %.1f min shortest)\n",
                    if (cc == "mm_leg1") "multimodal" else "metro-only", median(100 * (1 - b[ok] / a[ok])), sum(ok), median(a[ok]), median(b[ok]))) }
      rm(M, S, J, L); invisible(gc())
    }
  }
})

# ---- C. the bars
cat("\n(C) THE BARS (each setting on its own; Metro-only and Multimodal, every target, both sectors and initiations)\n")
sec("C", {
  fv <- fin(sprintf("sensitivity/tornado_values_s%d.csv", SAMPLE)); cat(sprintf("sample %d:\n", SAMPLE))
  if (have(fv)) {
    v <- fread(fv); stopifnot(nrow(v) == 384L)
    L <- rbind(v[, .(row, start, change = change_first, none = as.logical(none_first), main_none = is.na(main))],
               v[, .(row, start, change = change_second, none = as.logical(none_second), main_none = is.na(main))])[!is.na(change)]
    L[, bound := none != main_none]   # one side has no break-even (drawn at 5 km/h): the change is a bound
    s <- L[row != "All together", .(lo = min(change), hi = max(change), big = max(abs(change)), bounds = sum(bound & change != 0),
                                    car = sprintf("%+.2f to %+.2f", min(change[start == "car"]), max(change[start == "car"])),
                                    walk = sprintf("%+.2f to %+.2f", min(change[start == "walk"]), max(change[start == "walk"]))), by = row][order(-big)]
    cat(sprintf("   (%s) change from the main analysis, km/h, largest first; 'bounds' = changes reaching an end with no break-even\n", md5_8(fv)))
    for (i in seq_len(nrow(s))) cat(sprintf("     %-46s %+6.2f to %+6.2f  largest %5.2f  bounds %2d   car %s, walk %s\n", s$row[i], s$lo[i], s$hi[i], s$big[i], s$bounds[i], s$car[i], s$walk[i]))
    a <- L[row == "All together"]; cat(sprintf("     %-46s %+6.2f to %+6.2f  largest %5.2f  bounds %2d\n", "All together", min(a$change), max(a$change), max(abs(a$change)), sum(a$bound & a$change != 0)))
  }
})

# ---- D. all together
cat("\n(D) ALL TOGETHER (the lowest and highest break-even over the combinations)\n")
sec("D", {
  fe <- fin(sprintf("sensitivity/together/row_ends_s%d.csv", SAMPLE)); fm <- fin(sprintf("breakeven_speeds_s%d.csv", SAMPLE)); cat(sprintf("sample %d:\n", SAMPLE))
  if (have(fe, fm)) {
    e <- fread(fe); stopifnot(nrow(e) == 96L); e[, tg := TG(anchor)]; mn <- fread(fm); mn[, tg := TG(anchor)]
    x <- e[tg %in% c("median", "farthest", "random") & Mode %in% c("Metro-only", "Multimodal")]
    cat(sprintf("   (%s) median, farthest and random targets, both sectors, Metro-only and Multimodal (12 curves an initiation):\n", md5_8(fe)))
    for (ii in c("car", "walk")) { lo <- x[Init == ii & end == "low"]; hi <- x[Init == ii & end == "high"]; LO <- if (lo[kind == "break-even", .N]) min(lo[kind == "break-even", value]) else NA_real_; m0 <- mn[tg %in% c("median", "farthest", "random") & Mode %in% c("Metro-only", "Multimodal") & Init == ii]
      cat(sprintf("     %-4s lowest %s km/h (ends below 5 km/h: %d of 12); highest %s km/h (ends with no break-even: %d of 12); main analysis %s to %s\n", ii,
                  if (is.na(LO)) "below 5" else f2(LO), lo[kind != "break-even", .N], f2(max(hi[kind == "break-even", value])), hi[kind != "break-even", .N],
                  f2(min(m0$be, na.rm = TRUE)), f2(max(m0$be, na.rm = TRUE))))
      cat(sprintf("          high ends above 24.8 km/h (the evening rush-hour average) %d of 12, above 37.8 km/h (the all-day average) %d of 12; the highest: %s %s %s (%d combinations)\n",
                  hi[kind == "break-even" & value > 24.8, .N], hi[kind == "break-even" & value > 37.8, .N], hi$anchor[which.max(hi$value)], hi$Mode[which.max(hi$value)],
                  f2(max(hi$value)), hi$n_comb[which.max(hi$value)])) }
    nr <- e[tg == "nearest"]; cat(sprintf("   nearest target: ends with a break-even %d of %d (all modes and initiations)\n", nr[kind == "break-even", .N], nrow(nr)))
    bm <- e[Mode == "Best mode" & end == "high" & kind == "break-even"]
    cat(sprintf("   (for reference) Best mode's highest end: car %s, walk %s km/h\n", f2(max(bm[Init == "car", value])), f2(max(bm[Init == "walk", value]))))
  }
})
sink(); close(zz); cat("written", OUT, md5_8(OUT), "\n")
