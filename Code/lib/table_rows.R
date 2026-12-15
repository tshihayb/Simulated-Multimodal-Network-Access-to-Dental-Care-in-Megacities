# table_rows.R: the rows of Table 1 and how each of its columns is computed (sourced by Code/09_tables.R, after Code/paths.R).
#   AN: the eight columns, the target clinics (the nearest, median and farthest by the drive, and the random draws, private and public);
#   ROWS: the 41 rows, each with its kind, the trips it is computed on and its value; ids: the rows' names (R3 to R47);
#   LABELS: each row's label as printed in the table;
#   column(): one column of the table; add_switches(): the mode switches by direction from their total and the option's end modes
#   (used as a check of the switches counted from the routes ridden).
# The random targets are summarised per home, each home with equal weight: availability counts the homes with at least one eligible
#   draw; a proportion is the mean over homes of each home's share (n = homes x that share, the route-type rows and the best-mode rows
#   rounded by largest remainder); a mean (SD) is the mean and SD over homes of each home's mean over its eligible draws.

AN <- c("nearest_priv", "nearest_pub", "median_priv", "median_pub", "farthest_priv", "farthest_pub", "random_priv", "random_pub")

# THE 41 ROWS.
# kind: msd = mean (SD); prop = n (%); ratio = mean (SD) of a ratio, untrimmed; avail/miss/same/nr = the availability rows
# base: all trips, or only trips with a metro-only (mo) / multimodal (mm) route / a best mode
R <- function(id, kind, base = NA, f = NULL, lr = NA) list(id = id, kind = kind, base = base, f = f, lr = lr)
ROWS <- list(
  R("R3", "msd", "all", function(d) d$road_dist_m / 1000),
  R("R5", "avail", "mo"), R("R6", "miss", "mo"), R("R7", "same", "mo"), R("R8", "nr", "mo"),
  R("R9", "msd", "mo", function(d) d$metro_only_total_m / 1000),
  R("R10", "msd", "mo", function(d) 100 * d$metro_L1_m / d$metro_only_total_m),
  R("R11", "msd", "mo", function(d) 100 * d$metro_L2_m / d$metro_only_total_m),
  R("R12", "msd", "mo", function(d) 100 * d$metro_L3_m / d$metro_only_total_m),
  R("R13", "prop", "mo", function(d) d$metro_only_total_m < d$road_dist_m),
  R("R14", "msd", "mo", function(d) d$metro_transfers), R("R15", "msd", "mo", function(d) d$metro_lines),
  R("R16", "msd", "mo", function(d) d$metro_dwell), R("R17", "prop", "mo", function(d) d$metro_closer == TRUE),
  R("R18", "ratio", "mo", function(d) d$metro_only_total_m / d$road_dist_m),
  R("R20", "avail", "mm"), R("R21", "miss", "mm"), R("R22", "same", "mm"), R("R23", "nr", "mm"),
  R("R24", "msd", "mm", function(d) d$multi_total_m / 1000),
  R("R25", "msd", "mm", function(d) 100 * d$multi_L1_m / d$multi_total_m),
  R("R26", "msd", "mm", function(d) 100 * d$multi_L2_m / d$multi_total_m),
  R("R27", "msd", "mm", function(d) 100 * d$multi_L3_m / d$multi_total_m),
  R("R28", "prop", "mm", function(d) d$multi_total_m < d$road_dist_m), R("R29", "prop", "mm", function(d) d$mm_closer == TRUE),
  R("R30", "ratio", "mm", function(d) d$multi_total_m / d$road_dist_m),
  R("R32", "prop", "mm", function(d) d$multi_path_type == "Bus-Bus", "combo"), R("R33", "prop", "mm", function(d) d$multi_path_type == "Bus-Metro", "combo"),
  R("R34", "prop", "mm", function(d) d$multi_path_type == "Metro-Bus", "combo"), R("R35", "prop", "mm", function(d) d$multi_path_type == "Metro-Metro", "combo"),
  R("R36", "msd", "mm", function(d) d$mm_bus_tr), R("R37", "msd", "mm", function(d) d$mm_metro_tr),
  R("R38", "msd", "mm", function(d) d$sw_b2m), R("R39", "msd", "mm", function(d) d$sw_m2b),
  R("R40", "msd", "mm", function(d) d$mm_mode_sw), R("R41", "msd", "mm", function(d) d$mm_bus_tr + d$mm_metro_tr + d$mm_mode_sw),
  R("R42", "msd", "mm", function(d) d$mm_bus_rt), R("R43", "msd", "mm", function(d) d$mm_metro_ln), R("R44", "msd", "mm", function(d) d$mm_tot_stops),
  R("R46", "prop", "best", function(d) d$best_mode == "Metro-only", "best"), R("R47", "prop", "best", function(d) d$best_mode == "Multimodal", "best"))

# The mode switches by direction: along a route they alternate bus to metro and metro to bus, so b2m - m2b = (the route ends at
# the metro) - (it starts at the metro); with k = all switches:
add_switches <- function(x) { st <- sub("-.*$", "", x$multi_path_type); en <- sub("^.*-", "", x$multi_path_type)
  x$sw_b2m <- (x$mm_mode_sw + (en == "Metro") - (st == "Metro")) / 2; x$sw_m2b <- x$mm_mode_sw - x$sw_b2m; x }
fmt_msd <- function(m, s) paste0(formatC(m, format = "f", digits = 1, big.mark = ","), " (", formatC(s, format = "f", digits = 1, big.mark = ","), ")")
fmt_np  <- function(k, p) paste0(formatC(round(k), format = "d", big.mark = ","), " (", sprintf("%.1f%%", p), ")")
lr_round <- function(x) { f <- floor(x); k <- round(sum(x)) - sum(f); if (k > 0) { o <- order(x - f, decreasing = TRUE)[seq_len(k)]; f[o] <- f[o] + 1 }; f }

# One column: d, the trips of one target (a); the random targets per home (above).
column <- function(d, a) {
  rnd <- grepl("^random", a); n <- nrow(d)
  ok <- list(mo = !is.na(d$metro_only_total_m), mm = !is.na(d$multi_total_m))
  sa <- list(mo = d$metro_same_stn %in% TRUE, mm = d$mm_same_acc %in% TRUE)
  if (rnd) { g <- match(d$rp_id, unique(d$rp_id)); G <- max(g) }
  out <- character(length(ROWS)); raw <- rep(NA_real_, length(ROWS))
  for (j in seq_along(ROWS)) { r <- ROWS[[j]]
    if (r$kind %in% c("avail", "miss", "same", "nr")) {
      o <- ok[[r$base]]; s <- sa[[r$base]]; N <- n
      if (rnd) { o <- rowsum(as.numeric(o), g)[, 1] > 0; s <- !o & rowsum(as.numeric(s), g)[, 1] > 0; N <- G }   # counts of homes
      v <- switch(r$kind, avail = o, miss = !o, same = s, nr = !o & !s)
      out[j] <- fmt_np(sum(v), 100 * sum(v) / N); next }
    base <- switch(r$base, all = rep(TRUE, n), mo = ok$mo, mm = ok$mm, best = !is.na(d$best_mode))
    v <- as.numeric(r$f(d)); v[!base] <- NA
    if (r$kind == "ratio") v[!(is.finite(v) & d$road_dist_m > 0)] <- NA   # a ratio: every trip with a road distance, untrimmed
    if (!rnd) {
      if (r$kind == "prop") { k <- sum(v, na.rm = TRUE); N <- sum(!is.na(v)); out[j] <- fmt_np(k, 100 * k / N); raw[j] <- k }
      else out[j] <- fmt_msd(mean(v, na.rm = TRUE), sd(v, na.rm = TRUE))
    } else {
      k <- !is.na(v); gg <- match(g[k], unique(g[k])); po <- rowsum(v[k], gg)[, 1] / tabulate(gg)   # each home's mean over its eligible draws
      if (r$kind == "prop") { raw[j] <- length(po) * mean(po); out[j] <- fmt_np(raw[j], 100 * mean(po)) }
      else out[j] <- fmt_msd(mean(po), sd(po))
    }
  }
  if (rnd) for (grp in c("combo", "best")) { jj <- which(vapply(ROWS, function(r) identical(r$lr, grp), TRUE))   # largest remainder
    cnt <- lr_round(raw[jj]); pct <- sub("^.*\\(", "(", out[jj]); out[jj] <- paste(formatC(cnt, format = "d", big.mark = ","), pct) }
  out
}
ids <- vapply(ROWS, `[[`, "", "id")

# the rows' labels, as printed
LABELS <- c(R3 = "RP→Facility actual road distance in km mean (SD)",
            R5 = "Metro-only: Available (non-missing total chain) n (%)", R6 = "Metro-only: Missing total chain n (%)", R7 = "Metro-only: Station nearest RP = station nearest facility n (%)",
            R8 = "Metro-only: Non-reachable n (%)", R9 = "Metro-only: Total chain in km mean (SD)", R10 = "Metro-only: Share RP→Metro mean % (SD)",
            R11 = "Metro-only: Share Metro→Metro mean % (SD)", R12 = "Metro-only: Share Metro→Facility mean % (SD)", R13 = "Metro-only: Total chain shorter than RP→Facility n (%)",
            R14 = "Metro-only: Number of station transfers mean (SD)", R15 = "Metro-only: Number of distinct metro lines mean (SD)", R16 = "Metro-only: Number of intermediate metro stations mean (SD)",
            R17 = "Metro-only: Station nearest RP closer to RP than facility n (%)", R18 = "Metro-only: Ratio of total chain to actual road distance RP→Facility mean (SD)",
            R20 = "Multimodal: Available (non-missing total chain) n (%)", R21 = "Multimodal: Missing total chain n (%)", R22 = "Multimodal: Access node nearest RP = access node nearest facility n (%)",
            R23 = "Multimodal: Non-reachable n (%)", R24 = "Multimodal: Total best path using both networks in km mean (SD)", R25 = "Multimodal: Share RP→Access mean % (SD)",
            R26 = "Multimodal: Share Access→Access mean % (SD)", R27 = "Multimodal: Share Access→Facility mean % (SD)", R28 = "Multimodal: Total chain shorter than RP→Facility n (%)",
            R29 = "Multimodal: Access node nearest RP closer to RP than facility n (%)", R30 = "Multimodal: Ratio of total best path to actual road distance RP→Facility mean (SD)",
            R32 = "Best mode combination: Bus start and Bus end n (%)", R33 = "Best mode combination: Bus start and Metro end n (%)", R34 = "Best mode combination: Metro start and Bus end n (%)",
            R35 = "Best mode combination: Metro start and Metro end n (%)", R36 = "Number of bus route changes mean (SD)", R37 = "Number of metro line changes mean (SD)",
            R38 = "Number of mode switches from Bus→Metro mean (SD)", R39 = "Number of mode switches from Metro→Bus mean (SD)", R40 = "Number of total mode switches mean (SD)",
            R41 = "Number of total route and line changes and mode switches mean (SD)", R42 = "Number of distinct bus routes used mean (SD)", R43 = "Number of distinct metro lines used mean (SD)",
            R44 = "Number of intermediate stations and stops mean (SD)", R46 = "Best mode: Metro-only n (%)", R47 = "Best mode: Multimodal (metro and/or bus) n (%)")
