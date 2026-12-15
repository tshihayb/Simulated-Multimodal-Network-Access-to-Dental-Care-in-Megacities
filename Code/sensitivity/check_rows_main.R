# check_rows_main.R: does 01_row_travel_times.R, run on the main routes with the main settings (--routes main), give the main analysis's
#   results (Code/10_travel_times.R)?
#   1. the measures (every target, mode, way and column) at the 33 speeds of the row run: identical (tolerance 0);
#   2. every break-even and the shares at 5 and 80 km/h: identical (the bracket comes from the 2.5 km/h grid in both runs);
#   3. the trips at 24.8 and 37.8 km/h with the drive: identical contents (when the row run's own file is in outputs/).
#   Not compared: the count of curves crossing 50% more than once (the main analysis counts on its 0.25 km/h grid, the row run on the
#   2.5 km/h grid).
# Inputs (outputs/ first, then the data record's checkpoints): travel_time_curves_s<n>.rds, breakeven_speeds_s<n>.csv and
#   trips_at_24_8_and_37_8_s<n>.rds (the main analysis); sensitivity/rows/travel_time_curves_main_s<n>.rds and
#   breakeven_speeds_main_s<n>.csv (the row run); sensitivity/rows/trips_at_24_8_and_37_8_main_s<n>.rds from outputs/ only (not deposited:
#   in the article's run it was the same file as the main analysis's, byte for byte).
# Usage, from the repository's top folder: Rscript Code/sensitivity/check_rows_main.R 1   (under a minute)
source("Code/paths.R"); source(file.path(ROOT, "Code", "lib", "sensitivity_checkpoints.R"))
suppressMessages(library(data.table))
SAMPLE <- as.integer(commandArgs(TRUE)[1]); stopifnot(!is.na(SAMPLE))
ea <- readRDS(ckpt(sprintf("travel_time_curves_s%d.rds", SAMPLE))); es <- readRDS(ckpt(sprintf("sensitivity/rows/travel_time_curves_main_s%d.rds", SAMPLE)))
ba <- fread(ckpt(sprintf("breakeven_speeds_s%d.csv", SAMPLE))); bs <- fread(ckpt(sprintf("sensitivity/rows/breakeven_speeds_main_s%d.csv", SAMPLE)))
fa <- ckpt(sprintf("trips_at_24_8_and_37_8_s%d.rds", SAMPLE)); fs <- file.path(OUTR, "sensitivity", "rows", sprintf("trips_at_24_8_and_37_8_main_s%d.rds", SAMPLE))
setDT(ea); setDT(es)
k <- c("anchor", "Mode", "Init", "speed")
V <- sort(unique(es$speed)); stopifnot(length(V) == 33L, all(V %in% ea$speed))
a <- ea[speed %in% V]; setorderv(a, k); s <- copy(es); setorderv(s, k)
same_ev <- isTRUE(all.equal(as.data.frame(a), as.data.frame(s), tolerance = 0, check.attributes = FALSE))
same_rows <- nrow(a) == nrow(s)
setorderv(ba, c("anchor", "Mode", "Init")); setorderv(bs, c("anchor", "Mode", "Init"))
stopifnot(identical(ba$anchor, bs$anchor), identical(ba$Mode, bs$Mode), identical(ba$Init, bs$Init))
same_be <- identical(ba$be, bs$be); same_p5 <- identical(ba$pct5, bs$pct5); same_p80 <- identical(ba$pct80, bs$pct80)
have_tr <- file.exists(fs)
same_tr_md5 <- have_tr && md5_8(fa) == md5_8(fs); same_tr <- !have_tr || same_tr_md5 || identical(readRDS(fa), readRDS(fs))
cat(sprintf("sample %d, the row run on the main routes (01_row_travel_times.R --routes main) against the main analysis:\n", SAMPLE))
cat(sprintf("  1. the measures at the 33 speeds of the row run: rows %s (%s); all columns identical: %s\n", format(nrow(s), big.mark = ","), if (same_rows) "the same count" else "COUNTS DIFFER", if (same_ev) "yes" else "NO"))
cat(sprintf("  2. break-evens: %d curves, %d with a break-even; identical: %s; shares at 5 km/h identical: %s; at 80 km/h: %s\n",
            nrow(bs), sum(!is.na(bs$be)), if (same_be) "yes" else "NO", if (same_p5) "yes" else "NO", if (same_p80) "yes" else "NO"))
cat(if (have_tr) sprintf("  3. the trips at 24.8 and 37.8 km/h: the same MD5: %s; identical contents: %s\n", if (same_tr_md5) "yes" else "no", if (same_tr) "yes" else "NO") else
      "  3. the trips at 24.8 and 37.8 km/h: not compared (the row run's file is not in outputs/)\n")
cat(sprintf("  (not compared) curves crossing 50%% more than once: the main analysis on the 0.25 km/h grid %d, the row run on the 2.5 km/h grid %d\n",
            sum(ba$crossings_50_fine_grid > 1, na.rm = TRUE), sum(bs$crossings_50_grid_2_5 > 1, na.rm = TRUE)))
ok <- same_rows && same_ev && same_be && same_p5 && same_p80 && same_tr
cat(if (ok) "ALL THE SAME.\n" else "DIFFERENCES FOUND.\n")
if (!ok) quit(status = 1)
