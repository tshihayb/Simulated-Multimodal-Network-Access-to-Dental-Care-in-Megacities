# waits_sensitivity_rows.R: the waits of the sensitivity rows' route searches (Supplementary Appendix Figure 21): the waits row (each
#   line's best or worst hour, leaving out each day's first and last hour of service), the crowding row (three missed departures on the
#   metro and the rapid bus at the weekday 4 pm to 7 pm mean gap) and the all-together row's two ends (the best hour; the worst hour plus
#   three missed departures on the metro and the rapid bus).
# NOT RUNNABLE FROM THIS REPOSITORY: it reads the departure times of every line by day and hour, read from Google Maps' transit timetables
#   (the operator's schedule as Google Maps publishes it, one week), which are Google's content and are not shared. Its output, our own
#   computed waits, is shared as Data/waits_sensitivity_rows.csv; this script shows how it was made.
# It needs: a folder (first argument) holding metro_brt_gaps_long.csv and bus_gaps_long.csv, one row per line (the metro by line and
#   direction, the rapid bus and the bus by route direction), day and hour, with the columns mode, line, direction, day, hour (hh:mm),
#   gaps (the minutes between that hour's departures, separated by spaces), first_wait (minutes from the hour's start to its first
#   departure) and seen ('not seen' when the line was not listed); and Data/waits_by_line.csv (the main analysis's waits, for its keys and
#   a check).
# Keyed exactly as Data/waits_by_line.csv (mode, key; 118 keys; the metro by line, both directions together; rapid bus and bus by route
#   direction), from the same timetables, service filter and wait formula: a rider arriving at a random moment waits sum(g^2) / (2 sum(g))
#   over the gaps listed from that hour; an hour whose first departure is 60 min or more away has no service and is left out, as are hours
#   not seen.
#   wait_week          the week's mean over every hour with service (checked against the main file to its 3 decimals)
#   wait_best/_worst   the least and the most of a key's hourly waits (one day, one hour), leaving out each day's first and last hour with service
#                      of that key; best_at and worst_at give the day and hour
#   rush_gap           metro and rapid bus: the mean gap of the weekday (Sun to Thu) hours 16:00 to 18:59
#   wait_missed3       metro and rapid bus: wait_week + 3 x rush_gap (the crowding row); bus: wait_week
#   wait_worst_missed3 metro and rapid bus: wait_worst + 3 x rush_gap (the all-together row's car end); bus: wait_worst
# Route 984 has no timetable: as in the main file, every column is the mean over the bus routes with their own timetable.
# Writes outputs/sensitivity/waits_sensitivity_rows.csv (the same as Data/waits_sensitivity_rows.csv) and its printout beside it.
# Usage, from the repository's top folder: Rscript Code/sensitivity/not_runnable/waits_sensitivity_rows.R <timetables folder>   (seconds)
source("Code/paths.R")
suppressMessages(library(data.table)); options(warn = 1, width = 200)
TD <- commandArgs(TRUE)[1]; stopifnot(!is.na(TD), dir.exists(TD))
md5 <- md5_8
F1 <- file.path(TD, "metro_brt_gaps_long.csv"); F2 <- file.path(TD, "bus_gaps_long.csv"); FN <- need(dat("waits_by_line.csv"), "7c102b09")
OUTC <- outp("sensitivity", "waits_sensitivity_rows.csv")
sink(outp("sensitivity", "waits_sensitivity_rows_printout.txt"), split = TRUE)
cat(sprintf("%s (MD5 %s), %s (MD5 %s); the main waits file %s (MD5 %s)\n\n", basename(F1), md5(F1), basename(F2), md5(F2), basename(FN), md5(FN)))
L <- rbind(fread(F1, colClasses = "character"), fread(F2, colClasses = "character"))
L[, fw := suppressWarnings(as.numeric(first_wait))]
L[, svc := seen != "not seen" & !is.na(fw) & fw < 60]
L[, wh := vapply(strsplit(gaps, " ", fixed = TRUE), function(x) { g <- as.numeric(x[x != ""]); if (length(g)) sum(g^2) / (2 * sum(g)) else NA_real_ }, 0)]
L[, gh := vapply(strsplit(gaps, " ", fixed = TRUE), function(x) { g <- as.numeric(x[x != ""]); if (length(g)) mean(g) else NA_real_ }, 0)]
L[, key := fifelse(mode == "metro", paste0("Line", line), fifelse(direction %in% c("-", ""), line, paste0(line, "_", direction)))]
L <- L[svc & !is.na(wh)]
L[, hr := as.integer(sub(":.*$", "", hour))]
# a key's wait at each hour of the week: the mean over its rows of that day and hour (the metro's two directions together, as the week's mean)
H <- L[, .(wh = mean(wh), n = .N), by = .(mode, key, day, hr)]
H[, edge := hr == min(hr) | hr == max(hr), by = .(mode, key, day)]
wk <- c("Sun", "Mon", "Tue", "Wed", "Thu")
W <- L[, .(wait_week = mean(wh), rush_gap = if (any(day %in% wk & hr %in% 16:18)) mean(gh[day %in% wk & hr %in% 16:18]) else NA_real_), by = .(mode, key)]
B <- H[edge == FALSE, { i <- which.min(wh); j <- which.max(wh); .(wait_best = wh[i], best_at = paste(day[i], sprintf("%02d:00", hr[i])), wait_worst = wh[j], worst_at = paste(day[j], sprintf("%02d:00", hr[j]))) }, by = .(mode, key)]
X <- merge(W, B, by = c("mode", "key"), all.x = TRUE)
X[, wait_missed3 := fifelse(mode %in% c("metro", "brt"), wait_week + 3 * rush_gap, wait_week)]
X[, wait_worst_missed3 := fifelse(mode %in% c("metro", "brt"), wait_worst + 3 * rush_gap, wait_worst)]
N <- fread(FN, colClasses = list(character = c("mode", "key")))
own <- N[source == "own timetable"]; stopifnot(nrow(N) == 118L, nrow(own) == 117L, !anyDuplicated(N[, .(mode, key)]))
O <- merge(N[, .(mode, key, source, wait_week_main = wait_week)], X, by = c("mode", "key"), all.x = TRUE, sort = FALSE)
cat(sprintf("keys in the main file %d (own timetable %d); found here %d; metro and rapid bus without a weekday 16:00-18:59 hour %d\n",
            nrow(N), nrow(own), O[!is.na(wait_week), .N], O[mode %in% c("metro", "brt") & is.na(rush_gap), .N]))
stopifnot(O[source == "own timetable", !anyNA(wait_week) & !anyNA(wait_best) & !anyNA(wait_worst)], O[mode %in% c("metro", "brt"), !anyNA(rush_gap)])
dmax <- O[source == "own timetable", max(abs(round(wait_week, 3) - wait_week_main))]
cat(sprintf("CHECK: the week's wait here against the main file, own-timetable keys: largest difference %.4f min (expect 0 at the file's 3 decimals)\n", dmax)); stopifnot(dmax < 1e-9)
# route 984 (no timetable): the mean of the bus routes with their own timetable, as the main file
k984 <- O[source != "own timetable", which = TRUE]; stopifnot(length(k984) == 1L, O$mode[k984] == "bus")
busown <- O[mode == "bus" & source == "own timetable"]
for (cc in c("wait_week", "wait_best", "wait_worst", "wait_missed3", "wait_worst_missed3")) set(O, k984, cc, mean(busown[[cc]]))
O[k984, `:=`(best_at = "mean of the bus routes", worst_at = "mean of the bus routes")]
cat(sprintf("CHECK: route %s's week wait, the mean of the %d bus routes with their own timetable, %.3f against the main file's %.3f\n",
            O$key[k984], nrow(busown), O$wait_week[k984], O$wait_week_main[k984])); stopifnot(abs(round(O$wait_week[k984], 3) - O$wait_week_main[k984]) < 1e-9)
stopifnot(O[, all(wait_best <= wait_week + 1e-9 & wait_worst >= wait_best & wait_missed3 >= wait_week - 1e-9 & wait_worst_missed3 >= wait_worst - 1e-9)])
r3 <- function(z) round(z, 3)
F <- O[, .(mode, key, source, wait_week = r3(wait_week), wait_best = r3(wait_best), best_at, wait_worst = r3(wait_worst), worst_at,
           rush_gap = r3(rush_gap), wait_missed3 = r3(wait_missed3), wait_worst_missed3 = r3(wait_worst_missed3))]
fwrite(F, OUTC)
cat(sprintf("\nwritten %s: %d keys, MD5 %s\n\nmeans by mode (minutes):\n", basename(OUTC), nrow(F), md5(OUTC)))
print(F[, .(keys = .N, wait_week = r3(mean(wait_week)), wait_best = r3(mean(wait_best)), wait_worst = r3(mean(wait_worst)), rush_gap = r3(mean(rush_gap)),
            wait_missed3 = r3(mean(wait_missed3)), wait_worst_missed3 = r3(mean(wait_worst_missed3))), by = mode])
cat("\nthe metro lines and rapid-bus routes in full:\n"); print(F[mode %in% c("metro", "brt"), !"source"])
cat("\nwhere the worst hour falls (all keys with a timetable): by day\n"); print(F[source == "own timetable", .N, by = .(day = sub(" .*$", "", worst_at))][order(-N)])
sink()
