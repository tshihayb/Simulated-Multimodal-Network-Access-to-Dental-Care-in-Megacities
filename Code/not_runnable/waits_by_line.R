# waits_by_line.R: each transit line's average wait over the week, as used by the main analysis (Data/waits_by_line.csv).
# This script cannot be run from the shared files: its input, the departure times shown by Google Maps for every metro line,
#   rapid-bus route direction and bus route direction, is Google's content and is not shared. Its output, the computed waits,
#   is shared as Data/waits_by_line.csv; this script shows how it was made.
# It needs: a folder (first argument) holding metro_brt_gaps_long.csv and bus_gaps_long.csv, one row per line (the metro by line and
#   direction, the rapid bus and the bus by route direction), day and hour (5 am to 11 pm, all seven days), with the columns mode,
#   line, direction, day, hour (hh:mm), gaps (the minutes between that hour's departures, separated by spaces), first_wait (minutes
#   from the hour's start to its first departure) and seen ('not seen' when the line was not listed); and the data record's
#   networks/transit/transit_graph.rds (the network's rides of each line, for the keys and the rides column).
# The wait in an hour is that of a rider arriving at a random moment, sum(g^2) / (2 sum(g)) over the gaps listed from that hour; an
#   hour whose first departure is 60 min or more away has no service and is left out, as are hours not seen and hours with a single
#   departure (no gap). A line's wait is the mean over every hour with service (wait_week), beside the mean gap (gap_week), the number
#   of hours with service (hours), of days with service (days) and of the line's rides in the network (rides). A route direction
#   with no timetable takes the other direction's; a route with none at all (route 984) takes the mean of the bus route directions
#   with their own timetable.
# Keys: the metro by line (Line1 to Line6, both directions together), the rapid bus and the bus by route direction (route_direction).
# Writes outputs/waits_by_line.csv (the same as Data/waits_by_line.csv) and its printout beside it.
# Usage, from the repository's top folder: Rscript Code/not_runnable/waits_by_line.R <timetables folder>   (seconds)

suppressMessages({ library(data.table); library(igraph) }); options(warn = 1, width = 200)
source(file.path(Sys.getenv("CDOE_ROOT", "."), "Code", "paths.R"))
A <- commandArgs(TRUE); if (length(A) < 1L || !dir.exists(A[1])) stop("give the folder of the timetables as the first argument", call. = FALSE)
F1 <- need(file.path(A[1], "metro_brt_gaps_long.csv")); F2 <- need(file.path(A[1], "bus_gaps_long.csv"))
FG <- need(drec("networks", "transit", "transit_graph.rds"), "1a36510c")
OUT <- character(0); P <- function(...) { s <- sprintf(...); cat(s, "\n", sep = ""); OUT <<- c(OUT, s) }

# ---- the wait and the mean gap in each hour with service
L <- rbind(fread(F1, colClasses = "character"), fread(F2, colClasses = "character"))
L[, fw := suppressWarnings(as.numeric(first_wait))]
L[, svc := seen != "not seen" & !is.na(fw) & fw < 60]
L[, wh := vapply(strsplit(gaps, " ", fixed = TRUE), function(x) { g <- as.numeric(x[x != ""]); if (length(g)) sum(g^2) / (2 * sum(g)) else NA_real_ }, 0)]
L[, gh := vapply(strsplit(gaps, " ", fixed = TRUE), function(x) { g <- as.numeric(x[x != ""]); if (length(g)) mean(g) else NA_real_ }, 0)]
L[, key := fifelse(mode == "metro", paste0("Line", line), fifelse(direction %in% c("-", ""), line, paste0(line, "_", direction)))]
P("hours read: %d; with service %d; with service but a single departure (no gap), left out %d; not seen %d; no service %d",
  nrow(L), L[, sum(svc)], L[svc & is.na(wh), .N], L[seen == "not seen", .N], L[!svc & seen != "not seen", .N])
W <- L[svc & !is.na(wh), .(hours = .N, days = uniqueN(day), wait_week = mean(wh), gap_week = mean(gh)), by = .(mode, key)]

# ---- the network's lines and their rides
g <- readRDS(FG)$g
E1 <- as.data.table(list(et = E(g)$edge_type, rt = E(g)$route_type, rk = E(g)$unique_route_key))[et %in% c("bus_route", "metro_line"), .(rides = .N), by = .(et, rt, rk)]
E1[, mode := fifelse(et == "metro_line", "metro", fifelse(rt == "Rapid Transit", "brt", "bus"))]
P("network: %d lines with rides (metro %d, rapid bus %d, bus %d)", nrow(E1), E1[mode == "metro", .N], E1[mode == "brt", .N], E1[mode == "bus", .N])

# ---- each network line's wait: its own timetable, else the other direction's, else the mean of the bus route directions with their own
R <- W[E1, on = .(mode, key = rk)]
R[, other := fifelse(grepl("_[12]$", key), paste0(sub("_[12]$", "", key), "_", fifelse(endsWith(key, "_1"), "2", "1")), NA_character_)]
R[, source := fifelse(!is.na(wait_week), "own timetable", NA_character_)]
R[is.na(wait_week) & !is.na(other), c("wait_week", "gap_week") := W[.SD, on = .(mode, key = other), .(x.wait_week, x.gap_week)]]
R[is.na(source) & !is.na(wait_week), source := "other direction's timetable"]
R[, `:=`(wait_week = round(wait_week, 3), gap_week = round(gap_week, 2))]
own <- R[mode == "bus" & source == "own timetable", wait_week]
R[is.na(wait_week), `:=`(wait_week = round(mean(own), 3), source = "no timetable: the mean of the bus routes with their own timetable")]
P("bus route directions with their own timetable: %d (mean wait %.3f min); lines without a timetable: %s", length(own), round(mean(own), 3),
  paste(R[source != "own timetable", sprintf("%s (%s)", key, source)], collapse = "; "))
P("timetable lines not in the network: %s", if (length(setdiff(W$key, E1$rk))) paste(setdiff(W$key, E1$rk), collapse = " ") else "none")
P("the week's average wait by mode (minutes): %s", paste(R[, sprintf("%s %.2f (%d lines)", mode, mean(wait_week), .N), by = mode]$V1, collapse = "; "))

FO <- outp("waits_by_line.csv")
fwrite(R[, .(mode, key, rides, hours, days, wait_week, gap_week, source)][order(mode, key)], FO)
P("written %s (MD5 %s)", basename(FO), md5_8(FO)); writeLines(OUT, outp("waits_by_line_printout.txt"))
