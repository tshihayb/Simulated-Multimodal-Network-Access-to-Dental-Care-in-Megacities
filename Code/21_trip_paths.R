# 21_trip_paths.R: does every trip that is not undefined have a transit path? (the Methods' "every other trip had a connecting
#   transit path").
#
# A trip is undefined when no transit ride separates the origin from the facility: the two lie in the same building (no transit ride
# at all), share both the nearest bus stop and the nearest metro station (no multimodal ride) or share the nearest metro station (no
# metro-only ride). This script counts, in the route search's output, the trips by how they start and by status, and checks that
#   - every multimodal trip that has candidate rides has at least one with a route (a start and end pair with no route at any speed
#     keeps one empty candidate, with no arrival time);
#   - the trips without candidate rides are the undefined ones;
#   - every metro-only candidate has a route, and the trips without a metro-only candidate share the station or the building.
# Input (outputs/ or the data record's checkpoints/): routes_s<n>.rds, the route search's output.
# Output: printed counts only.
# Run from the repository's top folder:  Rscript Code/21_trip_paths.R 1   (the uniform sample; under a minute)
source("Code/paths.R")
suppressMessages(library(data.table))
SAMPLE <- as.integer(commandArgs(TRUE)[1]); stopifnot(SAMPLE %in% c(1L, 3L))
f <- ckpt(sprintf("routes_s%d.rds", SAMPLE), if (SAMPLE == 1L) "566d0220")
cat("Trips with and without a transit path, sample", SAMPLE, "; route search output MD5 (first 8):", md5_8(f), "\n")
x <- readRDS(f)
tr <- x$trips; op <- x$options; mo <- x$metro_only
cat("trips by start and status:\n"); print(tr[, .N, by = .(how, status)][order(how, status)])
# multimodal: a trip has a path when at least one of its options has a route
# a start and end pair with no route at any speed keeps one empty candidate, with no arrival time (A = NA)
rt <- x$routes[, .(has_route = any(!is.na(A))), by = .(skey, ekey)]
cat("start and end pairs:", nrow(rt), "; with no route at any speed:", rt[has_route == FALSE, .N], "\n")
op <- merge(op, rt, by = c("skey", "ekey"), all.x = TRUE)
stopifnot(!anyNA(op$has_route))
ok <- op[, .(n_opt = .N, n_opt_route = sum(has_route)), by = tk]
t2 <- merge(tr[, .(tk, how, status, same_stn, same_stop, same_bldg)], ok, by = "tk", all.x = TRUE)
cat("\nmultimodal: trips with options, by whether any option has a route:\n")
print(t2[!is.na(n_opt), .(trips = .N, with_route = sum(n_opt_route > 0), without_route = sum(n_opt_route == 0)), by = how])
cat("trips with no option rows, by status:\n"); print(t2[is.na(n_opt), .N, by = .(how, status, same_bldg, same_stn, same_stop)])
cat("\noption rows with no route:", op[has_route == FALSE, .N], "on", op[has_route == FALSE, uniqueN(paste(skey, ekey))], "start and end pairs; by start:\n")
print(op[has_route == FALSE, .(rows = .N, trips = uniqueN(tk)), by = how])
cat("their types:\n"); print(op[has_route == FALSE, .N, by = type])
# metro-only: every metro-only row has a route; trips without a metro-only row all share the station (or the building)
rm2 <- unique(x$routes_metro[, .(skey, ekey)])[, has := TRUE]
m2 <- merge(mo, rm2, by = c("skey", "ekey"), all.x = TRUE)
cat("\nmetro-only rows:", nrow(m2), "; without a route:", m2[is.na(has), .N], "\n")
nomo <- tr[!(tk %in% mo$tk)]
cat("trips with no metro-only row, by why:\n"); print(nomo[, .N, by = .(how, same_bldg, same_stn)])
