# 17_first_stop_three_ways.R: Supplementary Appendix Table 2, the rows for the random origins' nearest bus stop and nearest metro
#   station: how often the stop or station differs when chosen by straight line, by road and on foot.
#
# For each origin, the nearest bus stop and the nearest metro station:
#   - by straight line: the straight-line step's choice (the straight line from the origin's road join to the stop's drop-off point
#     or to the metro entrance);
#   - by road: the main analysis's first stop and metro entrance of its car-initiated trips (nearest by the drive there, among the
#     stops a trip can usefully start from);
#   - on foot: the main analysis's first stop and metro entrance of its walk-initiated trips (nearest on the walking network; the
#     origins with no walk on the network take Google Maps' walk, as in the main analysis).
#   A stop "differs" when the main analysis's stop is another stop and not at the same drive (by road) or walk (on foot) as the
#   straight-line one (a tie counts as the same, as for the facilities); a station differs when the main analysis's entrance belongs
#   to another station (another entrance of the same station counts as the same). "Road vs foot": the stop by car against the stop
#   on foot (the same stop, or another stop at the same walk, counts as the same), the station by car against the station on foot.
# Inputs (outputs/ or the data record's checkpoints/): routes_s<n>.rds, straight_line_targets_s<n>.rds, car_distances_s<n>.rds,
#   home_stop_walks_s<n>.rds (each origin's walk to every stop).
# Output (outputs/): first_stop_three_ways_s<n>.csv (two rows: the bus stop and the metro station).
# Run from the repository's top folder:  Rscript Code/17_first_stop_three_ways.R 1   (the uniform sample; under a minute, up to about 3 GB)
source("Code/paths.R")
suppressMessages(library(data.table)); options(warn = 1, width = 200, scipen = 100)
ARGS <- commandArgs(TRUE); SAMPLE <- as.integer(ARGS[1]); stopifnot(SAMPLE %in% c(1L, 3L))
P <- function(...) { cat(sprintf(...), "\n", sep = ""); flush.console() }
F_TR <- ckpt(sprintf("routes_s%d.rds", SAMPLE), if (SAMPLE == 1L) "566d0220")
F_TS <- ckpt(sprintf("straight_line_targets_s%d.rds", SAMPLE), if (SAMPLE == 1L) "7de604a5")
F_AP <- ckpt(sprintf("car_distances_s%d.rds", SAMPLE), if (SAMPLE == 1L) "62866097")
F_42 <- ckpt(sprintf("home_stop_walks_s%d.rds", SAMPLE), if (SAMPLE == 1L) "03a44e8d")
P("First stop and station by straight line, road and walk, sample %d", SAMPLE)
P("inputs: trips %s, straight-line targets %s, drives %s, walks to stops %s", md5_8(F_TR), md5_8(F_TS), md5_8(F_AP), md5_8(F_42))

STEP <- "drives"; AP <- readRDS(F_AP); H <- as.character(AP$homes$id); stopifnot(length(H) == 10000L)
SC <- as.character(AP$stops$code); VS <- AP$car_home_to_stop; stopifnot(identical(dim(VS), c(10000L, length(SC))))
EN <- as.data.table(AP$entrances); stn <- setNames(as.character(EN$station), as.character(EN$code)); rm(AP); invisible(gc())
STEP <- "walks"; N42 <- readRDS(F_42); stopifnot(identical(as.character(N42$homes$id), H), identical(as.character(N42$stops$code), SC))
WS <- N42$home_stop_dm; stopifnot(identical(dim(WS), c(10000L, length(SC))), identical(rownames(WS), H), identical(colnames(WS), SC)); rm(N42); invisible(gc())
STEP <- "straight-line picks"; TS <- readRDS(F_TS); stopifnot(identical(as.character(TS$homes), H))
TG <- as.data.table(TS$targets)[, `:=`(id = as.character(id), target = as.character(target))]; rm(TS)
# the straight-line targets name the stop with its drop-off point ("41009, drop-off point 2") and the station with its entrance
# ("Ishbiliyah, entrance Ishbiliyah 423"): the stop and the station are the parts before the comma
sl_stop <- sub(", drop-off point .*$", "", TG[dest_type == "nearest_bus"][match(H, id)]$target)
sl_stn <- sub(", entrance .*$", "", TG[dest_type == "nearest_metro"][match(H, id)]$target)
stopifnot(!anyNA(sl_stop), !anyNA(sl_stn), all(sl_stop %in% SC), all(sl_stn %in% EN$station))
ent_station <- function(e) { s <- stn[e]; s2 <- stn[paste0("OSM ", e)]; ifelse(is.na(s), s2, s) }
STEP <- "main-analysis picks"; TR <- as.data.table(readRDS(F_TR)$trips)[k == 0L & dest_type == "nearest_priv", .(home, how, sb, se, first_on_foot_from)]   # the first stop is the same for every destination
stopifnot(nrow(TR) == 20000L)
car <- TR[how == "by car"][match(H, home)]; foot <- TR[how == "on foot"][match(H, home)]
stopifnot(!anyNA(car$sb), !anyNA(car$se), !anyNA(foot$sb), !anyNA(foot$se), all(car$sb %in% SC), all(foot$sb %in% SC))
car_stn <- ent_station(car$se); foot_stn <- ent_station(foot$se); stopifnot(!anyNA(car_stn), !anyNA(foot_stn))

STEP <- "counts"; i <- seq_along(H); ks <- match(sl_stop, SC)
kc <- match(car$sb, SC); kf <- match(foot$sb, SC)
d_stop_road <- kc != ks & VS[cbind(i, kc)] != VS[cbind(i, ks)]
wf <- WS[cbind(i, kf)]; wsl <- WS[cbind(i, ks)]
d_stop_foot <- kf != ks & (is.na(wf) | is.na(wsl) | wf != wsl)
d_stn_road <- car_stn != sl_stn; d_stn_foot <- foot_stn != sl_stn
# by road against on foot: the stop by car against the stop on foot (the same stop, or another stop at the same walk, counts as the
# same), the station by car against the station on foot
wc <- WS[cbind(i, kc)]; d_stop_rf <- kc != kf & (is.na(wc) | is.na(wf) | wc != wf); d_stn_rf <- car_stn != foot_stn
tie_road <- sum(kc != ks & !d_stop_road); tie_foot <- sum(kf != ks & !d_stop_foot)
not_min <- sum(VS[cbind(i, kc)] > apply(VS, 1, min, na.rm = TRUE))
not_min_foot <- sum(wf > suppressWarnings(apply(WS, 1, min, na.rm = TRUE)), na.rm = TRUE); n_google <- sum(foot$first_on_foot_from == "Google", na.rm = TRUE)
TB <- data.table(target = c("nearest bus stop", "nearest metro station"), n = length(H),
                 road_differs = c(sum(d_stop_road), sum(d_stn_road)), road_pct = 100 * c(mean(d_stop_road), mean(d_stn_road)),
                 foot_differs = c(sum(d_stop_foot), sum(d_stn_foot)), foot_pct = 100 * c(mean(d_stop_foot), mean(d_stn_foot)),
                 road_foot_differs = c(sum(d_stop_rf), sum(d_stn_rf)), road_foot_pct = 100 * c(mean(d_stop_rf), mean(d_stn_rf)))
P("\nfor information: another stop at the same drive as the straight-line one (counted the same) %d; at the same walk %d; origins whose stop by car is not the nearest of all stops by the drive (it cannot usefully start a trip) %d; whose stop on foot is not the nearest of all stops by the walk %d; walk-initiated trips whose first walk is Google Maps' (no walk on the network) %d",
  tie_road, tie_foot, not_min, not_min_foot, n_google)
P("\nHOW OFTEN THE CHOICE DIFFERS FROM THE STRAIGHT-LINE ONE (sample %d, %s origins):", SAMPLE, format(length(H), big.mark = ","))
for (r in seq_len(nrow(TB))) with(TB[r], P("  %-22s by road %5.1f%% (%s) | on foot %5.1f%% (%s) | road vs foot %5.1f%% (%s)", target, road_pct, format(road_differs, big.mark = ","), foot_pct,
  format(foot_differs, big.mark = ","), road_foot_pct, format(road_foot_differs, big.mark = ",")))
FO <- outp(sprintf("first_stop_three_ways_s%d.csv", SAMPLE)); fwrite(TB, FO)
P("\nwritten: %s", FO)
