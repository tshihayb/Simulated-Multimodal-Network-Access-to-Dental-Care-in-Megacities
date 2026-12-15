# 18_facility_stops_three_ways.R: Supplementary Appendix Table 2, the rows for the dental facilities: how often a facility's nearest
#   bus stop and nearest metro station differ when chosen by straight line, by road and on foot (and the Methods' "a straight line
#   would have chosen another bus stop for 56-59% of facilities and another metro station for 26-27%").
#
# Each facility's choices:
#   - by road: the stop or metro entrance nearest by the drive from the facility (the shortest drive to any of the 2,624 stops, a stop
#     with two drop-off points counting the nearer one, or to any of the 266 metro entrances with a drop-off point); and, for the
#     record, nearest by the drive back to the facility. A station's distance is that of its entrance nearest by car;
#   - on foot: the main analysis's own walk at the facility end (the last bus stop and metro entrance of every trip, the nearest on
#     foot among the stops at which a trip can usefully end);
#   - by straight line: the nearest stop and station in a straight line from the facility's road join.
#   Another stop at the same drive or the same walk counts as the same; stations are compared by station (any entrance).
# Checks: the walk step's own choices by car agree with the drives here; the walk step's straight-line stop and the straight-line file's.
# Inputs (outputs/ or the data record's checkpoints/): car_distances_s1.rds (the facility rows do not depend on the sample),
#   walk_clinic_nearest_s1.csv (the walk step's choices at each facility and its sector), facility_stops_by_straight_line.csv,
#   routes_s1.rds (the main run's last stop and entrance on foot at each facility).
# Outputs (outputs/): facility_stops_three_ways.csv (the table rows: sector, stop or station, the three comparisons in %) and
#   facility_stops_chosen.csv (each facility's choices by road, straight line and on foot).
# Run from the repository's top folder:  Rscript Code/18_facility_stops_three_ways.R   (under a minute)
source("Code/paths.R")
suppressWarnings(suppressMessages(library(data.table)))
options(warn = 1, width = 220)
F_AP1 <- ckpt("car_distances_s1.rds", "62866097")
F_W02 <- ckpt("walk_clinic_nearest_s1.csv", "70fade85")
F_NJ <- ckpt("facility_stops_by_straight_line.csv", "bee6d378")
F_TR1 <- ckpt("routes_s1.rds", "566d0220")   # the main run: each facility's last stop and entrance on foot
say <- function(...) cat(paste0(...), "\n", sep = "")
say("inputs: car distances ", md5_8(F_AP1), "; the walk step's facility choices ", md5_8(F_W02), "; the straight-line choices ", md5_8(F_NJ), "; the main run's trips ", md5_8(F_TR1))

# ---- the facilities' sector
CN <- fread(F_W02, colClasses = list(character = "id"))

# ---- the final car distances, facility rows (decimetres)
AP <- readRDS(F_AP1)
CL <- as.character(AP$clinics$id); SC <- as.character(AP$stops$code); EN <- as.character(AP$entrance_ends$code); STN <- as.character(AP$entrance_ends$station)
ENT <- as.data.table(AP$entrances)[, `:=`(code = as.character(code), station = as.character(station))]
CS <- AP$car_clinic_to_stop; SCm <- AP$car_stop_to_clinic; CE <- AP$car_clinic_to_entrance; EC <- AP$car_entrance_to_clinic
stopifnot(dim(CS) == c(766L, 2624L), dim(SCm) == c(2624L, 766L), dim(CE) == c(766L, 266L), dim(EC) == c(266L, 766L), setequal(CL, CN$id))
say(sprintf("final car file: %d facilities, %d stops, %d entrances with a drop-off point; missing drives: %d", length(CL), length(SC), length(EN),
            sum(is.na(CS)) + sum(is.na(SCm)) + sum(is.na(CE)) + sum(is.na(EC))))
rm(AP); invisible(gc())

# ---- nearest by road, each direction its own
pick_row <- function(M) { j <- max.col(-M, ties.method = "first"); v <- M[cbind(seq_len(nrow(M)), j)]; list(j = j, v = v, ties = rowSums(M == v, na.rm = TRUE)) }
s_to <- pick_row(CS); s_fr <- pick_row(t(SCm)); e_to <- pick_row(CE); e_fr <- pick_row(t(EC))
R <- data.table(id = CL, stop_to = SC[s_to$j], stop_to_m = s_to$v / 10, stop_from = SC[s_fr$j], stop_from_m = s_fr$v / 10,
                entrance_to = EN[e_to$j], station_to = STN[e_to$j], station_to_m = e_to$v / 10, entrance_from = EN[e_fr$j], station_from = STN[e_fr$j], station_from_m = e_fr$v / 10)
say(sprintf("BY ROAD: the same stop both ways %d of 766; the same station both ways %d; ties at the minimum: stop to %d, stop from %d, entrance to %d, entrance from %d (a tie changes no distance)",
            sum(R$stop_to == R$stop_from), sum(R$station_to == R$station_from), sum(s_to$ties > 1), sum(s_fr$ties > 1), sum(e_to$ties > 1), sum(e_fr$ties > 1)))

# ---- the walk step's own choices at each facility
W2 <- fread(F_W02, colClasses = list(character = c("id", "stop_line", "stop_car_to", "stop_car_from", "stop_foot", "entrance_car_to", "entrance_car_from", "entrance_foot", "entrance_foot_code")))
W2 <- W2[match(R$id, id)]; stopifnot(!anyNA(W2$id))
say(sprintf("CHECK the walk step's stop nearest by car: from the facility the same stop %d of 766 and the same drive (0.1 m) %d; back to the facility the same stop %d and the same drive %d",
            sum(W2$stop_car_to == R$stop_to), sum(abs(W2$stop_car_to_m - R$stop_to_m) < 0.1), sum(W2$stop_car_from == R$stop_from), sum(abs(W2$stop_car_from_m - R$stop_from_m) < 0.1)))
say(sprintf("CHECK the walk step's entrance nearest by car: from the facility the same drive %d of 766; back %d",
            sum(abs(W2$entrance_car_to_m - R$station_to_m) < 0.1), sum(abs(W2$entrance_car_from_m - R$station_from_m) < 0.1)))

# ---- the straight-line choice (from the facility's road join)
NJ <- fread(F_NJ, colClasses = list(character = c("id", "stop", "entrance", "before_stop"))); NJ <- NJ[match(R$id, id)]; stopifnot(!anyNA(NJ$id))
say(sprintf("CHECK the walk step's straight-line stop = the straight-line file's stop for %d of 766 facilities", sum(W2$stop_line == NJ$stop)))

# ---- how often the choice differs
# walk = the main analysis's own choice at the facility end (the last stop and entrance of every trip, nearest on foot among the
# stops at which a trip can usefully end); the walk step's plain nearest on foot differs at 5 facilities
EB <- unique(as.data.table(readRDS(F_TR1)$trips)[!is.na(eb), .(clinic = as.character(clinic), eb, eb_m, ee, ee_m)]); stopifnot(nrow(EB) == 766L)
EB <- EB[match(R$id, clinic)]; stopifnot(!anyNA(EB$clinic))
say(sprintf("CHECK the main run's last stop on foot = the walk step's nearest on foot for %d of 766 facilities (the walk the same for those %d)", sum(EB$eb == W2$stop_foot), sum(EB$eb == W2$stop_foot & abs(EB$eb_m - W2$stop_foot_walk) < 0.5)))
ks <- match(NJ$stop, SC); kr <- match(R$stop_to, SC); kw <- match(EB$eb, SC); stopifnot(!anyNA(ks), !anyNA(kr), !anyNA(kw))
i <- seq_along(CL)
d_sr <- kr != ks & CS[cbind(i, kr)] != CS[cbind(i, ks)]                                        # road (from the facility) vs straight line
wsl <- ifelse(W2$stop_line == NJ$stop, W2$stop_line_walk, NA_real_)                             # the walk to the straight-line stop, where the walk step has it
d_sw <- kw != ks & (is.na(wsl) | abs(wsl - EB$eb_m) > 0.05)                                   # walk vs straight line (another stop at the same walk = same)
wr <- ifelse(W2$stop_car_to == R$stop_to, W2$stop_car_to_walk, NA_real_)
d_rw <- kr != kw & (is.na(wr) | abs(wr - EB$eb_m) > 0.05)                                     # road vs walk
stn_foot <- ENT$station[match(EB$ee, ENT$code)]; stn_foot[is.na(stn_foot)] <- ENT$station[match(paste0("OSM ", EB$ee[is.na(stn_foot)]), ENT$code)]
stn_foot[is.na(stn_foot)] <- ENT$station[match(sub("^OSM ", "", EB$ee[is.na(stn_foot)]), ENT$code)]
stopifnot(!anyNA(stn_foot))
t_sr <- R$station_to != NJ$station; t_sw <- stn_foot != NJ$station; t_rw <- R$station_to != stn_foot
sec <- CN$sector[match(R$id, CN$id)]
DIF <- rbindlist(lapply(c("Private", "Public"), function(g) { z <- sec == g
  data.table(sector = g, n = sum(z), row = c("nearest bus stop", "nearest metro station"),
             straight_road = 100 * c(mean(d_sr[z]), mean(t_sr[z])), straight_walk = 100 * c(mean(d_sw[z]), mean(t_sw[z])), road_walk = 100 * c(mean(d_rw[z]), mean(t_rw[z]))) }))
say("HOW OFTEN THE FACILITY'S CHOICE DIFFERS (road = the drive from the facility; walk = the main run's last stop and entrance, nearest on foot; straight line = from the facility's road join):")
for (r in seq_len(nrow(DIF))) with(DIF[r], say(sprintf("  %s (%d), %s: straight line vs road %.1f%%, straight line vs walk %.1f%%, road vs walk %.1f%%", sector, n, row, straight_road, straight_walk, road_walk)))
say(sprintf("  for information: walk to the straight-line stop not in the walk step's file for %d facilities (counted as differing only if the stops differ)", sum(is.na(wsl) & kw != ks)))
F1 <- outp("facility_stops_three_ways.csv"); fwrite(DIF, F1)
F2 <- outp("facility_stops_chosen.csv"); fwrite(cbind(R, straight_stop = NJ$stop, straight_station = NJ$station, foot_stop = EB$eb, foot_station = stn_foot), F2)
say("written ", F1, " and ", F2)
