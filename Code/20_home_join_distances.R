# 20_home_join_distances.R: how far each random origin is from where its trips start, by road and on foot (the Methods'
#   "on average 50 m by road and 43 m on foot in the uniform sample").
#
# Each origin is the centre of a residential building. A trip does not start at the building centre:
#   - by road, it starts at the origin's road join point (the point on the road network where the drive begins), saved by the car step
#     with each origin's join; the distance here is the straight line from the building centre to that point;
#   - on foot, it starts where the origin's short step from the building centre meets the pavement or path it joins, saved by the walking
#     step for each origin that joined a line (an origin with no walkable line within reach is cut off and has no step).
#   Neither stretch is counted in the trips; this script reports how long they are.
# Checks: the median, 90th percentile and farthest distance as the car step and the walking step printed them for the uniform sample.
# Inputs: homes_uniform_s1.csv (data record, points/: each origin's building centre, metres), car_stop_ends_s1.rds (each origin's road
#   join point) and walk_home_joins_s1.csv (each origin's step to the walking network), both from outputs/ or the data record's checkpoints/.
# Output (outputs/): home_join_distances_s1.csv (one row by road and one on foot: count, mean, median, quartiles, 90th percentile,
#   farthest, shares within 30 m and 100 m, counts beyond 100 m, 400 m and 1 km).
# The population-weighted sample's figures come from the same steps on its own files, which are not deposited.
# Run from the repository's top folder:  Rscript Code/20_home_join_distances.R   (a few seconds)
source("Code/paths.R")
suppressPackageStartupMessages(library(data.table))
say <- function(...) { m <- paste0(...); cat(m, "\n") }
F_H1 <- need(drec("points", "homes_uniform_s1.csv"), "2609d250")
F_SE1 <- ckpt("car_stop_ends_s1.rds", "2e399f7d")
F_W1 <- ckpt("walk_home_joins_s1.csv", "a9cca88c")
say("Distance from each origin's building centre to where its trips start (uniform sample)")
say("inputs checked by MD5: homes ", md5_8(F_H1), "; car joins ", md5_8(F_SE1), "; walking joins ", md5_8(F_W1))

st <- function(v) { stopifnot(length(v) > 0, !anyNA(v)); q <- quantile(v, c(0.25, 0.75), type = 6, names = FALSE)   # quartiles (type 6)
  list(n = length(v), mean = mean(v), median = median(v), q1 = q[1], q3 = q[2], p90 = quantile(v, 0.9, names = FALSE), max = max(v),
       within30 = mean(v <= 30), within100 = mean(v <= 100), over100 = sum(v > 100), over400 = sum(v > 400), over1k = sum(v > 1000)) }
fmt <- function(s) sprintf("n %s; MEAN %.2f m; median %.1f m (middle half %.0f to %.0f m); 90th percentile %.1f m; farthest %.1f m; within 30 m %.1f%%, within 100 m %.1f%%; over 100 m %s, over 400 m %s, over 1 km %s",
  format(s$n, big.mark = ","), s$mean, s$median, s$q1, s$q3, s$p90, s$max, 100 * s$within30, 100 * s$within100, format(s$over100, big.mark = ","), format(s$over400, big.mark = ","), format(s$over1k, big.mark = ","))
near <- function(a, b, tol = 0.06) abs(a - b) < tol

# 1. by road: building centre to the road join point where the car trip starts
car <- function(F_SE, F_H) { SE <- readRDS(F_SE); HJ <- as.data.table(SE$home_joins); rm(SE)
  H <- suppressWarnings(fread(F_H, colClasses = c(id = "character"))); stopifnot(nrow(HJ) == 10000, nrow(H) == 10000, !anyNA(HJ$rx), all(HJ$id %in% H$id))
  m <- match(HJ$id, H$id); list(d = sqrt((HJ$rx - H$x[m])^2 + (HJ$ry - H$y[m])^2), via = table(HJ$via)) }
c1 <- car(F_SE1, F_H1); r1 <- st(c1$d)
stopifnot(near(r1$median, 26.9), near(r1$p90, 115.3), near(r1$max, 399.5))   # as the car step printed them
say("BY ROAD (building centre to where the car trip starts; not counted in trips):")
say("   uniform:              ", fmt(r1), "; joined via ", paste(names(c1$via), c1$via, collapse = ", "))

# 2. on foot: building centre to the pavement or path joined (not counted in trips)
W1 <- fread(F_W1, colClasses = c(id = "character")); w1 <- W1$step_m[W1$outcome == "line"]; n1cut <- sum(W1$outcome != "line"); rm(W1)
f1 <- st(w1)
stopifnot(f1$n == 9992, near(f1$median, 21.9), near(f1$p90, 102.5), near(f1$max, 1513.8))   # as the walking step printed them
say("ON FOOT (building centre to the pavement or path joined; not counted in trips):")
say("   uniform:              ", fmt(f1), "; homes without a joined line (cut off): ", n1cut)
say("ALL CHECKS PASSED (by road and on foot, as the car and walking steps printed them).")
TB <- rbind(data.table(measure = "by road", as.data.table(r1)), data.table(measure = "on foot", as.data.table(f1)))
FO <- outp("home_join_distances_s1.csv"); fwrite(TB, FO); say("written: ", FO)
