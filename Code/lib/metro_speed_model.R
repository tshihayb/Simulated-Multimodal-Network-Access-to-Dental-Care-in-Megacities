# metro_speed_model.R: the metro's speed model and the figures' base theme (functions only; sourced by
#   Code/13_metro_speed_figure.R).
#
# calc_metro_kinematics(seg_km): the average movement speed (km/h) of a metro train over a segment of seg_km km between two
#   stations, from rest to rest: the train speeds up at 1.2 m/s2 to its 80 km/h maximum, runs at that speed, and brakes at
#   1.2 m/s2. A segment shorter than the distance needed to reach 80 km/h and stop again (about 0.41 km) is run as speed up
#   then brake (a triangular speed profile); a longer one as speed up, cruise, brake (a trapezoidal profile). Dwell time at
#   the stations is not part of this speed.
# base_theme: the ggplot2 theme shared by the appendix's charts (white background, light grid, bold titles, key below).

calc_metro_kinematics <- function(seg_km) {
  accel <- 1.2; vmax_kmh <- 80
  time_to_max <- (vmax_kmh/3.6) / accel
  dist_to_max_km <- (0.5 * accel * time_to_max^2) / 1000
  min_cruise_km <- 2 * dist_to_max_km
  if (seg_km >= min_cruise_km) total_time_hr <- (2 * time_to_max/3600) + (seg_km - min_cruise_km)/vmax_kmh
  else total_time_hr <- (2 * sqrt(2 * (seg_km*1000/2) / accel)) / 3600
  seg_km / total_time_hr }

base_theme <- theme_bw(base_size = 14) + theme(panel.grid.minor = element_blank(), panel.grid.major = element_line(color = "grey85", linewidth = 0.5),
  legend.position = "bottom", legend.box = "horizontal", plot.title = element_text(face = "bold"), axis.title = element_text(face = "bold"),
  legend.title = element_text(face = "bold"), strip.text = element_text(face = "bold"), strip.background = element_blank(), legend.key.width = unit(1.5, "cm"))
