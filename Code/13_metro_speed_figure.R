# 13_metro_speed_figure.R: Supplementary Appendix Figure 8 (Metro Movement Speed vs. Metro Segment Length Model).
#
# What it does: draws the metro's average movement speed against the length of a segment (the track between the platform
#   middles of two consecutive stations), from the kinematic model in Code/lib/metro_speed_model.R (1.2 m/s2 to and from an
#   80 km/h maximum). A tick along the x axis marks each of the network's 176 metro rides (88 segments, each way), measured
#   along the track from platform middle to platform middle.
# Printed size: the canvas (11.145 x 7.172 in, 300 dpi) is the one at which the figure, trimmed of its white border and fitted
#   to the appendix's 7.9 in wide figure box, prints its tick labels at 8 pt; the notes under the title print at 8.5 pt, the
#   axis titles at 9.5 pt and the title at 11 pt (each set as its printed size divided by the print scale, S_PRINT).
# Input: data record, networks/transit/metro_rides_platform_middles.csv (each ride's track length between platform middles).
# Output (output folder, figures/): Supplementary Appendix Figure 8.tiff (300 dpi, RGB, LZW).
# Run from the repository's top folder:  Rscript Code/13_metro_speed_figure.R   (a few seconds)
source("Code/paths.R")
options(warn = 1, width = 200)
suppressWarnings(suppressMessages({ library(ggplot2) }))
source(file.path(ROOT, "Code", "lib", "metro_speed_model.R"))   # calc_metro_kinematics(), base_theme
say <- function(...) cat(paste0(...), "\n", sep = "")

# ---- the rides: each metro segment, each way, along the track from platform middle to platform middle
F_RIDES <- need(drec("networks", "transit", "metro_rides_platform_middles.csv"), "29a578c5")
seg <- read.csv(F_RIDES, stringsAsFactors = FALSE); seg <- data.frame(line = seg$line, km = seg$platform_middles_m / 1000); stopifnot(nrow(seg) == 176)
say("metro rides between platform middles (88 segments, each way): ", nrow(seg), "; shortest ", sprintf("%.3f", min(seg$km)), " km, longest ", sprintf("%.3f", max(seg$km)),
    " km, median ", sprintf("%.3f", median(seg$km)), " km; over 5 km: ", sum(seg$km > 5), "; under 0.4115 km: ", sum(seg$km < 0.4115))
say("model speed at the shortest, median and longest ride: ", paste(sprintf("%.1f", sapply(c(min(seg$km), median(seg$km), max(seg$km)), calc_metro_kinematics)), collapse = ", "), " km/h")
d_max <- (0.5 * 1.2 * ((80 / 3.6) / 1.2)^2) / 1000 * 2; say("distance needed to reach 80 km/h and stop again: ", sprintf("%.4f", d_max), " km")

# ---- the chart: the model's speed at every length from 0.1 km to the axis end (every 10 m), the rides as ticks
xmax <- ceiling(max(seg$km) * 2) / 2
metro_distances <- seq(0.1, xmax, 0.01)
metro_speed_demo <- data.frame(Segment_km = metro_distances, Metro_Speed = sapply(metro_distances, calc_metro_kinematics))
p_speed_metro <- ggplot(metro_speed_demo, aes(x = Segment_km, y = Metro_Speed)) +
  geom_line(linewidth = 1.2, color = "#0D0887") +
  geom_vline(xintercept = 0.411, linetype = "dotted", color = "red") +
  geom_hline(yintercept = 80, linetype = "dashed", color = "grey50") +
  geom_rug(data = seg, aes(x = km), inherit.aes = FALSE, sides = "b", length = unit(0.035, "npc"), linewidth = 0.5, color = "grey20", alpha = 0.8) +
  scale_y_continuous(limits = c(20, 85), breaks = seq(20, 80, 10)) +
  scale_x_continuous(limits = c(0, xmax), breaks = seq(0, xmax, 1)) +
  labs(title = "Metro Movement Speed vs. Metro Segment Length",
       subtitle = paste0("The gray dashed line represents the maximum operating speed (80 km/h).\nThe red dotted line represents the minimum distance required to reach maximum speed (0.41 km).\n",
                         "The ticks along the x-axis mark the network's ", nrow(seg) / 2, " metro segments in each direction, measured along the track between platform middles."),
       x = "Segment length (km)", y = "Average movement speed (km/h)") +
  base_theme + theme(panel.border = element_blank(), axis.line = element_blank(), axis.ticks = element_blank())
stopifnot(nrow(seg) == 176, xmax == 11)
say("x axis 0 to ", xmax, " km; model curve ", nrow(metro_speed_demo), " points from ", sprintf("%.2f", min(metro_speed_demo$Segment_km)), " to ",
    sprintf("%.2f", max(metro_speed_demo$Segment_km)), " km")
# The article's file was drawn in an R session that had first drawn this chart at its earlier size (14 x 9 in, 600 dpi). The text
# shaping (ragg with systemfonts) keeps the measurements of each text from its first drawing in a session, so that first drawing fixes
# the tick labels' measurements (11.2 pt in both drawings) and, through them, where the panel's lines fall to the pixel. The chart is
# drawn first in the same way here, into a temporary file that is not kept, so that this script writes the article's file exactly;
# without this step the figure is the same but some grid lines and labels sit one pixel away.
ggsave(file.path(tempdir(), "metro_speed_chart_first_drawing.tiff"), p_speed_metro, width = 14, height = 9, dpi = 600, bg = "white", compression = "lzw")

# ---- the printed sizes: the texts set to their printed points on the print-size canvas
S_PRINT <- 8 / 11.2                                                         # printed inch per canvas inch: the tick labels (0.8 x 14 pt) print at 8 pt
PR <- c(small = 8, notes = 8.5, axis_title = 9.5, fig_title = 11)          # printed pt
cp <- function(x) x / S_PRINT                                               # canvas pt for a printed size
p_print <- p_speed_metro + theme(axis.text = element_text(size = cp(PR[["small"]])), plot.subtitle = element_text(size = cp(PR[["notes"]])),
                                 axis.title = element_text(size = cp(PR[["axis_title"]])), plot.title = element_text(size = cp(PR[["fig_title"]])))
CAN <- c(11.145, 7.172)                                                     # the print-size canvas (in), see the header
TIF <- outp("figures", "Supplementary Appendix Figure 8.tiff")
ggsave(TIF, p_print, width = CAN[1], height = CAN[2], dpi = 300, bg = "white", compression = "lzw")
say("written ", TIF, " (", CAN[1], " x ", CAN[2], " in, 300 dpi), MD5 ", md5_8(TIF))
