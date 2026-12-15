# 14_bus_speed_figure.R: Supplementary Appendix Figure 9 (Bus Types vs. Traffic Speed).
#
# What it does: the modelled average movement speed of standard buses and of bus rapid transit, for each segment (the run between
#   two stops or stations) and for each network as a whole, under the bus ride rule (Code/lib/bus_speed_kernel.R): every bus speeds up
#   and brakes at a steady 1.0 m/s2 from rest at every stop or station it passes and between lane pieces of different top speeds; the
#   standard bus's top speed is the traffic speed v; bus rapid transit's is 100 km/h in its own lane (a bus-only roadway, a busway the
#   map misses, or a red-painted bus lane) and v in a lane shared with cars (the metres of unclear lane type at the segment's blended
#   speed); no segment's average moving speed passes 80 km/h. The 30 s standing at each stop or station is added to travel times
#   elsewhere and is not part of these speeds (the two checks below add it).
#   (a) speed against the traffic speed, 5 to 80 km/h; (b) speed against segment length at the all-day average traffic speed.
# The rapid-bus segments: each segment's lane pieces in order, consecutive pieces of one lane class merged, runs under 0.5 m dropped;
#   the unclear metres at the harmonic blend of the segment's known split. The standard-bus hops: the transit network's 3,015
#   stop-to-stop rides of the standard bus routes.
# Riyadh's traffic (TomTom Traffic Index, reference 20 of the article): TomTom's 2024 hourly speeds for Riyadh city from 5 am to
#   midnight (133 values, hours 5 to 23 of every day) range from 24.4 to 57.9 km/h (the shaded band in a); their mean, the all-day
#   average, is 37.8 km/h (37.802255639097744 unrounded; the upright line in a).
# Checks (the script stops if one fails): all 114 rapid-bus segments, moving plus 30 s standing at each, take 749.2, 369.5, 292.3,
#   250.4, 230.6 and 208.9 min at 5, 15, 24.8, 37.8, 50 and 80 km/h, as in the sensitivity analysis; the standard buses' 3,015 hops with
#   30 s at each average 22.66 km/h at 37.8 km/h (the rate 415.4318 of the route choice's walking weight follows from it); the hop
#   formula used here sums to the kernel's std_hops_time().
# Printed size: the canvas (11.305 x 12.945 in, 300 dpi) is the one at which the figure, trimmed of its white border and fitted to the
#   appendix's 7.9 in wide figure box, prints its tick and key labels at 8 pt; the six notes inside the panels print at 8.5 pt, the axis
#   and key titles at 9.5 pt, the panel titles and the tags a and b at 10.5 pt. Three notes sit a little away from where the larger
#   drawing had them, so that at the printed size they do not run across or touch a line (MOVES below).
# Inputs (data record, networks/transit/): rapid_bus_segment_pieces.json (each rapid-bus segment's lane pieces), rapid_bus_segments.csv
#   (the 114 segments), transit_edges.csv (the transit network's links; the standard bus rides).
# Outputs (output folder, figures/): Supplementary Appendix Figure 9.tiff (300 dpi, RGB, LZW) and bus_speeds_by_traffic_speed.csv (the
#   network speeds and the spread of the segment speeds at each traffic speed, rounded to 3 decimals).
# Run from the repository's top folder:  Rscript Code/14_bus_speed_figure.R   (about a minute)
source("Code/paths.R")
options(warn = 1, width = 200)
suppressPackageStartupMessages({ library(ggplot2); library(patchwork) })
say <- function(...) cat(paste0(...), "\n", sep = "")

F_JS <- need(drec("networks", "transit", "rapid_bus_segment_pieces.json"), "71944488")
F_SEG <- need(drec("networks", "transit", "rapid_bus_segments.csv"), "8394e835")
F_EDG <- need(drec("networks", "transit", "transit_edges.csv"), "d097ce38")
source(file.path(ROOT, "Code", "lib", "bus_speed_kernel.R"))   # std_hops_time(), seg_time()

# ---- rapid bus: the 114 segments' ordered pieces
CS <- read.csv(F_SEG, stringsAsFactors = FALSE, encoding = "UTF-8", colClasses = c(from_code = "character", to_code = "character"))
KEY_CSV <- paste(CS$direction, CS$from_code, CS$to_code, sep = "|")
J <- jsonlite::fromJSON(F_JS, simplifyVector = FALSE)
cls <- function(k) if (k %in% c("bus-only way", "busway not mapped")) "road" else switch(k, "red lane" = "red", "no dedicated lane" = "traffic", "unclear" = "unclear", stop("unknown lane kind: ", k))
SEG <- lapply(names(J), function(key) {
  pp <- strsplit(key, "|", fixed = TRUE)[[1]]; r <- match(paste(pp[2], pp[3], pp[4], sep = "|"), KEY_CSV); stopifnot(!is.na(r))
  cl <- vapply(J[[key]], function(p) cls(p$k), ""); m <- vapply(J[[key]], function(p) as.numeric(p$m), 0)
  g <- cumsum(c(TRUE, cl[-1] != cl[-length(cl)]))                       # consecutive runs of one class merged, in order
  rc <- cl[!duplicated(g)]; rm <- vapply(split(m, g), sum, 0)
  known <- vapply(c(road = "road", red = "red", traffic = "traffic"), function(k) sum(rm[rc == k]), 0); kt <- sum(known)
  sp <- if (kt > 0) known / kt else c(road = 0, red = 0, traffic = 1)
  list(id = paste(CS$direction[r], CS$seq[r], sep = "_"), dir = CS$direction[r], seq = CS$seq[r], route = CS$route[r],
       from = CS$from_name[r], to = CS$to_name[r], c = rc, m = rm, split = sp, km = CS$km[r]) })
SEG <- SEG[order(vapply(SEG, `[[`, "", "dir"), vapply(SEG, `[[`, 0, "seq"))]
stopifnot(length(SEG) == 114, !anyDuplicated(vapply(SEG, `[[`, "", "id")))

seg_len <- function(s) sum(s$m[s$m >= 0.5])
seg_move <- function(s, v) {   # moving seconds of one segment at traffic speed v (km/h)
  T <- c(road = 100, red = 100, traffic = v); blend <- 1 / sum(s$split / T)
  top <- ifelse(s$c == "unclear", blend, T[s$c]); keep <- s$m >= 0.5
  max(seg_time(s$m[keep], top[keep] / 3.6), sum(s$m[keep]) / (80 / 3.6)) }
LR <- vapply(SEG, seg_len, 0)
own <- vapply(SEG, function(s) s$split[["traffic"]] == 0, TRUE); intraffic <- vapply(SEG, function(s) s$split[["traffic"]] == 1, TRUE)
say(sprintf("rapid bus: %d segments, %.2f km (pieces of 0.5 m or more); own lane throughout %d, in traffic throughout %d, both %d",
            length(SEG), sum(LR) / 1000, sum(own), sum(intraffic), sum(!own & !intraffic)))

# check 1: all 114 segments, moving + 30 s standing at each, in minutes, as in the sensitivity analysis
VS <- c(5, 15, 24.8, 37.8, 50, 80); EXP <- c("749.2", "369.5", "292.3", "250.4", "230.6", "208.9")
GOT <- sprintf("%.1f", vapply(VS, function(v) sum(vapply(SEG, seg_move, 0, v = v) + 30) / 60, 0))
say("check 1, rapid bus minutes with 30 s standing at 5, 15, 24.8, 37.8, 50, 80 km/h: ", paste(GOT, collapse = ", "),
    "; expected: ", paste(EXP, collapse = ", "), if (identical(GOT, EXP)) " (PASS)" else " (FAIL)")
stopifnot(identical(GOT, EXP))

# ---- standard bus: every stop-to-stop hop of the standard bus routes
E <- read.csv(F_EDG, stringsAsFactors = FALSE, encoding = "UTF-8")
E <- E[E$edge_type == "bus_route" & E$route_type == "Standard", ]; stopifnot(nrow(E) == 3015, all(E$set == "bus ride"))
LS <- as.numeric(E$real_distance); stopifnot(all(is.finite(LS)), all(LS > 0))
hop_move <- function(L, v) { V <- v / 3.6; pmax(ifelse(L >= V^2, L / V + V, 2 * sqrt(L)), L / (80 / 3.6)) }
for (v in c(5, 24.8, 37.8, 80)) stopifnot(abs(sum(hop_move(LS, v)) - std_hops_time(LS, v / 3.6)) < 1e-6)   # the kernel's sum; the 80 cap never binds here
say(sprintf("standard bus: %d hops, %.1f km; hop length median %.0f m, 10th and 90th percentiles %.0f and %.0f m, shortest %.0f m, longest %.0f m",
            length(LS), sum(LS) / 1000, median(LS), quantile(LS, 0.1), quantile(LS, 0.9), min(LS), max(LS)))
vb <- (sum(LS) / 1000) / ((sum(hop_move(LS, 37.8)) + 30 * length(LS)) / 3600); RATE <- 1.1 * vb * 1000 / 60
ok2 <- sprintf("%.2f", vb) == "22.66" && sprintf("%.4f", RATE) == "415.4318"
say(sprintf("check 2, standard bus at 37.8 km/h with 30 s a stop: %.2f km/h, rate %.4f; expected 22.66 and 415.4318%s",
            vb, RATE, if (ok2) " (PASS)" else " (FAIL)"))
stopifnot(ok2)

# ---- speeds by traffic speed (moving speeds: length over moving time, standing not included)
SP <- seq(5, 80, 1)
rap <- sapply(SP, function(v) LR / vapply(SEG, seg_move, 0, v = v) * 3.6)           # 114 x 76
std <- sapply(SP, function(v) LS / hop_move(LS, v) * 3.6)                            # 3015 x 76
net_r <- sapply(SP, function(v) sum(LR) / sum(vapply(SEG, seg_move, 0, v = v)) * 3.6)
net_s <- sapply(SP, function(v) sum(LS) / sum(hop_move(LS, v)) * 3.6)
vals <- data.frame(traffic_kmh = SP, rapid_network = net_r, standard_network = net_s,
                   rapid_seg_min = apply(rap, 2, min), rapid_seg_max = apply(rap, 2, max),
                   standard_hop_p10 = apply(std, 2, quantile, 0.1), standard_hop_median = apply(std, 2, median), standard_hop_p90 = apply(std, 2, quantile, 0.9),
                   standard_hop_min = apply(std, 2, min), standard_hop_max = apply(std, 2, max))
F_V <- outp("figures", "bus_speeds_by_traffic_speed.csv"); write.csv(round(vals, 3), F_V, row.names = FALSE)
at <- function(x, v) sprintf("%.1f", x[match(v, SP)])
for (v in c(5, 25, 38, 58, 80)) say(sprintf("at %2d km/h: rapid network %s (segments %s to %s); standard network %s (hops %s to %s; middle 80%% %s to %s)", v,
  at(net_r, v), at(vals$rapid_seg_min, v), at(vals$rapid_seg_max, v), at(net_s, v), at(vals$standard_hop_min, v), at(vals$standard_hop_max, v),
  at(vals$standard_hop_p10, v), at(vals$standard_hop_p90, v)))
say(sprintf("own-lane segments (flat in v): %.1f to %.1f km/h; at 80 km/h cap: %d segment(s)", min(rap[own, 1]), max(rap[own, 1]), sum(abs(rap[, ncol(rap)] - 80) < 1e-9)))
say(sprintf("standard hops too short to reach the traffic speed at 37.8 km/h (under %.0f m): %d", (37.8 / 3.6)^2, sum(LS < (37.8 / 3.6)^2)))
# the caption's share of the rapid-bus length in its own lane: own-lane km (bus-only way, busway not mapped, red lane) over the km
# whose lane type is known (segment table totals); also with the unclear metres shared out within each segment, as the model does
own_m <- sum(vapply(SEG, function(s) { k <- s$m >= 0.5; sum(s$m[k & s$c %in% c("road", "red")]) + sum(s$m[k & s$c == "unclear"]) * (s$split[["road"]] + s$split[["red"]]) }, 0))
nov <- with(CS, sum(busonly_km + unmapped_km + red_km) / sum(km - unclear_km))
say(sprintf("own lane: %.2f%% of the rapid-bus length whose lane type is known; %.2f%% with the unclear metres shared out within segments", 100 * nov, 100 * own_m / sum(LR)))
say("written ", F_V, ", MD5 ", md5_8(F_V))

# ---- the drawing
# LO, HI and MU: the lowest, the highest and the mean of TomTom's 2024 hourly speeds for Riyadh city from 5 am to midnight (133 values,
# hours 5 to 23 of every day; TomTom Traffic Index, reference 20 of the article). MU is kept unrounded here; the article and the route
# search (08_route_search.R) use it rounded, 37.8 km/h, the all-day average.
LO <- 24.4; HI <- 57.9; MU <- 37.802255639097744
C_R <- "#0D0887"; C_S <- "#CC4778"; TXT <- 4.4   # the two colours; the notes' text size (mm)
L_RN <- "Rapid Transit, whole network"; L_RS <- "Rapid Transit, each segment"; L_SN <- "Standard, whole network"; L_SH <- "Standard, each segment"
LEV <- c(L_RN, L_RS, L_SN, L_SH)
d <- rbind(data.frame(x = rep(SP, each = length(LS)), y = as.vector(std), grp = paste0("h", rep(seq_along(LS), times = length(SP))), Mode = L_SH),
           data.frame(x = rep(SP, each = length(SEG)), y = as.vector(rap), grp = paste0("r", rep(seq_along(SEG), times = length(SP))), Mode = L_RS),
           data.frame(x = SP, y = net_s, grp = "SN", Mode = L_SN), data.frame(x = SP, y = net_r, grp = "RN", Mode = L_RN))
d$Mode <- factor(d$Mode, levels = LEV); d$grp <- factor(d$grp, levels = unique(d$grp))   # drawn in this order: hops, segments, the two network lines
base_theme <- theme_bw(base_size = 14) +
  theme(panel.grid.minor = element_blank(), panel.grid.major = element_line(color = "grey85", linewidth = 0.5),
        legend.position = "bottom", legend.box = "horizontal", plot.title = element_text(face = "bold"),
        axis.title = element_text(face = "bold"), legend.title = element_text(face = "bold"),
        strip.text = element_text(face = "bold"), strip.background = element_blank(), legend.key.width = unit(1.5, "cm"))
pa <- ggplot(d, aes(x = x, y = y, group = grp, colour = Mode, linetype = Mode, linewidth = Mode, alpha = Mode)) +
  annotate("rect", xmin = LO, xmax = HI, ymin = 0, ymax = 85, fill = "grey50", alpha = 0.10) +
  geom_line() +
  geom_abline(slope = 1, intercept = 0, linetype = "dotted", colour = "grey50") +
  annotate("segment", x = MU, xend = MU, y = 0, yend = 80.5, colour = "grey30", linewidth = 0.6) +
  annotate("text", x = (LO + HI) / 2, y = 83, label = sprintf("Riyadh's hourly traffic speeds, 05:00 to midnight: %.1f to %.1f km/h", LO, HI), size = TXT, colour = "grey25") +
  annotate("text", x = MU + 0.6, y = 3, label = sprintf("All-day average, %.1f km/h", MU), hjust = 0, size = TXT, colour = "grey25") +
  annotate("text", x = 6, y = 79.3, label = sprintf("Flat lines: the %d segments in their own lane throughout", sum(own)), hjust = 0, size = TXT, colour = C_R) +
  scale_colour_manual(values = setNames(c(C_R, C_R, C_S, C_S), LEV), breaks = LEV) +
  scale_linetype_manual(values = setNames(c("solid", "solid", "dashed", "solid"), LEV), breaks = LEV) +
  scale_linewidth_manual(values = setNames(c(1.5, 0.3, 1.4, 0.2), LEV), breaks = LEV) +
  scale_alpha_manual(values = setNames(c(1, 0.45, 1, 0.05), LEV), breaks = LEV) +
  scale_x_continuous(limits = c(0, 85), breaks = seq(10, 80, 10), expand = c(0, 0)) +
  scale_y_continuous(limits = c(0, 85), breaks = seq(10, 80, 10), expand = c(0, 0)) +
  labs(title = "Average Bus Speed vs. Traffic Speed", x = "Traffic speed (km/h)", y = "Average movement speed (km/h)",
       colour = "Bus type", linetype = "Bus type", linewidth = "Bus type", alpha = "Bus type") +
  base_theme + theme(panel.border = element_blank(), axis.line = element_blank(), axis.ticks = element_blank()) +
  guides(colour = guide_legend(nrow = 2, byrow = TRUE, override.aes = list(linewidth = c(1.6, 0.6, 1.5, 0.6), alpha = c(1, 0.6, 1, 0.45))))
# panel b: speed against segment length at the all-day average traffic speed
V0 <- 37.8; xs <- seq(0.05, 7.5, 0.01) * 1000
cs <- data.frame(km = xs / 1000, y = xs / hop_move(xs, V0) * 3.6, Mode = "Standard: top speed the traffic speed")
cr <- data.frame(km = xs / 1000, y = xs / vapply(xs, function(L) max(seg_time(L, 100 / 3.6), L / (80 / 3.6)), 0) * 3.6, Mode = "Rapid Transit in its own lane: top speed 100 km/h")
pts <- data.frame(km = LR / 1000, y = LR / vapply(SEG, seg_move, 0, v = V0) * 3.6, kind = ifelse(own, "own lane throughout", ifelse(intraffic, "in traffic throughout", "partly in traffic")))
pb <- ggplot() +
  geom_hline(yintercept = 80, linetype = "dashed", colour = "grey50") + geom_hline(yintercept = V0, linetype = "dotted", colour = "grey50") +
  geom_segment(data = data.frame(x = LS / 1000), aes(x = x, xend = x, y = 0, yend = 2.2), colour = C_S, alpha = 0.25, linewidth = 0.3) +
  geom_line(data = rbind(cs, cr), aes(km, y, colour = Mode, linetype = Mode), linewidth = 1.3) +
  geom_point(data = pts, aes(km, y, shape = kind), colour = C_R, fill = "white", size = 2.4, stroke = 0.8) +
  annotate("text", x = 7.45, y = 83.3, label = "80 km/h: the most a segment may average", hjust = 1, size = TXT, colour = "grey25") +
  annotate("text", x = 7.45, y = V0 + 1.8, label = sprintf("Traffic speed, %.1f km/h", V0), hjust = 1, size = TXT, colour = "grey25") +
  annotate("text", x = 2.0, y = 4.2, label = sprintf("Ticks: the %s standard-bus segments", format(length(LS), big.mark = ",")), hjust = 0, size = TXT, colour = C_S) +
  scale_colour_manual(values = c("Standard: top speed the traffic speed" = C_S, "Rapid Transit in its own lane: top speed 100 km/h" = C_R), name = NULL) +
  scale_linetype_manual(values = c("Standard: top speed the traffic speed" = "dashed", "Rapid Transit in its own lane: top speed 100 km/h" = "solid"), name = NULL) +
  scale_shape_manual(values = c("own lane throughout" = 16, "partly in traffic" = 21, "in traffic throughout" = 4), name = "Rapid Transit segments") +
  scale_x_continuous(limits = c(0, 7.6), breaks = 0:7, expand = c(0, 0)) + scale_y_continuous(limits = c(0, 85), breaks = seq(10, 80, 10), expand = c(0, 0)) +
  labs(title = sprintf("Average Bus Speed vs. Segment Length, at the All-Day Average Traffic Speed (%.1f km/h)", V0), x = "Segment length (km)", y = "Average movement speed (km/h)") +
  base_theme + theme(panel.border = element_blank(), axis.line = element_blank(), axis.ticks = element_blank(), legend.box = "vertical")
p <- (pa + labs(tag = "a")) / (pb + labs(tag = "b")) + plot_layout(heights = c(1, 0.8)); W <- 14; H <- 16

# The article's file was drawn in an R session that had first drawn this figure at its earlier size (14 x 16 in, 600 dpi). The text
# shaping (ragg with systemfonts) keeps the measurements of each text from its first drawing in a session, so that first drawing fixes
# the tick and key labels' measurements (11.2 pt in both drawings) and, through them, where the panels' lines fall to the pixel. The
# figure is drawn first in the same way here, into a temporary file that is not kept, so that this script writes the article's file
# exactly; without this step the figure shows the same but its lines and labels can sit a pixel or so away. It comes before the notes
# are resized below, as their layers are changed in place. (ggsave draws with the ragg device when ragg is installed, as for the
# article's file; it then ignores type = "cairo" and says so in a warning.)
ggsave(file.path(tempdir(), "bus_speed_figure_first_drawing.tiff"), p, width = W, height = H, units = "in", dpi = 600, device = "tiff", type = "cairo", compression = "lzw", bg = "white")

# ---- the printed sizes: the texts set to their printed points on the print-size canvas
S_PRINT <- 8 / 11.2                                                         # printed inch per canvas inch: the tick and key labels (0.8 x 14 pt) print at 8 pt
PR <- c(small = 8, notes = 8.5, title = 9.5, panel = 10.5)                 # printed pt
cp <- function(x) x / S_PRINT                                               # canvas pt for a printed size
NL <- list(); for (i in 1:2) for (L in p[[i]]$layers) if (inherits(L$geom, "GeomText")) NL[[length(NL) + 1]] <- list(panel = c("a", "b")[i], L = L)
stopifnot(length(NL) == 6, all(vapply(NL, function(n) isTRUE(all.equal(n$L$aes_params$size, TXT)), TRUE)))
note_lab <- vapply(NL, function(n) n$L$aes_params$label, "")
for (n in NL) n$L$aes_params$size <- cp(PR[["notes"]]) / .pt              # the six notes (mm); their layers are changed in place
# MOVES: a note moves only where, larger, it would otherwise run across or touch a line:
#   - panel a, "Flat lines: ...": it would reach 39.1 km/h, across the all-day average line (37.8); it starts at 2 instead of 6 km/h
#     (its right end then about 35 km/h; the segment lines start at 5 km/h, so nothing is under its first words);
#   - panel b, "Traffic speed, 37.8 km/h": its descenders would run into the dotted 37.8 line; 2.8 instead of 1.8 km/h above it;
#   - panel b, "Ticks: ...": its descenders would touch the tops of the ticks (2.2 km/h); 4.8 instead of 4.2 km/h.
MOVES <- list(list(starts = "Flat lines: ", axis = "x", to = 2, why = "it would run across the all-day average line"),
              list(starts = "Traffic speed, ", axis = "y", to = V0 + 2.8, why = "its descenders would run into the dotted traffic-speed line"),
              list(starts = "Ticks: ", axis = "y", to = 4.8, why = "its descenders would touch the tops of the ticks"))
for (mv in MOVES) { j <- which(startsWith(note_lab, mv$starts)); stopifnot(length(j) == 1); was <- NL[[j]]$L$data[[mv$axis]]; stopifnot(length(was) == 1)
  dd <- NL[[j]]$L$data; dd[[mv$axis]] <- mv$to; NL[[j]]$L$data <- dd
  say(sprintf("  moved: the note \"%s\" (panel %s), %s from %.2f to %.2f, because at 8.5 pt %s", note_lab[j], NL[[j]]$panel, mv$axis, was, mv$to, mv$why)) }
pp <- p & theme(axis.text = element_text(size = cp(PR[["small"]])), legend.text = element_text(size = cp(PR[["small"]])),
                axis.title = element_text(size = cp(PR[["title"]])), legend.title = element_text(size = cp(PR[["title"]])),
                plot.title = element_text(size = cp(PR[["panel"]])), plot.tag = element_text(size = cp(PR[["panel"]])))
CAN <- c(11.305, 12.945)                                                    # the print-size canvas (in), see the header
TIF <- outp("figures", "Supplementary Appendix Figure 9.tiff")
ggsave(TIF, pp, width = CAN[1], height = CAN[2], units = "in", dpi = 300, device = "tiff", type = "cairo", compression = "lzw", bg = "white")
say("written ", TIF, " (", CAN[1], " x ", CAN[2], " in, 300 dpi), MD5 ", md5_8(TIF))
