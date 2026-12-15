# 22_facility_transit_figures.R: Supplementary Appendix Figures 11 to 14, the distance between each dental facility and its nearest
#   bus stop and metro station by road (in each direction) and on foot: by sector and region (Figures 11 and 12) and by subtype
#   (Figures 13 and 14), as violins (11 and 13) and cumulative curves (12 and 14); and the numbers behind them, which the Results
#   describe (bus stops nearly four times closer than metro stations; the best access in the Centre; the poorest bus access in the
#   North and metro access in the West; private hospitals and public primary-care centres best; the same in either direction and on foot).
#
# Each facility's nearest stop and station:
#   - by road, each direction its own nearest: facility to transit = the shortest drive from the facility to any of the 2,624 stops
#     (a stop with two drop-off points counts the nearer one) or to any of the 266 metro entrances with a drop-off point; transit to
#     facility = the shortest drive from any of them to the facility. A station's distance is that of its entrance nearest by car.
#     The final car distances (the facility rows do not depend on the sample);
#   - on foot: the main analysis's own walk at the facility end (the last bus stop and metro entrance of every trip, the nearest on
#     foot among the stops at which a trip can usefully end; one walk for both directions), as Supplementary Appendix Tables 2 and 3
#     use it.
# Layout: columns = the grouping (sector | region; private subtype | public subtype); rows = by road, transit to facility; by road,
#   facility to transit; on foot. The panel functions, themes, colours and sizes of the earlier version of these figures
#   (Code/lib/facility_transit_figures.R); the violins' category labels only under the bottom row (the same categories in every row of
#   a column); the cumulative curves' colour legends titled by grouping (two groupings share one figure).
# Print size: each figure is drawn on a canvas sized so that, printed in the page's figure box (7.9 x 9.8 in), its smallest text
#   (the violins' mean labels, 6 mm = 17.1 pt on the canvas; the cumulative curves' tick labels, 18 pt) prints at 9 pt. Every text,
#   line, point and key keeps its size relative to the others, except the figure and panel titles, panel letters, facet labels and
#   axis titles, which are held at fixed printed sizes so that they fit their panels.
# Checks: the stop and station nearest by car agree with the walking step's own choices; the cumulative curves' share within 0.5 km
#   equals the numbers table's.
# Inputs (outputs/ or the data record's checkpoints/): car_distances_s1.rds, routes_s1.rds (the main run's walk at each facility),
#   walk_clinic_nearest_s1.csv (the walking step's choices at each facility); the facility groups (Code/lib/facility_groups.R).
# Outputs: outputs/figures/Supplementary Appendix Figure 11.tiff to Figure 14.tiff (300 dpi, LZW), and outputs/
#   facility_transit_distances_by_group.csv (n, mean, median and the shares within 0.2, 0.5 and 1 km, by panel, stop type, group and
#   measure).
# Run from the repository's top folder:  Rscript Code/22_facility_transit_figures.R   (about a minute and a half, up to about 2 GB)
source("Code/paths.R")
source("Code/lib/facility_groups.R")
source("Code/lib/facility_transit_figures.R")
suppressWarnings(suppressMessages({ library(dplyr); library(ggplot2); library(patchwork); library(ragg); library(scales); library(tibble)
  library(data.table) }))
options(warn = 1, width = 220)
F_AP1 <- ckpt("car_distances_s1.rds", "62866097")
F_W02 <- ckpt("walk_clinic_nearest_s1.csv", "70fade85")
F_TR1 <- ckpt("routes_s1.rds", "566d0220")   # the main run: each facility's last stop and entrance on foot
say <- function(...) { m <- paste0(...); cat(m, "\n", sep = "") }
say("Supplementary Appendix Figures 11 to 14")
say("inputs: car distances ", md5_8(F_AP1), "; the walking step's facility choices ", md5_8(F_W02), "; the main run's trips ", md5_8(F_TR1))

# ---- the final car distances, facility rows (decimetres)
AP <- readRDS(F_AP1)
CL <- as.character(AP$clinics$id); SC <- as.character(AP$stops$code); EN <- as.character(AP$entrance_ends$code)
STN <- as.character(AP$entrance_ends$station)
CS <- AP$car_clinic_to_stop; SCm <- AP$car_stop_to_clinic; CE <- AP$car_clinic_to_entrance; EC <- AP$car_entrance_to_clinic
LS <- AP$line_clinic_stop; LE <- AP$line_clinic_entrance; ENA <- as.character(AP$entrances$code)
stopifnot(length(CL) == 766L, dim(CS) == c(766L, 2624L), dim(SCm) == c(2624L, 766L), dim(CE) == c(766L, 266L), dim(EC) == c(266L, 766L))
say(sprintf("final car file: %d facilities, %d stops, %d entrances with a drop-off point; missing drives: facility to stop %d, stop to facility %d, facility to entrance %d, entrance to facility %d",
            length(CL), length(SC), length(EN), sum(is.na(CS)), sum(is.na(SCm)), sum(is.na(CE)), sum(is.na(EC))))
rm(AP); invisible(gc())
pick_row <- function(M) { j <- max.col(-M, ties.method = "first"); v <- M[cbind(seq_len(nrow(M)), j)]; list(j = j, v = v, ties = rowSums(M == v, na.rm = TRUE)) }
s_to <- pick_row(CS); s_fr <- pick_row(t(SCm)); e_to <- pick_row(CE); e_fr <- pick_row(t(EC))
R <- data.table(id = CL,
  stop_to = SC[s_to$j], stop_to_m = s_to$v / 10, stop_to_ties = s_to$ties,
  stop_from = SC[s_fr$j], stop_from_m = s_fr$v / 10, stop_from_ties = s_fr$ties,
  entrance_to = EN[e_to$j], station_to = STN[e_to$j], station_to_m = e_to$v / 10, entrance_to_ties = e_to$ties,
  entrance_from = EN[e_fr$j], station_from = STN[e_fr$j], station_from_m = e_fr$v / 10, entrance_from_ties = e_fr$ties)
R[, stop_to_line_m := LS[cbind(seq_len(.N), s_to$j)]]; R[, station_to_line_m := LE[cbind(seq_len(.N), match(entrance_to, ENA))]]
say(sprintf("BY ROAD: facilities 766; drives missing %d; the same stop both ways %d; the same station both ways %d; ties at the minimum: stop to %d, stop from %d, entrance to %d, entrance from %d (a tie changes no distance)",
            sum(is.na(R$stop_to_m) | is.na(R$stop_from_m) | is.na(R$station_to_m) | is.na(R$station_from_m)), sum(R$stop_to == R$stop_from), sum(R$station_to == R$station_from),
            sum(R$stop_to_ties > 1), sum(R$stop_from_ties > 1), sum(R$entrance_to_ties > 1), sum(R$entrance_from_ties > 1)))
W2 <- fread(F_W02, colClasses = list(character = c("id", "stop_car_to", "stop_car_from", "stop_foot"))); W2 <- W2[match(R$id, id)]; stopifnot(!anyNA(W2$id))
say(sprintf("CHECK: the walking step's stop nearest by car from the facility = this choice for %d of 766 facilities, at the same drive (to 0.1 m) for %d; back to the facility: the same stop %d, the same drive %d",
            sum(W2$stop_car_to == R$stop_to), sum(abs(W2$stop_car_to_m - R$stop_to_m) < 0.1), sum(W2$stop_car_from == R$stop_from), sum(abs(W2$stop_car_from_m - R$stop_from_m) < 0.1)))

# ---- the walk: the main run's own last stop and entrance on foot at each facility
EBW <- unique(as.data.table(readRDS(F_TR1)$trips)[!is.na(eb), .(clinic = as.character(clinic), eb, eb_m, ee, ee_m)]); invisible(gc())
stopifnot(nrow(EBW) == 766L, !anyDuplicated(EBW$clinic)); EBW <- EBW[match(R$id, clinic)]; stopifnot(!anyNA(EBW$clinic), !anyNA(EBW$eb_m), !anyNA(EBW$ee_m))
say(sprintf("WALK: facilities 766, every one with a walk to its last stop and entrance; the last stop on foot = the walking step's plain nearest on foot for %d (the other %d: the nearest is a stop at which no trip can usefully end); the stop nearest on foot is also the one nearest by the drive from the facility for %d",
            sum(EBW$eb == W2$stop_foot), sum(EBW$eb != W2$stop_foot), sum(EBW$eb == R$stop_to)))
WALK <- rbind(data.frame(id = R$id, type = "bus stop", walk_km = EBW$eb_m / 1000), data.frame(id = R$id, type = "metro station", walk_km = EBW$ee_m / 1000))

# ---- the earlier version's figure code on these data: its tables, panel functions and themes (and its own figures, not kept)
FG <- facility_groups()
GROUPS <- data.frame(id = FG$id, with_dental_services = "Yes", private_or_public = FG$sector, type_with_dental = FG$subtype, new_region = FG$region,
                  stringsAsFactors = FALSE)
stopifnot(nrow(GROUPS) == 766L, setequal(GROUPS$id, R$id))
cwn <- data.frame(GROUPS[match(R$id, GROUPS$id), c("id", "with_dental_services", "private_or_public", "type_with_dental", "new_region")],
                        nearest_bus_m = R$stop_to_line_m, nearest_metro_m = R$station_to_line_m, stringsAsFactors = FALSE)
fac <- rbind(data.frame(id = R$id, type = "bus stop", net_km_c2s = R$stop_to_m / 1000, net_km_s2c = R$stop_from_m / 1000),
                   data.frame(id = R$id, type = "metro station", net_km_c2s = R$station_to_m / 1000, net_km_s2c = R$station_from_m / 1000))
t0 <- Sys.time(); EA <- facility_figure_parts(fac, cwn)
say(sprintf("the earlier version's figure code run in %.0f s (its own figures drawn into a temporary folder)", as.numeric(Sys.time() - t0, units = "secs")))

# ---- the walk joined to the two tables: the violins' (df_final) and the cumulative curves' (net_joined)
dfv <- EA$df_final %>% left_join(WALK, by = c("id", "type")); stopifnot(nrow(dfv) == nrow(EA$df_final), nrow(dfv) == 1532L, !anyNA(dfv$walk_km))
njw <- EA$net_joined %>% left_join(WALK, by = c("id", "type")); stopifnot(nrow(njw) == nrow(EA$net_joined), !anyNA(njw$walk_km))
say(sprintf("the figures' table: %d rows (766 facilities x bus stop and metro station); missing: road to the facility %d, road from it %d, walk %d",
            nrow(dfv), sum(is.na(dfv$dist_s2c)), sum(is.na(dfv$dist_c2s)), sum(is.na(dfv$walk_km))))

ARW <- "→"
ROW_T <- c(to = paste0("Nearest Transit ", ARW, " Facility"), from = paste0("Facility ", ARW, " Nearest Transit"), walk = "Walk, Either Direction")
ROW_COL <- c(to = "dist_s2c", from = "dist_c2s", walk = "walk_km")
ROW_DIR <- c(to = "Nearest Transit -> Facility", from = "Facility -> Nearest Transit", walk = "Walk")
VIO_Y <- c(to = "Road network distance (km)", from = "Road network distance (km)", walk = "Walking network distance (km)")
CUM_X <- c(to = "Road network distance threshold (km)", from = "Road network distance threshold (km)", walk = "Walking network distance threshold (km)")

# violins (Figures 11 and 13): the earlier version's make_plot_net for every panel
violin_fig <- function(spec, title) {
  P <- list()
  for (r in names(ROW_T)) for (k in 1:2) {
    s <- spec[[k]]
    p <- EA$make_plot_net(s$data, s$grp, s$lvls, ROW_COL[[r]], s$ymax, paste0(s$name, ": ", ROW_T[[r]]), s$xlab) + ylab(if (k == 1) VIO_Y[[r]] else NULL)
    if (r != "walk") p <- p + theme(axis.text.x = element_blank(), axis.ticks.x = element_blank(), axis.title.x = element_blank())
    P[[length(P) + 1L]] <- p }
  wrap_plots(P, ncol = 2, byrow = TRUE) + plot_annotation(title = title, subtitle = EA$sub_text, tag_levels = "A", theme = EA$annot_theme) }
dv_prv <- filter(dfv, private_or_public == "Private"); dv_pub <- filter(dfv, private_or_public == "Public")
FIG_11 <- violin_fig(list(list(data = dfv, grp = "private_or_public", lvls = EA$sec_lvls, ymax = 6, name = "By Sector", xlab = "Sector"),
                          list(data = dfv, grp = "new_region", lvls = EA$reg_lvls, ymax = 8, name = "By Region", xlab = "Region")),
                     "Actual Directional Road Network and Walking Network Distance\nby Sector and Region")
FIG_13 <- violin_fig(list(list(data = dv_prv, grp = "type_with_dental", lvls = EA$prv_lvls, ymax = 6, name = "By Private Subtype", xlab = "Subtype"),
                          list(data = dv_pub, grp = "type_with_dental", lvls = EA$pub_lvls, ymax = 8, name = "By Public Subtype", xlab = "Subtype")),
                     "Actual Directional Road Network and Walking Network Distance\nby Sector Subtypes")

# cumulative curves (Figures 12 and 14): the earlier version's calc_cumulative and get_net_data, its panel style (cumul_theme, legend_override)
walk_cum <- function(grp_col, strat, lv) {
  d <- bind_rows(EA$calc_cumulative(filter(njw, Transit_Type == "Bus"), grp_col, "walk_km") %>% mutate(Transit = "Bus", Direction = "Walk"),
                 EA$calc_cumulative(filter(njw, Transit_Type == "Metro"), grp_col, "walk_km") %>% mutate(Transit = "Metro", Direction = "Walk")) %>% mutate(Stratum = strat)
  d$Group <- factor(d$Group, levels = lv); d %>% filter(Group %in% lv) }
CUM <- list(sec = bind_rows(EA$df_net_sec, walk_cum("private_or_public", "Sector", EA$sec_lvls)),
            reg = bind_rows(EA$df_net_reg, walk_cum("new_region", "Region", EA$reg_lvls)),
            prv = bind_rows(EA$df_net_prv, walk_cum("type_with_dental", "Private", EA$prv_lvls)),
            pub = bind_rows(EA$df_net_pub, walk_cum("type_with_dental", "Public", EA$pub_lvls)))
cum_panel <- function(data, title, xlab, left, ctitle) {
  lbls <- EA$get_labels(data)
  p <- ggplot(data, aes(x = Threshold, y = Percentage, color = Group, linetype = Transit, shape = Transit)) +
    geom_line(linewidth = 1) + geom_point(size = 6) +
    scale_y_continuous(labels = percent_format(accuracy = 1), limits = c(0, 1)) +
    scale_x_continuous(breaks = seq(0.2, 1.0, 0.2)) +
    scale_color_viridis_d(option = "plasma", end = 0.9, labels = lbls) +
    labs(title = title, x = xlab, y = if (left) "Cumulative % of facilities\nwithin threshold" else NULL, color = ctitle) +
    EA$cumul_theme + theme(legend.box = "vertical")
  if (!left) p <- p + theme(axis.text.y = element_blank(), axis.ticks.y = element_blank())
  p }
cum_fig <- function(dl, dr, nl, nr, cl, cr, title) {
  P <- list()
  for (r in names(ROW_T)) {
    P[[length(P) + 1L]] <- cum_panel(filter(dl, Direction == ROW_DIR[[r]]), paste0(nl, ": ", ROW_T[[r]]), CUM_X[[r]], TRUE, cl)
    P[[length(P) + 1L]] <- cum_panel(filter(dr, Direction == ROW_DIR[[r]]), paste0(nr, ": ", ROW_T[[r]]), CUM_X[[r]], FALSE, cr) }
  wrap_plots(P, ncol = 2, byrow = TRUE, guides = "collect") +
    plot_annotation(title = title, tag_levels = "A", theme = EA$global_theme + theme(legend.position = "bottom", legend.box = "vertical")) & EA$legend_override }
FIG_12 <- cum_fig(CUM$sec, CUM$reg, "By Sector", "By Region", "Sector", "Region",
                  "Cumulative Actual Directional Road Network and Walking Network Distance\nbetween Facility and Nearest Transit by Sector & Region")
FIG_14 <- cum_fig(CUM$prv, CUM$pub, "By Private Subtype", "By Public Subtype", "Private subtype", "Public subtype",
                  "Cumulative Actual Directional Road Network and Walking Network Distance\nbetween Facility and Nearest Transit by Sector Subtypes")

# ---- sizes at print: the smallest text comes to TARGET pt from the smaller canvas; the larger text is held at these sizes (pt, printed),
# so that titles fit their panels; panel letters at the panel titles' size
TARGET <- 9
CAP <- list(fig_title = 12.5, fig_subtitle = 10, panel_title = 11, strip = 11, axis_title = 10, tag = 11)
tune <- function(fig, f) {
  k <- TARGET / MIN_PT[[f]]                                   # printed pt per canvas pt
  fig <- fig & theme(plot.title = element_text(size = CAP$panel_title / k), strip.text = element_text(size = CAP$strip / k),
                     axis.title = element_text(size = CAP$axis_title / k), plot.tag = element_text(size = CAP$tag / k, face = "bold"))
  fig$patches$annotation$theme <- fig$patches$annotation$theme +
    theme(plot.title = element_text(size = CAP$fig_title / k), plot.subtitle = element_text(size = CAP$fig_subtitle / k))
  if (f %in% c("13", "14")) for (i in seq_len(length(fig))) {     # the subtype panels' titles on two lines (one line is wider than the panel)
    t <- fig[[i]]$labels$title; if (!is.null(t)) fig[[i]] <- fig[[i]] + labs(title = sub(": ", ":\n", t, fixed = TRUE)) }
  if (f == "11") for (i in 5:6) fig[[i]] <- fig[[i]] + theme(axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5))   # five regions a facet: upright labels
  fig }
BOX <- c(7.9, 9.8)                                            # the page's figure box (in)
MIN_PT <- c("11" = 6 * ggplot2::.pt, "12" = 18, "13" = 6 * ggplot2::.pt, "14" = 18)   # the smallest text on the canvas (pt)
FIGS_NEW <- list("11" = FIG_11, "12" = FIG_12, "13" = FIG_13, "14" = FIG_14); for (f in names(FIGS_NEW)) FIGS_NEW[[f]] <- tune(FIGS_NEW[[f]], f)
SEED <- EA$SEED$figure_jitter                                 # the violins' jittered points: the same seed before each drawing
t0 <- Sys.time()
for (f in names(FIGS_NEW)) {
  sc <- TARGET / MIN_PT[[f]]; wh <- BOX / sc
  FT <- outp("figures", sprintf("Supplementary Appendix Figure %s.tiff", f))
  agg_tiff(FT, width = wh[1], height = wh[2], units = "in", res = 300, compression = "lzw", background = "white")
  set.seed(SEED); print(FIGS_NEW[[f]]); invisible(dev.off())
  say(sprintf("Figure %s: canvas %.2f x %.2f in, printed %.1f x %.1f in, so the smallest text prints at %.1f pt; MD5 %s", f, wh[1], wh[2], BOX[1], BOX[2], TARGET, md5_8(FT))) }
say(sprintf("drawn in %.0f s", as.numeric(Sys.time() - t0, units = "secs")))

# ---- the numbers behind the figures
num <- function(d, panel, grp) bind_rows(lapply(names(ROW_COL), function(r) d %>% group_by(Transit_Type, Group = as.character(.data[[grp]])) %>%
    summarise(n = n(), missing = sum(is.na(.data[[ROW_COL[[r]]]])), mean_km = mean(.data[[ROW_COL[[r]]]]), median_km = median(.data[[ROW_COL[[r]]]]),
              within_0.2 = mean(.data[[ROW_COL[[r]]]] <= 0.2), within_0.5 = mean(.data[[ROW_COL[[r]]]] <= 0.5), within_1.0 = mean(.data[[ROW_COL[[r]]]] <= 1.0), .groups = "drop") %>%
    mutate(measure = c(to = "road, transit to facility", from = "road, facility to transit", walk = "walk")[[r]]))) %>% mutate(panel = panel)
TAB <- bind_rows(num(dfv, "sector", "private_or_public"), num(dfv, "region", "new_region"), num(dv_prv, "private subtype", "type_with_dental"),
                 num(dv_pub, "public subtype", "type_with_dental")) %>% filter(!is.na(Group))
FO <- outp("facility_transit_distances_by_group.csv"); fwrite(TAB, FO)
cum05 <- bind_rows(lapply(CUM, function(d) d)) %>% filter(abs(Threshold - 0.5) < 1e-9) %>% mutate(Group = as.character(Group),
  measure = c("Nearest Transit -> Facility" = "road, transit to facility", "Facility -> Nearest Transit" = "road, facility to transit", "Walk" = "walk")[Direction])
pick <- function(k) { p <- c(Sector = "sector", Region = "region", Private = "private subtype", Public = "public subtype")[[cum05$Stratum[k]]]
  TAB$within_0.5[TAB$panel == p & TAB$Transit_Type == cum05$Transit[k] & TAB$Group == cum05$Group[k] & TAB$measure == cum05$measure[k]] }
say("CHECK: the cumulative figures' share within 0.5 km equals the table's for ", sum(vapply(seq_len(nrow(cum05)), function(k) isTRUE(all.equal(pick(k), cum05$Percentage[k], check.attributes = FALSE)), TRUE)), " of ", nrow(cum05), " lines (walk lines among them: ", sum(cum05$measure == "walk"), ")")
say("")
say("THE NUMBERS (mean, median, share within 0.5 km and 1 km): road, transit to facility | road, facility to transit | walk")
for (p in c("sector", "region", "private subtype", "public subtype")) for (tt in c("Bus", "Metro")) {
  z <- TAB[TAB$panel == p & TAB$Transit_Type == tt, ]
  for (g in unique(z$Group)) { y <- z[z$Group == g, ]; y <- y[match(c("road, transit to facility", "road, facility to transit", "walk"), y$measure), ]
    say(sprintf("  %s, %s, %s (n %d): mean %s km; median %s; within 0.5 km %s; within 1 km %s", p, tt, g, y$n[1], paste(sprintf("%.2f", y$mean_km), collapse = " | "),
        paste(sprintf("%.2f", y$median_km), collapse = " | "), paste(sprintf("%.0f%%", 100 * y$within_0.5), collapse = " | "), paste(sprintf("%.0f%%", 100 * y$within_1.0), collapse = " | "))) } }

# ---- the Results paragraph's patterns, by road (each direction) and on foot
say("")
say("THE RESULTS' PATTERNS (bus stops nearly four times closer than metro stations for both sectors; the best access in the Centre; the poorest bus access in the North and metro access in the West; private hospitals and public primary-care centres best; regardless of direction; and on foot)")
for (ms in c("road, transit to facility", "road, facility to transit", "walk")) {
  s <- TAB[TAB$panel == "sector" & TAB$measure == ms, ]
  for (g in c("Private", "Public")) say(sprintf("  %s, %s: metro mean / bus mean = %.2f / %.2f = %.1f times", ms, g, s$mean_km[s$Transit_Type == "Metro" & s$Group == g],
      s$mean_km[s$Transit_Type == "Bus" & s$Group == g], s$mean_km[s$Transit_Type == "Metro" & s$Group == g] / s$mean_km[s$Transit_Type == "Bus" & s$Group == g]))
  for (p in c("region", "private subtype", "public subtype")) for (tt in c("Bus", "Metro")) {
    r <- TAB[TAB$panel == p & TAB$measure == ms & TAB$Transit_Type == tt, ]; r <- r[order(r$mean_km), ]
    say(sprintf("  %s, %s, %s by mean (nearest first): %s; by median: %s", ms, tt, p, paste(sprintf("%s %.2f", r$Group, r$mean_km), collapse = ", "),
        paste(sprintf("%s %.2f", r$Group[order(r$median_km)], sort(r$median_km)), collapse = ", "))) } }
say("written: the four figures in ", dirname(outp("figures", "x")), " and ", FO)
