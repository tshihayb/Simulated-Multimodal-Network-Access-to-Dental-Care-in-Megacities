# Supplementary Appendix Figures 1, 2 and 10: the public transit network, the density of the dental facilities with the transit network,
# and the official classification of Riyadh's districts into five regions, drawn for the printed page of the appendix.
#
# This script cannot run from the deposited files alone: it needs the official district map of the Riyadh Region Municipality, which is
# not redistributed (README.md in this folder says how to obtain it and where to put it).
#
# How the figures are drawn:
#   - The districts are read from the official district map, and dissolved into the five regions for the outlines
#     (Code/records/maps/lib/maps_region_outlines.R: the map's slivers of land in no district join their region, for the drawing only).
#   - Figures 1 and 2 are drawn by the functions in Code/records/maps/lib/maps_transit_figures.R; Figure 10 by the region map block below.
#   - The appendix trims each figure of its white border and fits it, same shape, in a box at most 7.9 in wide and 9.75 in tall
#     (d80() below measures this). Each figure is first drawn at its default sizes; its smallest texts are then set so that they print at
#     TARGET pt, and the figure is drawn again until its trim no longer changes:
#       Figure 1:  the north arrow alone grows (its letter "N" prints at TARGET pt); every other text and the canvas (24 x 14 in) as drawn.
#       Figure 2:  the key and colour-bar labels, the scale-bar labels and the north arrows' letter print at TARGET pt, the key titles at
#                  9.5 pt and the two map titles at 10.5 pt; the keys, colour bar, scale bars and north arrows grow with their text; the
#                  north arrows move down the left edge, into the empty land west of the city's north (NA_DOWN2).
#       Figure 10: the district names print at TARGET pt; ggrepel (same seed and settings) places them again.
#
# Inputs:
#   - the official district map (not deposited): Data/official_district_map.geojson, or the file named by the environment variable
#     CDOE_DISTRICT_MAP; 190 districts with the properties "district" (English name) and "region" (Center, East, North, South or West)
#   - the dental facilities at their building centres: data record, points/facility_centres.csv
#   - the transit layers: data record, networks/transit/map_bus_rides.geojson, map_bus_stops.geojson, map_metro_tracks.geojson and
#     map_metro_stations.geojson (every ride along the line the model used).
# Outputs (output folder, maps/): Supplementary Appendix Figure 1.tiff, Supplementary Appendix Figure 2.tiff,
#   Supplementary Appendix Figure 10.tiff
# Run from the repository's top folder:  Rscript Code/records/maps/01_transit_and_region_maps.R [figures, default 1,2,10]
# About 2 minutes; one R process at a time is enough (it holds the two maps' layers in memory).
source("Code/paths.R")
a <- commandArgs(trailingOnly = TRUE)
FIGS <- if (length(a) >= 1 && nzchar(a[1])) as.integer(strsplit(a[1], ",")[[1]]) else c(1L, 2L, 10L); stopifnot(all(FIGS %in% c(1L, 2L, 10L)))
TARGET <- 8.1   # printed pt of the smallest texts (at least 8.0); 0.1 above 8 so that no rounding brings it below

suppressWarnings(suppressMessages({ library(sf); library(ggplot2); library(ggnewscale); library(ragg); library(ggspatial); library(dplyr)
  library(tibble); library(patchwork); library(ggrepel); library(viridisLite); library(stringr) }))
options(warn = 1, width = 200)
F_DIST <- need(Sys.getenv("CDOE_DISTRICT_MAP", dat("official_district_map.geojson")))
F_CEN <- need(drec("points", "facility_centres.csv"), "cf5353ce")
F_RIDES <- need(drec("networks", "transit", "map_bus_rides.geojson"), "95325757")
F_STOPS <- need(drec("networks", "transit", "map_bus_stops.geojson"), "17f6ef44")
F_TRACKS <- need(drec("networks", "transit", "map_metro_tracks.geojson"), "8d3b5451")
F_STATIONS <- need(drec("networks", "transit", "map_metro_stations.geojson"), "1a5c78b1")
LOGL <- character(0); say <- function(...) { m <- paste0(...); cat(m, "\n", sep = ""); LOGL <<- c(LOGL, m) }
md5 <- function(f) unname(tools::md5sum(f))
t00 <- Sys.time(); tm <- function() sprintf("[%5.1f min]", as.numeric(Sys.time() - t00, units = "mins")); f0 <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
say("official district map: ", F_DIST, ", MD5 ", md5(F_DIST),
    if (md5(F_DIST) == "03535068e0da44e1a5752c07029b2aed") " (the file used for the article)" else " (NOT the file used for the article: the figures may differ)")

# ---------------- the inputs ----------------
suppressMessages(sf::sf_use_s2(FALSE))                                    # outlines dissolved and layers drawn with sf's planar engine
dist <- st_read(F_DIST, quiet = TRUE) %>% rename(district_name_in_english = district, new_region = region)
stopifnot(nrow(dist) == 190, !anyNA(dist$new_region))
say("districts: ", nrow(dist), "; by region ", paste(names(table(dist$new_region)), table(dist$new_region), collapse = ", "))
cen <- read.csv(F_CEN, stringsAsFactors = FALSE)
gisdata <- st_as_sf(cen, coords = c("centre_lon", "centre_lat"), crs = 4326, remove = FALSE) %>% mutate(with_dental_services = "Yes", private_or_public = sector)
say("dental facilities at their building centres: ", nrow(gisdata), " (", paste(names(table(gisdata$sector)), table(gisdata$sector), collapse = ", "), ")")
bus_routes_rebuilt <- st_read(F_RIDES, quiet = TRUE)
bus_stops_network_sf <- st_read(F_STOPS, quiet = TRUE)
metro_tracks <- st_read(F_TRACKS, quiet = TRUE)
stations <- st_read(F_STATIONS, quiet = TRUE)
say("rides ", nrow(bus_routes_rebuilt), " (", paste(names(table(bus_routes_rebuilt$route_type)), table(bus_routes_rebuilt$route_type), collapse = ", "), "); stops ",
    nrow(bus_stops_network_sf), " (", paste(names(table(bus_stops_network_sf$route_type)), table(bus_stops_network_sf$route_type), collapse = ", "), "); metro track segments ",
    nrow(metro_tracks), "; station records ", nrow(stations))
# the districts dissolved into regions, every layer in the regions' coordinate reference system; the official map's slivers in no district
# join their region before the outlines are drawn (drawing only)
source(file.path(ROOT, "Code", "records", "maps", "lib", "maps_region_outlines.R"))
riyadh_merged_2 <- dist
riyadh_regions <- regions_without_slivers(riyadh_merged_2, say)
master_crs <- st_crs(riyadh_regions)
riyadh_merged_2 <- st_transform(riyadh_merged_2, master_crs); riyadh_regions <- st_transform(riyadh_regions, master_crs)
bus_routes_rebuilt <- st_transform(bus_routes_rebuilt, master_crs); bus_stops_network_sf <- st_transform(bus_stops_network_sf, master_crs)
metro_tracks <- st_transform(metro_tracks, master_crs); stations <- st_transform(stations, master_crs)
say("regions: ", paste(riyadh_regions$new_region, collapse = ", "), "; CRS ", master_crs$input)
suppressWarnings(suppressMessages({ library(magick); library(grid) }))

# ---------------- the drawing functions; while they run, ggsave() keeps the finished plot and its settings instead of writing it ----------------
CAP <- NULL
ggsave <- function(filename, plot, ...) { CAP <<- list(plot = plot, args = list(...)); invisible(filename) }
source(file.path(ROOT, "Code", "records", "maps", "lib", "maps_transit_figures.R"))   # fig_s1(), fig_s2()
gg_write <- function(cap, file, ...) do.call(ggplot2::ggsave, c(list(filename = file, plot = cap$plot), modifyList(cap$args, list(...))))
get_layers <- function(p) if (S7::S7_inherits(p)) p@layers else p$layers
set_layers <- function(p, L) { if (S7::S7_inherits(p)) p@layers <- L else p$layers <- L; p }
which_geom <- function(p, cl) which(vapply(get_layers(p), function(l) inherits(l$geom, cl), logical(1)))

# ---------------- measuring as the appendix does: trimmed of its white border, fitted in the box ----------------
BOX <- c(7.9, 9.75); PAD_IN <- 0.04
d80 <- function(f) {   # flattened on white; grey below 250 of 255 is content; 0.04 in of border kept; fitted, same shape, in the box
  img <- image_flatten(image_background(image_read(f)[1], "white")); inf <- image_info(img); W <- inf$width; H <- inf$height
  d <- image_data(image_convert(img, colorspace = "gray"), channels = "gray"); g <- matrix(as.integer(as.vector(unclass(d))), nrow = W, ncol = H); rm(d)
  k <- g < 250; rm(g); xs <- which(rowSums(k) > 0); ys <- which(colSums(k) > 0); rm(k); invisible(gc())
  dens <- suppressWarnings(as.numeric(strsplit(as.character(image_info(image_read(f)[1])$density), "x")[[1]][1])); if (!is.finite(dens) || dens < 50) dens <- 300
  p <- round(PAD_IN * dens); x0 <- max(0, min(xs) - 1 - p); x1 <- min(W, max(xs) + p); y0 <- max(0, min(ys) - 1 - p); y1 <- min(H, max(ys) + p)
  cw <- x1 - x0; ch <- y1 - y0; s <- min(BOX[1] / cw, BOX[2] / ch)
  list(img = image_crop(img, geometry_area(cw, ch, x0, y0)), W = W, H = H, x0 = x0, x1 = x1, y0 = y0, y1 = y1, dens = dens,
       tw = cw / dens, th = ch / dens, pw = cw * s, ph = ch * s, scale = (cw * s) / (cw / dens))
}
default_trim <- function(cap, n) {   # the figure drawn at its default sizes on its default canvas, measured as the appendix does
  tmp <- file.path(tempdir(), sprintf("fig%s_default_sizes.tiff", n)); gg_write(cap, tmp); tr <- d80(tmp); unlink(tmp); tr
}
txt_table <- function(TX, s_old, s_new) {
  TX$printed_before <- round(TX$canvas_before * s_old, 2); TX$printed_after <- round(TX$canvas_after * s_new, 2)
  TX$canvas_before <- round(TX$canvas_before, 2); TX$canvas_after <- round(TX$canvas_after, 2)
  say("texts (pt; on the canvas and printed, at the default sizes and at print size):"); for (r in capture.output(print(TX, row.names = FALSE, right = FALSE))) say("  ", r)
  say(sprintf("smallest text at print: default sizes %.2f pt (%s), print size %.2f pt (%s)", min(TX$printed_before), TX$text[which.min(TX$printed_before)],
              min(TX$printed_after), TX$text[which.min(TX$printed_after)]))
  stopifnot(min(TX$printed_after) >= 8.0); TX
}
f_out <- function(n) outp("maps", sprintf("Supplementary Appendix Figure %s.tiff", n))
canvas_line <- function(tr, tro, n) {
  inf <- image_info(image_read(f_out(n)))
  say(sprintf("Figure %s: %d x %d px, %s, alpha %s, density %s; trimmed %.3f x %.3f in, so it prints %.3f x %.3f in in the 7.9 x 9.75 in box (scale %.4f printed in per drawn in)",
              n, inf$width, inf$height, inf$colorspace, inf$matte, inf$density, tr$tw, tr$th, tr$pw, tr$ph, tr$scale))
  say(sprintf("at the default sizes: trimmed %.3f x %.3f in, prints %.3f x %.3f in (scale %.4f)", tro$tw, tro$th, tro$pw, tro$ph, tro$scale))
}

# ---------------- Appendix Figure 1: the north arrow alone grows ----------------
fig1 <- function(f_na) {   # f_na: the north arrow's growth (1 = the default: 1.2 cm, 0.3 cm from the map's corner, its "N" 10 pt, lines 1)
  fig_s1(metro_tracks, "(kept, not written)"); p <- CAP$plot; L <- get_layers(p); k <- which_geom(p, "GeomNorthArrow"); stopifnot(length(k) == 1L)
  gp <- L[[k]]$geom_params; stopifnot(identical(gp$height, unit(1.2, "cm")), identical(gp$width, unit(1.2, "cm")), identical(gp$pad_x, unit(0.3, "cm")), identical(gp$pad_y, unit(0.3, "cm")))
  L[[k]] <- annotation_north_arrow(location = "tl", which_north = "true", height = unit(1.2 * f_na, "cm"), width = unit(1.2 * f_na, "cm"),
                                   pad_x = unit(0.3 * f_na, "cm"), pad_y = unit(0.3 * f_na, "cm"), style = north_arrow_fancy_orienteering(text_size = 10 * f_na, line_width = f_na))
  list(plot = set_layers(p, L), args = CAP$args)
}
if (1L %in% FIGS) {
  fo <- f_out("1")
  tro <- default_trim(fig1(1), "1"); s_old <- tro$scale
  f_na <- TARGET / (10 * s_old)                                 # the "N" printed at TARGET pt if the trim is unchanged
  gg_write(fig1(f_na), fo); tr <- d80(fo)
  if (abs(tr$scale / s_old - 1) > 1e-9) { say(sprintf("the trim changed (scale %.4f -> %.4f): drawn again", s_old, tr$scale)); f_na <- TARGET / (10 * tr$scale); gg_write(fig1(f_na), fo); tr <- d80(fo) }
  canvas_line(tr, tro, "1")
  say(sprintf("north arrow: grown by %.4f: 1.2 -> %.3f cm high and wide, 0.3 -> %.3f cm from the map's top-left corner, line width 1 -> %.3f, its N 10 -> %.2f pt",
              f_na, 1.2 * f_na, 0.3 * f_na, f_na, 10 * f_na))
  TX <- data.frame(text = c("figure title", "key titles (Metro Line, Bus Route)", "key labels (1 to 6, Rapid Transit, Standard)", "scale-bar label (20 km)", "north arrow's N"),
                   canvas_before = c(32, 22, 18, 1.2 * 12, 10), canvas_after = c(32, 22, 18, 1.2 * 12, 10 * f_na))
  txt_table(TX, s_old, tr$scale)
  rm(tr, tro); invisible(gc())
  say(tm(), " wrote ", fo, ", MD5 ", md5(fo))
}

# ---------------- Appendix Figure 2: every text to its target; keys, colour bar, scale bars and north arrows grow with their text ----------------
DEFAULT2 <- list(title = 36, strip = 30, legend_title = 24, legend_text = 20, f_key = 1, f_sb = 1, f_na = 1, na_down = NA_real_)
NA_DOWN2 <- 0.22   # the north arrow's top, as a share of the map's height down from its top: grown, in the corner it would cover the corner of the
                   # city's north-west arm, so it sits lower on the left edge, in the empty land west of the city's north
fig2 <- function(z) {   # z: canvas sizes and growth factors; DEFAULT2 gives the figure at its default sizes
  fig_s2(metro_tracks, "(kept, not written)"); p <- CAP$plot; L <- get_layers(p)
  ks <- which_geom(p, "GeomScaleBar"); kn <- which_geom(p, "GeomNorthArrow"); stopifnot(length(ks) == 1L, length(kn) == 1L)
  gs <- L[[ks]]$geom_params; gn <- L[[kn]]$geom_params
  stopifnot(isTRUE(gs$text_cex == 1.5), identical(gs$pad_x, unit(0.5, "cm")), identical(gs$pad_y, unit(0.5, "cm")), identical(gs$height, unit(0.25, "cm")),
            identical(gs$text_pad, unit(0.15, "cm")), isTRUE(gs$line_width == 1), identical(gn$height, unit(1.2, "cm")), identical(gn$pad_x, unit(0.2, "cm")), identical(gn$pad_y, unit(0.2, "cm")))
  fs <- z$f_sb; fn <- z$f_na; fk <- z$f_key
  L[[ks]] <- annotation_scale(location = "bl", width_hint = 0.2, style = "ticks", text_cex = 1.5 * fs, pad_x = unit(0.5 * fs, "cm"), pad_y = unit(0.5 * fs, "cm"),
                              height = unit(0.25 * fs, "cm"), text_pad = unit(0.15 * fs, "cm"), line_width = fs)
  L[[kn]] <- annotation_north_arrow(location = "tl", which_north = "true", height = unit(1.2 * fn, "cm"), width = unit(1.2 * fn, "cm"), pad_x = unit(0.2 * fn, "cm"),
                                    pad_y = if (is.na(z$na_down)) unit(0.2 * fn, "cm") else unit(z$na_down, "npc"),
                                    style = north_arrow_fancy_orienteering(text_size = 10 * fn, line_width = fn))
  p <- set_layers(p, L); nb <- 0L
  for (sc in p$scales$scales) if (inherits(sc$guide, "Guide")) {    # (fresh objects at each call: changed in place)
    g <- sc$guide; pr <- g$params
    if (inherits(g, "GuideColourbar")) {
      stopifnot(identical(pr$theme$legend.key.width, unit(8, "cm")), identical(pr$theme$legend.key.height, unit(0.6, "cm")))
      pr$theme <- pr$theme + theme(legend.key.width = unit(8 * fk, "cm"), legend.key.height = unit(0.6 * fk, "cm"))
    } else {
      stopifnot(inherits(g, "GuideLegend"), all(c("linewidth", "size") %in% names(pr$override.aes)))
      pr$override.aes$linewidth <- pr$override.aes$linewidth * fk; pr$override.aes$size <- pr$override.aes$size * fk
    }
    g$params <- pr; nb <- nb + 1L
  }
  stopifnot(nb == 3L)
  ks_x <- calc_element("legend.key.spacing.x", complete_theme(p$theme)); ks_y <- calc_element("legend.key.spacing.y", complete_theme(p$theme))
  p <- p + theme(plot.title = element_text(size = z$title), strip.text = element_text(size = z$strip), legend.title = element_text(size = z$legend_title),
                 legend.text = element_text(size = z$legend_text), legend.key.size = unit(1.5 * fk, "cm"), legend.spacing.x = unit(0.5 * fk, "cm"),
                 legend.key.spacing.x = ks_x * fk, legend.key.spacing.y = ks_y * fk)
  stopifnot(unitType(ks_x) == "points", unitType(ks_y) == "points")
  list(plot = p, args = CAP$args, key_spacing = c(as.numeric(ks_x), as.numeric(ks_y)))
}
if (2L %in% FIGS) {
  fo <- f_out("2")
  tro <- default_trim(fig2(DEFAULT2), "2"); s <- tro$scale
  P2 <- c(small = TARGET, key_title = 9.5, map_title = 10.5)    # printed pt; the figure's title is kept (36 pt, printed about 12)
  z2 <- function(s) list(title = 36, strip = P2[["map_title"]] / s, legend_title = P2[["key_title"]] / s, legend_text = P2[["small"]] / s,
                         f_key = (P2[["small"]] / s) / 20, f_sb = (P2[["small"]] / s) / 18, f_na = (P2[["small"]] / s) / 10, na_down = NA_DOWN2)
  for (pass in 1:3) {
    z <- z2(s); gg_write(fig2(z), fo); tr <- d80(fo)
    say(sprintf("pass %d: sizes set for scale %.4f; the drawn figure trims to %.3f x %.3f in, scale %.4f", pass, s, tr$tw, tr$th, tr$scale))
    if (abs(tr$scale / s - 1) < 1e-9) break
    s <- tr$scale
  }
  stopifnot(abs(tr$scale / s - 1) < 1e-9)
  canvas_line(tr, tro, "2")
  ksp <- fig2(z)$key_spacing
  say(sprintf("keys grown by %.4f (key size 1.5 -> %.3f cm; colour bar 8 x 0.6 -> %.3f x %.3f cm; key lines 2 and 1 -> %.3f and %.3f, points 8 and 6 -> %.3f and %.3f; space between keys %.1f -> %.2f pt, between the keys 0.5 -> %.3f cm)",
              z$f_key, 1.5 * z$f_key, 8 * z$f_key, 0.6 * z$f_key, 2 * z$f_key, 1 * z$f_key, 8 * z$f_key, 6 * z$f_key, ksp[1], ksp[1] * z$f_key, 0.5 * z$f_key))
  say(sprintf("scale bars grown by %.4f (label 18 -> %.2f pt; tick height 0.25 -> %.3f cm; lines 1 -> %.3f; pads 0.5 -> %.3f cm); bar length (0.2 of the map's width) as before",
              z$f_sb, 18 * z$f_sb, 0.25 * z$f_sb, z$f_sb, 0.5 * z$f_sb))
  say(sprintf("north arrows grown by %.4f (1.2 -> %.3f cm; N 10 -> %.2f pt; lines 1 -> %.3f; 0.2 -> %.3f cm from the map's left edge); top %.2f of the map's height down the left edge",
              z$f_na, 1.2 * z$f_na, 10 * z$f_na, z$f_na, 0.2 * z$f_na, NA_DOWN2))
  TX <- data.frame(text = c("figure title", "map titles (Private, Public)", "key titles (Facility Density, Metro Line, Bus Route)", "key labels (1 to 6, Rapid Transit, Standard)",
                            "colour-bar labels (5 to 25)", "scale-bar labels (20 km)", "north arrows' N"),
                   canvas_before = c(36, 30, 24, 20, 20, 18, 10), canvas_after = c(z$title, z$strip, z$legend_title, z$legend_text, z$legend_text, 18 * z$f_sb, 10 * z$f_na))
  txt_table(TX, tro$scale, tr$scale)
  rm(tr, tro); invisible(gc())
  say(tm(), " wrote ", fo, ", MD5 ", md5(fo))
}

# ---------------- Appendix Figure 10: the region map; the district names grow and ggrepel (same seed and settings) places them again ----------------
if (10L %in% FIGS) {
  fo <- f_out("10")
  local({
    suppressMessages(sf::sf_use_s2(TRUE))                                 # areas and label points on the sphere
    LV <- c("North", "East", "Center", "West", "South"); AIR <- "King Khalid International Airport"
    d <- st_read(F_DIST, quiet = TRUE) %>% rename(district_name_in_english = district, new_region = region) %>% st_make_valid() %>% mutate(new_region = factor(new_region, levels = LV))
    regs <- regions_without_slivers(d, say) %>% mutate(new_region = factor(new_region, levels = LV)) %>% arrange(new_region)
    cols <- setNames(viridis(5, option = "mako", begin = 0.12, end = 0.9), LV)
    ar <- as.numeric(st_area(d$geometry))
    dl <- d %>% st_point_on_surface() %>% cbind(st_coordinates(.)) %>% mutate(area = ar, wn = str_wrap(district_name_in_english, 12))
    dlab <- dl %>% filter(area >= quantile(ar, 0.5, na.rm = TRUE) | district_name_in_english %in% c(AIR, "Sedrah")) %>%
      mutate(wn = ifelse(district_name_in_english == AIR, "King Khalid\nIntl. Airport", wn))
    rl <- regs %>% st_point_on_surface() %>% cbind(st_coordinates(.)) %>% mutate(lab = ifelse(as.character(new_region) == "Center", "CENTRE", toupper(as.character(new_region))))
    say("region map: ", nrow(d), " districts, ", nrow(dlab), " labelled (the larger half by area, plus the airport and Sedrah); region areas km2: ",
        paste(sprintf("%s %.0f", regs$new_region, as.numeric(st_area(regs)) / 1e6), collapse = ", "))
    p <- ggplot() +
      geom_sf(data = regs, aes(fill = new_region), color = NA, alpha = 0.5) +
      geom_sf(data = d, fill = NA, color = "grey30", linewidth = 0.22) +
      geom_sf(data = regs, fill = NA, color = "grey20", linewidth = 0.7) +
      ggrepel::geom_text_repel(data = dlab, aes(X, Y, label = wn), size = 2.4, color = "grey15", box.padding = 0.32,
                               point.padding = 0.2, max.overlaps = Inf, min.segment.length = 0, segment.color = "grey55", segment.size = 0.2, seed = 1, lineheight = 0.85,
                               max.time = 120, max.iter = 10000) +   # every iteration run, so every run draws the same labels
      geom_text(data = rl, aes(X, Y, label = lab), color = "grey25", size = 7, fontface = "bold", alpha = 0.55) +
      scale_fill_manual(values = cols, guide = "none") + coord_sf(expand = FALSE, datum = NA) +
      theme_void(base_size = 14) + theme(plot.background = element_rect(fill = "white", color = NA), plot.margin = margin(6, 6, 6, 6))
    ggsave("(kept, not written)", p, width = 9, height = 9.4, dpi = 300, bg = "white", compression = "lzw")
    say(tm(), " region map drawn") })
  suppressMessages(sf::sf_use_s2(FALSE))
  p10 <- CAP$plot; a10 <- CAP$args; k <- which_geom(p10, "GeomTextRepel"); kt <- which_geom(p10, "GeomText"); stopifnot(length(k) == 1L, length(kt) == 1L)
  lr <- get_layers(p10)[[k]]; stopifnot(isTRUE(lr$aes_params$size == 2.4), isTRUE(get_layers(p10)[[kt]]$aes_params$size == 7), isTRUE(lr$geom_params$seed == 1),
                                        isTRUE(lr$geom_params$max.time == 120), isTRUE(lr$geom_params$max.iter == 10000))
  labs0 <- lr$data$wn; say(sprintf("district names: %d labelled (the larger half by area, plus the airport and Sedrah)", length(labs0)))
  tro <- default_trim(list(plot = p10, args = a10), "10"); s <- tro$scale
  for (pass in 1:3) {
    sz <- TARGET / s / .pt; lr$aes_params$size <- sz       # (the layer is an environment: changed in place, inside p10)
    gg_write(list(plot = p10, args = a10), fo); tr <- d80(fo)
    say(sprintf("pass %d: district names %.3f mm (%.2f pt on the canvas) for scale %.4f; the drawn figure trims to %.3f x %.3f in, scale %.4f", pass, sz, sz * .pt, s, tr$tw, tr$th, tr$scale))
    if (abs(tr$scale / s - 1) < 1e-9) break
    s <- tr$scale
  }
  stopifnot(abs(tr$scale / s - 1) < 1e-9, identical(get_layers(p10)[[k]]$data$wn, labs0))
  canvas_line(tr, tro, "10")
  TX <- data.frame(text = c("region names (NORTH, EAST, CENTRE, WEST, SOUTH)", "district names (95)"), canvas_before = c(7 * .pt, 2.4 * .pt), canvas_after = c(7 * .pt, sz * .pt))
  txt_table(TX, tro$scale, tr$scale)
  rm(tr, tro); invisible(gc())
  say(tm(), " wrote ", fo, ", MD5 ", md5(fo))
}
