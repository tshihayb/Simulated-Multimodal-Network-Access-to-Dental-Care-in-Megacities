# maps_network_figure.R: the parts of Supplementary Appendix Figure 3 (the road network, with close-ups of the walking network) that
# Code/records/maps/03_network_figure.R uses.
#
# road_classes_and_clip(roads_sf, riyadh_merged_2): the road layer in the districts' coordinate reference system, with its road class from
#   the OpenStreetMap highway tag (motorway, trunk, primary, secondary, tertiary, minor, service), keeping the pieces that touch the city
#   (the union of the official districts) and cutting those that cross its boundary. Check: cutting 2,000 random pieces that lie wholly
#   inside the city leaves them as they are (same coordinates).
# The rest draws the figure: the colours, the groups of walking lines, the road layer (roads_layers), the map theme, the key (KEYS,
#   key_rows, key_panel), the three close-ups (CU, bb_of, closeup) and their boxes on the city map (city_boxes). These functions read
#   objects of the calling script's workspace: R_city (the roads combined by class), RL and RCo (the roads as single lines and their
#   coordinates), walk_sf and WCo (the walking lines, with their group grp, and their coordinates), ent (the metro entrance doors) and
#   say() (a progress line); the caller loads sf, dplyr, tibble, ggplot2 and ggspatial and defines f0() and tm().

road_classes_and_clip <- function(roads_sf, riyadh_merged_2) {
  RM_WHOLE <- riyadh_merged_2
  target_crs <- st_crs(riyadh_merged_2); roads_sf <- roads_sf %>% st_transform(target_crs)
  if ("highway" %in% names(roads_sf)) {                                   # the road classes
    roads_sf <- roads_sf %>%
      mutate(highway = tolower(trimws(as.character(highway)))) %>%
      mutate(highway = sub(";.*$", "", highway)) %>%
      filter(highway %in% c("motorway", "trunk", "primary", "secondary", "tertiary", "motorway_link", "trunk_link", "primary_link", "secondary_link", "tertiary_link",
                            "residential", "service", "unclassified", "living_street")) %>%
      mutate(road_class = case_when(highway %in% c("motorway", "motorway_link") ~ "motorway", highway %in% c("trunk", "trunk_link") ~ "trunk",
                                    highway %in% c("primary", "primary_link") ~ "primary", highway %in% c("secondary", "secondary_link") ~ "secondary",
                                    highway %in% c("tertiary", "tertiary_link") ~ "tertiary", highway %in% c("residential", "unclassified", "living_street") ~ "minor",
                                    highway %in% c("service") ~ "service", TRUE ~ "minor"))
  } else roads_sf$road_class <- "road"
  riyadh_boundary <- RM_WHOLE %>% sf::st_make_valid() %>% sf::st_union() %>% sf::st_transform(sf::st_crs(roads_sf))   # the city boundary
  keep_idx <- sf::st_intersects(roads_sf, riyadh_boundary, sparse = FALSE)[, 1]
  roads_sf <- roads_sf[keep_idx, , drop = FALSE]
  # every kept piece is cut at the boundary; the pieces lying wholly inside are kept as they are and only the others are intersected (the
  # order of the pieces is kept). Check: the intersection of 2,000 random inside pieces equals the piece itself (same coordinates).
  roads_sf$.ord <- seq_len(nrow(roads_sf)); inside <- lengths(sf::st_within(roads_sf, riyadh_boundary)) > 0
  set.seed(181026); smp <- sample(which(inside), min(2000, sum(inside))); chk <- sf::st_intersection(roads_sf[smp, ], riyadh_boundary)
  same_geom <- nrow(chk) == length(smp) && all(mapply(function(a, b) identical(sf::st_coordinates(a)[, 1:2], sf::st_coordinates(b)[, 1:2]), sf::st_geometry(chk), sf::st_geometry(roads_sf[smp, ])))
  cat(sprintf("%s pieces inside the boundary %s, crossing it %s; CHECK intersection of 2,000 inside pieces = the pieces (same coordinates): %s\n", tm(), f0(sum(inside)), f0(sum(!inside)), same_geom))
  stopifnot(same_geom)
  roads_sf <- rbind(roads_sf[inside, ], sf::st_intersection(roads_sf[!inside, ], riyadh_boundary)); roads_sf <- roads_sf[order(roads_sf$.ord), ]; roads_sf$.ord <- NULL
  cat(sprintf("%s road layer clipped to the city boundary: %s features\n", tm(), f0(nrow(roads_sf))))
  roads_sf
}

C1 <- "#0D0887"; C3 <- "#BF3984"; YEL <- "#FCCE25"; EDGE <- "grey15"                      # plasma(3, end = 0.9), as the article's figures; yellow with a dark edge

# ---------------- the walking lines in six groups ----------------
GRP <- c("pavement" = "pave", "pavement added by hand" = "pave", "join between pavements or paths" = "pave",
         "join of a drawn walk or a metro entrance to a pavement or path" = "pave",
         "pavement usable only to start or end a walk" = "pave_end", "crossing" = "cross", "crossing drawn by hand" = "cross",
         "path mapped for walkers" = "path", "walk drawn at a rapid-bus station" = "path",
         "walk drawn outside a metro station or along a transfer walk" = "path", "link drawn across a gap to cut-off walkways" = "path",
         "walk inside a metro station" = "station", "drawn access road (walkable)" = "drawn",
         "drawn link between drawn access roads" = "path")
comb <- function(x, by) x %>% group_by(across(all_of(by))) %>% summarise(do_union = FALSE, .groups = "drop")   # one multi-line per group: faster drawing

# ---------------- the road layer ----------------
RW <- c(motorway = 0.6, trunk = 0.45, primary = 0.35, secondary = 0.25, tertiary = 0.20, minor = 0.15, service = 0.10, road = 0.10)
RC <- c(motorway = "grey0", trunk = "grey15", primary = "grey30", secondary = "grey45", tertiary = "grey60", minor = "grey75", service = "grey90", road = "grey90")
roads_layers <- function(k = 1) list(geom_sf(data = R_city, aes(linewidth = road_class, color = road_class), show.legend = FALSE),
  scale_linewidth_manual(values = RW * k, guide = "none"), scale_color_manual(values = RC, guide = "none"))
base_theme <- function(title_size = 36) list(coord_sf(expand = FALSE), theme_minimal(base_size = 18, base_family = "serif"),
  theme(plot.background = element_rect(fill = "white", color = NA), panel.background = element_rect(fill = "white", color = NA), panel.border = element_blank(),
        panel.grid = element_blank(), axis.text = element_blank(), axis.ticks = element_blank(), axis.title = element_blank(),
        plot.title = element_text(size = title_size, face = "bold", hjust = 0.5, margin = margin(b = 20)), legend.position = "none", plot.margin = margin(10, 10, 10, 10)))

# ---------------- the key (drawn by hand, so that yellow keeps its dark edge) ----------------
KEYS <- list(
  road = list(lab = "Road (centre line, width by class)", draw = function(y) annotate("segment", x = 0.2, xend = 1.4, y = y, yend = y, colour = "grey82", linewidth = 1.4)),
  pave = list(lab = "Pavement", draw = function(y) annotate("segment", x = 0.2, xend = 1.4, y = y, yend = y, colour = C1, linewidth = 0.6)),
  pave_end = list(lab = "Pavement of a private street\n(a walk may only start or end there)",
                  draw = function(y) annotate("segment", x = 0.2, xend = 1.4, y = y, yend = y, colour = alpha(C1, 0.40), linewidth = 0.6, linetype = "22")),
  cross = list(lab = "Crossing", draw = function(y) list(annotate("segment", x = 0.2, xend = 1.4, y = y, yend = y, colour = EDGE, linewidth = 1.6),
                                                     annotate("segment", x = 0.2, xend = 1.4, y = y, yend = y, colour = YEL, linewidth = 0.9))),
  path = list(lab = "Map path, drawn walkway or link", draw = function(y) annotate("segment", x = 0.2, xend = 1.4, y = y, yend = y, colour = C3, linewidth = 0.9)),
  station = list(lab = "Walk inside a metro station", draw = function(y) annotate("segment", x = 0.2, xend = 1.4, y = y, yend = y, colour = "grey30", linewidth = 0.6, linetype = "13")),
  entrance = list(lab = "Metro entrance", draw = function(y) annotate("point", x = 0.8, y = y, shape = 21, fill = "white", colour = "black", size = 3.2, stroke = 0.8)))
key_rows <- function(rows) {   # each row's height (1 a line, 1.5 for two lines; a heading after the first row gets 0.3 above it) and centre
  hd <- startsWith(rows, "#"); nl <- ifelse(hd, 1, sapply(rows, function(r) if (startsWith(r, "#")) 1 else lengths(strsplit(KEYS[[r]]$lab, "\n", fixed = TRUE))))
  pad <- ifelse(hd & seq_along(rows) > 1, 0.3, 0); h <- 1 + 0.5 * (nl - 1) + pad; tot <- sum(h)
  list(y = tot - cumsum(c(0, head(h, -1))) - pad - (h - pad) / 2, tot = tot)
}
key_panel <- function(rows, size = 4.6) {   # rows: key names, or headings written as "#Heading"
  n <- length(rows); kr <- key_rows(rows); ys <- kr$y; p <- ggplot() + xlim(0, 10) + ylim(-0.1, kr$tot + 0.1)
  for (i in seq_len(n)) {
    r <- rows[i]
    if (startsWith(r, "#")) p <- p + annotate("text", x = 0.2, y = ys[i], label = substring(r, 2), hjust = 0, family = "serif", fontface = "bold", size = size)
    else p <- p + KEYS[[r]]$draw(ys[i]) + annotate("text", x = 1.7, y = ys[i], label = KEYS[[r]]$lab, hjust = 0, family = "serif", size = size)
  }
  p + theme_void() + theme(plot.background = element_rect(fill = "white", colour = NA))
}

# ---------------- the close-ups (public places with a metro station) ----------------
KX <- 111320 * cos(24.7 * pi / 180); KY <- 110540                       # metres per degree of longitude and of latitude near Riyadh
CU <- tibble(n = 1:3, lab = c("1  National Museum: paths along the museum park", "2  Al Malaz: a residential grid by a metro station", "3  STC: where two motorways meet"),
             lat = c(24.6461, 24.6611, 24.7268), lon = c(46.7143, 46.7451, 46.6669), w = 2400, h = 1050, side = c("left", "right", "left"))
bb_of <- function(r) c(xmin = r$lon - r$w / 2 / KX, ymin = r$lat - r$h / 2 / KY, xmax = r$lon + r$w / 2 / KX, ymax = r$lat + r$h / 2 / KY)
pick <- function(Co, b) unique(Co[Co[, "X"] >= b["xmin"] - 0.003 & Co[, "X"] <= b["xmax"] + 0.003 & Co[, "Y"] >= b["ymin"] - 0.003 & Co[, "Y"] <= b["ymax"] + 0.003, "L1"])
closeup <- function(i) {
  r <- CU[i, ]; b <- bb_of(r)
  rr <- RL[pick(RCo, b), ]; ww <- walk_sf[pick(WCo, b), ]; ee <- ent[lengths(st_intersects(ent, st_as_sfc(st_bbox(b, crs = 4326)))) > 0, ]
  say("   close-up ", r$n, ": roads ", nrow(rr), ", walking lines ", nrow(ww), " (", paste(names(table(ww$grp)), table(ww$grp), collapse = ", "), "), entrance doors ", nrow(ee))
  ggplot() +
    geom_sf(data = rr, aes(linewidth = road_class), colour = "grey82", show.legend = FALSE) +
    scale_linewidth_manual(values = c(motorway = 2.4, trunk = 2.0, primary = 1.7, secondary = 1.4, tertiary = 1.1, minor = 0.8, service = 0.55, road = 0.55), guide = "none") +
    geom_sf(data = ww %>% filter(grp == "pave_end"), colour = alpha(C1, 0.40), linewidth = 0.30, linetype = "22") +
    geom_sf(data = ww %>% filter(grp %in% c("pave", "drawn")), colour = C1, linewidth = 0.30) +
    geom_sf(data = ww %>% filter(grp == "station"), colour = "grey30", linewidth = 0.30, linetype = "13") +
    geom_sf(data = ww %>% filter(grp == "path"), colour = C3, linewidth = 0.55) +
    geom_sf(data = ww %>% filter(grp == "cross"), colour = EDGE, linewidth = 0.95) +
    geom_sf(data = ww %>% filter(grp == "cross"), colour = YEL, linewidth = 0.55) +
    geom_sf(data = ee, shape = 21, fill = "white", colour = "black", size = 2.2, stroke = 0.7) +
    annotate("rect", xmin = b[["xmin"]], xmax = b[["xmin"]] + 0.26 * (b[["xmax"]] - b[["xmin"]]), ymin = b[["ymin"]], ymax = b[["ymin"]] + 0.075 * (b[["ymax"]] - b[["ymin"]]),
             fill = "white", alpha = 0.85, colour = NA) +
    annotation_scale(location = "bl", width_hint = 0.2, style = "bar", text_cex = 1.0, pad_x = unit(0.25, "cm"), pad_y = unit(0.25, "cm")) +
    coord_sf(xlim = b[c("xmin", "xmax")], ylim = b[c("ymin", "ymax")], expand = FALSE) +
    labs(title = r$lab) + theme_void(base_size = 14, base_family = "serif") +
    theme(plot.title = element_text(size = 17, face = "bold", hjust = 0, margin = margin(b = 4)), plot.title.position = "panel",
          panel.border = element_rect(fill = NA, colour = "grey40", linewidth = 0.5), plot.background = element_rect(fill = "white", colour = NA), plot.margin = margin(4, 6, 4, 6))
}
city_boxes <- function() {
  bx <- do.call(c, lapply(seq_len(nrow(CU)), function(i) st_as_sfc(st_bbox(bb_of(CU[i, ]), crs = 4326))))
  lx <- sapply(seq_len(nrow(CU)), function(i) { b <- bb_of(CU[i, ]); if (CU$side[i] == "left") b["xmin"] - 0.006 else b["xmax"] + 0.006 })
  ly <- sapply(seq_len(nrow(CU)), function(i) { b <- bb_of(CU[i, ]); (b["ymin"] + b["ymax"]) / 2 })
  list(geom_sf(data = st_sf(geometry = bx), fill = NA, colour = C3, linewidth = 1.0),
       annotate("text", x = lx, y = ly, label = CU$n, hjust = ifelse(CU$side == "left", 1, 0), family = "serif", fontface = "bold", size = 8, colour = C3))
}
