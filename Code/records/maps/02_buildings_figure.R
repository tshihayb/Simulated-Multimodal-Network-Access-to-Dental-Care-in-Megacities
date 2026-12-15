# Supplementary Appendix Figure 4: the building footprints from Microsoft and OpenStreetMap, and which footprints were kept to receive an
# origin point, drawn for the printed page of the appendix.
#
# This script cannot run from the deposited files alone. It needs the official district map of the Riyadh Region Municipality (not
# redistributed) and the footprint layers listed below, which are not deposited: they were made from Microsoft's Global ML Building
# Footprints, the OpenStreetMap extract and the official district map, by applying the building rules of the home-drawing program
# (Code/records/sampling/03_homes_in_buildings.py) to every footprint. README.md in this folder lists them.
#
# The figure: (a) every Microsoft footprint in the 190 districts as a dot, coloured by what happened to it; (b) the counts, from all
# footprints to the footprints kept; (c) to (e) three squares 500 m across (Al Yasmeen, North; Al Qura, Centre, around Qasr Al Hokm metro
# station; Al Jazeerah, South), each in three maps (Microsoft's footprints; OpenStreetMap's buildings and non-home land; the footprints
# kept and dropped). A footprint is dropped, each footprint once and in this order, if it is under 30 m2, over 5,000 m2, on land
# OpenStreetMap maps as non-home use, or holds a building OpenStreetMap marks as non-home.
# The panels are first built at their default sizes (a 24 in wide canvas). They are then laid out again at exact printed positions on a
# canvas of twice the printed size (15.8 x 19.5 in at 300 dpi), with the text, keys and lines sized for print: 8 pt for the smallest text,
# 8.5 to 12 pt for the rest. The appendix fits the figure, trimmed of its white border, in a box at most 7.9 in wide and 9.75 in tall.
#
# Inputs (not deposited), in the folder named by the environment variable CDOE_BUILDING_LAYERS (default Data/building_layers):
#   footprint_steps.csv         footprints in the 190 districts, and those dropped at each step and kept
#   footprint_land_kinds.csv    footprints dropped on non-home land, by the kind of land
#   footprint_counts_log.txt    the footprint program's printed counts (the number of OpenStreetMap buildings in the 190 districts)
#   city_points.csv.gz          every Microsoft footprint in the 190 districts (x, y in UTM zone 38N, and the step that dropped it, 0 = kept)
#   osm_building_outlines.gpkg  OpenStreetMap's building outlines in the study area, with their building tag
#   windows/                    the three squares: windows.csv, and for each square <name>_ms.geojson (Microsoft footprints, with the
#                               step that dropped each), <name>_areas.geojson (OpenStreetMap's non-home land), <name>_osmpts.geojson
#                               (the inner points of OpenStreetMap's buildings)
#   and the official district map: Data/official_district_map.geojson, or the file named by the environment variable CDOE_DISTRICT_MAP.
# Output (output folder, maps/): Supplementary Appendix Figure 4.tiff
# Run from the repository's top folder:  Rscript Code/records/maps/02_buildings_figure.R   (under 1 minute)
source("Code/paths.R")
suppressWarnings(suppressMessages({ library(sf); library(ggplot2); library(data.table); library(patchwork); library(ragg); library(ggrepel); library(dplyr) }))
sf_use_s2(FALSE)
BW <- Sys.getenv("CDOE_BUILDING_LAYERS", dat("building_layers")); WD <- file.path(BW, "windows"); SCR <- BW
F_DIST <- need(Sys.getenv("CDOE_DISTRICT_MAP", dat("official_district_map.geojson")))
LOG <- character(0); say <- function(...) { s <- paste0(...); cat(s, "\n"); LOG <<- c(LOG, s) }
f0 <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
fj <- function(x) vapply(x, function(v) f0(v), "")   # the supplement's own style: commas from four digits on (2,523; 10,000), as its text and captions
source(file.path(ROOT, "Code", "records", "maps", "lib", "maps_region_outlines.R"))   # regions_without_slivers()

# ---- colours: the article's palette, viridisLite::plasma(3, end = 0.9), as in its other figures: kept = #0D0887, dropped on non-home
#      land = #BF3984, dropped for an OpenStreetMap non-home building = #FCCE25; greys for the neutral parts (Microsoft footprints grey30).
#      Size drops are grey64 (#a3a3a3), not grey50, which sits too close to #BF3984 for readers with deuteranopia.
#      Yellow is pale on white (contrast 1.5:1), so yellow footprints and bars carry a dark edge, as OpenStreetMap's buildings do in the middle maps.
INK <- "#191919"; INK2 <- "#666666"; GRID <- "#e7e7e7"
PL3 <- substr(viridisLite::plasma(3, end = 0.9), 1, 7); stopifnot(identical(PL3, c("#0D0887", "#BF3984", "#FCCE25")))
MSF <- "#4d4d4d"; KEEP <- PL3[1]; LAND <- PL3[2]; TAG <- PL3[3]; SIZE <- "#a3a3a3"; OSMF <- "#dedede"
RC <- c("0" = KEEP, "1" = SIZE, "2" = SIZE, "3" = LAND, "4" = TAG)
KEEP_B <- c("house", "residential", "apartments", "detached", "semidetached_house", "terrace", "villa", "dormitory", "bungalow", "cabin", "farm", "hut",
            "static_caravan", "tent", "yes")   # the home-drawing program's building tags of homes

# ---- the windows
utm <- function(f) { x <- suppressWarnings(st_read(f, quiet = TRUE)); st_crs(x) <- NA; st_crs(x) <- 32638; x }
WIN <- fread(file.path(WD, "windows.csv")); stopifnot(identical(WIN$name, c("north", "centre", "industry")))
OSM <- st_read(file.path(SCR, "osm_building_outlines.gpkg"), quiet = TRUE); stopifnot(nrow(OSM) == 88856)
L <- lapply(seq_len(nrow(WIN)), function(k) {
  w <- WIN[k]; h <- w$half; B <- st_as_sfc(st_bbox(c(xmin = w$cx - h, ymin = w$cy - h, xmax = w$cx + h, ymax = w$cy + h), crs = st_crs(32638)))
  ms <- utm(file.path(WD, paste0(w$name, "_ms.geojson"))); ar <- utm(file.path(WD, paste0(w$name, "_areas.geojson")))
  B2 <- st_buffer(B, 100, joinStyle = "MITRE", mitreLimit = 2)
  os <- OSM[lengths(st_intersects(OSM, B2)) > 0, ]; os$nonhome <- !(os$building %in% KEEP_B)
  pt <- utm(file.path(WD, paste0(w$name, "_osmpts.geojson"))); q <- st_coordinates(pt)   # the study's inner points of OpenStreetMap's buildings
  ins <- abs(q[, 1] - w$cx) < h & abs(q[, 2] - w$cy) < h; stopifnot(sum(ins) == w$osm_buildings)
  list(w = w, B = B, ms = ms, ex = ar[ar$excluded, ], os = os, n_ms = w$outlines_home_point_inside, n_os = sum(ins), n_osnon = sum(ins & pt$nonhome))
})
for (x in L) say("window ", x$w$name, " (", x$w$district, ", ", x$w$region, "): Microsoft outlines (home's point inside) ", x$n_ms,
                 "; kept ", x$w$rc0, ", under 30 m2 ", x$w$rc1, ", over 5,000 m2 ", x$w$rc2, ", on non-home land ", x$w$rc3, ", holding an OSM non-home building ",
                 x$w$rc4, "; OSM outlines (inner point inside) ", x$n_os, ", of them non-home ", x$n_osnon, "; excluded OSM areas touching ", nrow(x$ex))

LAB_D <- c(commercial = "commercial land", retail = "retail land", industrial = "industrial land", school = "school", kindergarten = "kindergarten",
           university = "university", college = "college", hospital = "hospital", clinic = "clinic", place_of_worship = "place of worship",
           parking = "car park", park = "park", garden = "garden", pitch = "sports pitch", playground = "playground", sports_centre = "sports centre",
           stadium = "stadium", cemetery = "cemetery", water = "water", `construction site` = "construction site", airport = "airport", quarry = "quarry",
           railway = "railway land", depot = "depot", garages = "garages", landfill = "landfill", `bus station` = "bus station")
LAB_T <- c(commercial = "commercial building", school = "school building", hospital = "hospital building", mosque = "mosque", retail = "shop",
           roof = "roof", public = "public building", train_station = "station building", parking = "car park building", kindergarten = "kindergarten")
labd <- function(x) ifelse(x %in% names(LAB_D), LAB_D[x], gsub("_", " ", x))
labt <- function(x) ifelse(x %in% names(LAB_T), LAB_T[x], gsub("_", " ", x))

# ---- one map
th_map <- theme_void(base_family = "serif", base_size = 18) +
  theme(panel.border = element_rect(fill = NA, colour = "#bdbdbd", linewidth = 0.6), plot.subtitle = element_text(size = 19, colour = INK, margin = margin(0, 0, 6, 0)),
        plot.margin = margin(4, 10, 4, 10))
frame <- function(x) coord_sf(xlim = x$w$cx + c(-1, 1) * x$w$half, ylim = x$w$cy + c(-1, 1) * x$w$half, expand = FALSE, datum = NA, crs = st_crs(32638))
scalebar <- function(x) { x0 <- x$w$cx - x$w$half + 25; y0 <- x$w$cy - x$w$half + 22
  list(annotate("rect", xmin = x0 - 12, xmax = x0 + 112, ymin = y0 - 12, ymax = y0 + 34, fill = "white", alpha = 0.85, colour = NA),
       annotate("segment", x = x0, xend = x0 + 100, y = y0, yend = y0, linewidth = 1.6, colour = INK, lineend = "butt"),
       annotate("text", x = x0 + 50, y = y0 + 9, label = "100 m", vjust = 0, family = "serif", size = 6, colour = INK)) }
lab_points <- function(g, lab, x) {   # one label per name, at the largest piece inside the window
  if (!nrow(g)) return(data.frame(X = numeric(0), Y = numeric(0), lab = character(0)))
  g <- suppressWarnings(st_intersection(g, x$B)); if (!nrow(g)) return(data.frame(X = numeric(0), Y = numeric(0), lab = character(0)))
  g$lab <- lab(g); g$a <- as.numeric(st_area(g)); g <- g[order(-g$a), ]; g <- g[!duplicated(g$lab), ]
  p <- st_coordinates(suppressWarnings(st_point_on_surface(st_geometry(g)))); data.frame(X = p[, 1], Y = p[, 2], lab = g$lab) }
m_ms <- function(x) ggplot() + geom_sf(data = x$ms, fill = MSF, colour = NA) + scalebar(x) + frame(x) + th_map +
  labs(subtitle = paste0(fj(x$n_ms), " Microsoft footprints"))
m_osm <- function(x) {
  LA <- lab_points(x$ex, function(g) labd(g$detail), x); LT <- lab_points(x$os[x$os$nonhome, ], function(g) labt(g$building), x)
  LL <- rbind(LA, LT)
  ggplot() + geom_sf(data = x$ex, fill = LAND, alpha = 0.16, colour = LAND, linewidth = 0.5) +
    geom_sf(data = x$os[!x$os$nonhome, ], fill = OSMF, colour = INK, linewidth = 0.3) +
    geom_sf(data = x$os[x$os$nonhome, ], fill = TAG, colour = INK, linewidth = 0.3) +
    geom_text_repel(data = LL, aes(x = X, y = Y, label = lab), family = "serif", size = 5.8, colour = INK, bg.colour = "white", bg.r = 0.2,
                    box.padding = 0.5, point.padding = 0, min.segment.length = 0, segment.colour = INK, segment.size = 0.45,
                     seed = 8, max.overlaps = Inf, xlim = x$w$cx + c(-1, 1) * (x$w$half - 30), ylim = x$w$cy + c(-1, 1) * (x$w$half - 20)) +
    frame(x) + th_map +
    labs(subtitle = paste0(fj(x$n_os), " OpenStreetMap buildings; ", fj(x$n_osnon), " marked as non-home")) }
m_res <- function(x) {
  d <- x$ms; d$rcf <- factor(as.character(d$rc), levels = names(RC))
  stopifnot(all(d$rc %in% 0:4))
  ggplot() + geom_sf(data = x$ex, fill = NA, colour = LAND, linewidth = 0.5, linetype = "22") +
    geom_sf(data = d, aes(fill = rcf), colour = NA, show.legend = FALSE) + scale_fill_manual(values = RC, drop = FALSE) +
    geom_sf(data = d[d$rc == 4, ], fill = NA, colour = INK, linewidth = 0.3) + frame(x) + th_map +
    labs(subtitle = paste0(fj(x$w$rc0), " kept; ", fj(x$n_ms - x$w$rc0), " dropped")) }

# ---- the city map: every Microsoft footprint in the districts as a dot, coloured by what happened to it
CP <- as.data.table(read.csv(gzfile(file.path(SCR, "city_points.csv.gz"))));   # R.utils is not installed, so not fread
 stopifnot(nrow(CP) == 764203, sum(CP$rc == 0) == 630764)
D <- st_read(F_DIST, quiet = TRUE) %>% st_transform(32638) %>% rename(new_region = region)
REG <- regions_without_slivers(D, say)
RL <- c(Center = "CENTRE", North = "NORTH", East = "EAST", West = "WEST", South = "SOUTH")   # as Appendix Figure 10 labels them
WC <- rbindlist(lapply(L, function(x) data.table(cx = x$w$cx, cy = x$w$cy)))
REGL <- rbindlist(lapply(seq_len(nrow(REG)), function(k) {   # a point inside the region, 2.5 km from its edge and 5 km from the squares, nearest its middle
  g <- st_geometry(REG)[k]; G <- st_make_grid(g, cellsize = 1000, what = "centers"); G <- G[lengths(st_within(G, g)) > 0]
  q <- st_coordinates(G); edge <- as.numeric(st_distance(G, st_cast(g, "MULTILINESTRING")))
  far <- vapply(seq_len(nrow(q)), function(i) min(sqrt((q[i, 1] - WC$cx)^2 + (q[i, 2] - WC$cy)^2)), 0)
  m <- st_coordinates(suppressWarnings(st_point_on_surface(g))); ok <- edge >= 2500 & far >= 5000; stopifnot(any(ok))
  i <- which(ok)[which.min((q[ok, 1] - m[1])^2 + (q[ok, 2] - m[2])^2)]
  data.table(X = q[i, 1], Y = q[i, 2], lab = RL[[REG$new_region[k]]]) }))
WB <- rbindlist(lapply(seq_along(L), function(k) data.table(name = L[[k]]$w$name, cx = L[[k]]$w$cx, cy = L[[k]]$w$cy, letter = letters[k + 2])))
bb <- st_bbox(REG)
pA <- ggplot() + geom_sf(data = REG, fill = "#f6f6f6", colour = NA) +
  geom_point(data = CP[rc == 0], aes(x = x, y = y), colour = KEEP, size = 0.16, alpha = 0.45, shape = 16, stroke = 0) +
  geom_point(data = CP[rc %in% c(1, 2)], aes(x = x, y = y), colour = SIZE, size = 0.16, alpha = 0.55, shape = 16, stroke = 0) +
  geom_point(data = CP[rc == 3], aes(x = x, y = y), colour = LAND, size = 0.26, alpha = 0.85, shape = 16, stroke = 0) +
  geom_point(data = CP[rc == 4], aes(x = x, y = y), colour = TAG, size = 0.36, alpha = 0.95, shape = 16, stroke = 0) +
  geom_sf(data = REG, fill = NA, colour = INK2, linewidth = 0.5) +
  geom_label(data = REGL, aes(x = X, y = Y, label = lab), family = "serif", fontface = "bold", size = 6.6, colour = INK2, fill = alpha("white", 0.85), linewidth = 0,
             label.padding = unit(0.15, "lines")) +
  geom_rect(data = WB, aes(xmin = cx - 1200, xmax = cx + 1200, ymin = cy - 1200, ymax = cy + 1200), fill = NA, colour = INK, linewidth = 1.1) +
  geom_label(data = WB, aes(x = cx + 1500, y = cy, label = letter), family = "serif", fontface = "bold", size = 9, colour = INK,
             fill = alpha("white", 0.9), linewidth = 0, hjust = 0, vjust = 0.5) +
  coord_sf(crs = st_crs(32638), datum = NA, expand = FALSE, xlim = c(bb$xmin - 1500, bb$xmax + 1500), ylim = c(bb$ymin - 1500, bb$ymax + 1500)) +
  theme_void(base_family = "serif", base_size = 18) +
  theme(plot.title = element_text(size = 26, face = "bold", colour = INK, margin = margin(0, 0, 4, 0)),
        plot.subtitle = element_text(size = 19, colour = INK2, margin = margin(0, 0, 8, 0)), plot.margin = margin(6, 14, 6, 6)) +
  labs(title = "a  Footprints across the 190 districts", subtitle = "One dot per Microsoft footprint, coloured as in the right-hand maps")

# ---- the counts
FU <- fread(file.path(BW, "footprint_steps.csv")); LD <- fread(file.path(BW, "footprint_land_kinds.csv"))
plog <- readLines(file.path(BW, "footprint_counts_log.txt"))
osm_in <- as.integer(gsub(",", "", sub(".*in the 190 districts: ([0-9,]+) .*", "\\1", grep("^OpenStreetMap buildings in the model's box", plog, value = TRUE))))
n_in <- FU[step == "Microsoft outlines in the 190 districts", outlines]; stopifnot(n_in == 764203, osm_in == 86725)
gk <- LD[, .(n = sum(outlines)), by = kind]
KL <- c("industry, quarries, depots" = "industry, quarries and depots", "commerce and retail" = "commerce and retail",
        "institutions and car parks" = "institutions and car parks", "construction site" = "construction sites",
        "parks and sport" = "parks and sport", "water" = "water", "cemetery" = "cemeteries", "aerodrome and airfield" = "airport")
gk[, lab := KL[kind]]; stopifnot(!anyNA(gk$lab), sum(gk$n) == FU[step == "on non-home land", outlines]); setorder(gk, -n)
pc <- function(v) ifelse(100 * v / n_in < 0.05, "<0.1%", sprintf("%.1f%%", 100 * v / n_in))
R <- rbind(
  data.table(sec = 1, lab = "Microsoft footprints", n = n_in, fill = MSF, val = fj(n_in), lvl = 1),
  data.table(sec = 1, lab = "OpenStreetMap buildings", n = osm_in, fill = OSMF, val = paste0(fj(osm_in), "  (one for every ", sprintf("%.1f", n_in / osm_in), " Microsoft footprints)"), lvl = 1),
  data.table(sec = 2, lab = "Under 30 m\u00b2", n = FU[step == "under 30 m2", outlines], fill = SIZE, val = "", lvl = 1),
  data.table(sec = 2, lab = "Over 5,000 m\u00b2", n = FU[step == "over 5,000 m2", outlines], fill = SIZE, val = "", lvl = 1),
  data.table(sec = 2, lab = "On land OpenStreetMap maps as non-home use", n = FU[step == "on non-home land", outlines], fill = LAND, val = "", lvl = 1),
  gk[, .(sec = 2, lab = lab, n = n, fill = LAND, val = "", lvl = 2)],
  data.table(sec = 2, lab = "Holding a building OpenStreetMap marks as non-home", n = FU[step == "holding an OSM non-home building", outlines], fill = TAG, val = "", lvl = 1),
  data.table(sec = 3, lab = "Footprints that can receive an origin point", n = FU[step == "kept: homes' buildings", outlines], fill = KEEP, val = "", lvl = 1))
R[sec >= 2, val := paste0(fj(n), "  (", pc(n), ")")]
stopifnot(R[sec == 2 & lvl == 1, sum(n)] + R[sec == 3, n] == n_in)
# rows from the top; a gap and a heading before each section
HD <- c("Available inside the 190 districts", "Dropped, each footprint once, tested in this order", "Kept")
pos <- 0; R[, y := NA_real_]; H <- data.table(sec = 1:3, lab = HD, y = NA_real_)   # pos, not y: inside data.table y would mean the column
for (s in 1:3) { pos <- pos + (if (s == 1) 0 else 0.55); H[sec == s, y := -pos]; pos <- pos + 1.0
  for (i in which(R$sec == s)) { R[i, y := -pos]; pos <- pos + (if (R$lvl[i] == 2) 0.78 else 1.05) } }
stopifnot(!anyNA(R$y), !anyNA(H$y))
R[, h := ifelse(lvl == 2, 0.26, 0.36)]
XL <- -1.15 * n_in; XR <- 1.45 * n_in
pB <- ggplot(R) +
  geom_rect(aes(xmin = 0, xmax = n, ymin = y - h, ymax = y + h, fill = I(fill)), colour = ifelse(R$fill %in% c(OSMF, TAG), INK, NA), linewidth = 0.4) +
  geom_text(aes(x = ifelse(lvl == 2, -0.035 * n_in, -0.02 * n_in), y = y, label = lab, size = ifelse(lvl == 2, 6.0, 7.0)), hjust = 1, family = "serif", colour = INK) +
  geom_text(aes(x = n + 0.015 * n_in, y = y, label = val, size = ifelse(lvl == 2, 6.0, 7.0)), hjust = 0, family = "serif", colour = INK) +
  geom_text(data = H, aes(x = XL, y = y, label = lab), hjust = 0, family = "serif", fontface = "bold", size = 7.6, colour = INK) +
  scale_size_identity() + coord_cartesian(xlim = c(XL, XR), ylim = c(min(R$y) - 0.6, 0.6), expand = FALSE, clip = "off") +
  theme_void(base_family = "serif", base_size = 18) +
  theme(plot.title = element_text(size = 26, face = "bold", colour = INK, margin = margin(0, 0, 4, 0)),
        plot.subtitle = element_text(size = 19, colour = INK2, margin = margin(0, 0, 10, 0)), plot.margin = margin(6, 10, 6, 20)) +
  labs(title = "b  From all footprints to the footprints kept",
       subtitle = "Bars on one scale; shares of all Microsoft footprints in the districts")

# ---- rows c to e
DESC <- list(   # each statement checked against the square's data
  north = c("Al Yasmeen (North)", "A neighbourhood of houses.", "OpenStreetMap maps most buildings", "here and marks some as commercial,", "hospital or school buildings."),
  centre = c("Al Qura (Centre)", "Around Qasr Al Hokm metro station.", "OpenStreetMap maps few buildings", "here; most of the footprints", "dropped stand on land it maps", "as retail or commercial."),
  industry = c("Al Jazeerah (South)", "Buildings over 5,000 m² and others", "on land OpenStreetMap maps as", "industrial, beside a residential", "area."))
row_label <- function(k, x) { d <- DESC[[x$w$name]]; bold <- 1
  t <- data.frame(y = -seq_along(d) * 0.9, lab = d, face = ifelse(seq_along(d) <= bold, "bold", "plain"), size = ifelse(seq_along(d) <= bold, 7.4, 6.4))
  ggplot() + annotate("text", x = 0, y = 1.0, label = letters[k + 2], hjust = 0, vjust = 1, family = "serif", fontface = "bold", size = 13, colour = INK) +
    geom_text(data = t, aes(x = 0, y = y - 0.6, label = lab, fontface = face, size = size), hjust = 0, vjust = 1, family = "serif", colour = INK, lineheight = 1) +
    scale_size_identity() + coord_cartesian(xlim = c(0, 1), ylim = c(-12, 1.2), expand = FALSE, clip = "off") + theme_void() + theme(plot.margin = margin(10, 0, 4, 8)) }
hdr <- function(s) ggplot() + annotate("text", x = 0.5, y = 0.5, label = s, family = "serif", fontface = "bold", size = 8.2, colour = INK) +
  coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) + theme_void()
WID <- c(0.8, 1, 1, 1)
HDR <- wrap_plots(plot_spacer(), hdr("Microsoft footprints"), hdr("OpenStreetMap buildings and land use"), hdr("Footprints kept and dropped"), nrow = 1, widths = WID)
ROWS <- lapply(seq_along(L), function(k) wrap_plots(row_label(k, L[[k]]), m_ms(L[[k]]), m_osm(L[[k]]), m_res(L[[k]]), nrow = 1, widths = WID))

# ---- legend: two columns, the left and middle maps, and the right-hand maps
LG <- data.table(col = c(1, 1, 1, 1, 2, 2, 2, 2), row = c(1, 2, 3, 4, 1, 2, 3, 4),
  fill = c(MSF, OSMF, TAG, alpha(LAND, 0.16), KEEP, LAND, TAG, SIZE), line = c(NA, INK, INK, LAND, NA, NA, INK, NA),
  lab = c("Microsoft footprint", "OpenStreetMap building", "OpenStreetMap building marked as non-home (such as a school, hospital or commercial building)",
          "Land OpenStreetMap maps as non-home use (dashed on the right-hand maps)",
          "Kept: can receive an origin point", "Dropped: on land OpenStreetMap maps as non-home use",
          "Dropped: holds a building OpenStreetMap marks as non-home", "Dropped: under 30 m² or over 5,000 m²"))
LG[, `:=`(x = ifelse(col == 1, 0, 0.53), y = -row)]
LH <- data.table(x = c(0, 0.53), y = 0, lab = c("Left and middle maps", "Right-hand maps"))
pL <- ggplot(LG) +
  geom_rect(aes(xmin = x, xmax = x + 0.02, ymin = y - 0.3, ymax = y + 0.3, fill = I(fill)), colour = ifelse(is.na(LG$line), NA, LG$line), linewidth = 0.5) +
  geom_text(aes(x = x + 0.028, y = y, label = lab), hjust = 0, family = "serif", size = 6.6, colour = INK) +
  geom_text(data = LH, aes(x = x, y = y, label = lab), hjust = 0, family = "serif", fontface = "bold", size = 7.2, colour = INK) +
  coord_cartesian(xlim = c(0, 1), ylim = c(-4.5, 0.5), expand = FALSE, clip = "off") + theme_void() + theme(plot.margin = margin(14, 20, 6, 60))

# ---- together
TOP <- wrap_plots(pA, pB, nrow = 1, widths = c(1, 1.55))
FIG <- wrap_plots(c(list(TOP, HDR), ROWS, list(pL)), ncol = 1, heights = c(8.6, 0.55, 6.5, 6.5, 6.5, 2.2)) +
  plot_annotation(title = "Building Footprints from Microsoft and OpenStreetMap: Kept and Dropped",
    theme = theme(plot.title = element_text(family = "serif", size = 36, face = "bold", hjust = 0.5, colour = INK, margin = margin(b = 18)),
                  plot.background = element_rect(fill = "white", colour = NA), plot.margin = margin(24, 24, 18, 24)))
HT <- 8.6 + 0.55 + 3 * 6.5 + 2.2 + 1.4

# ---------------- the printed figure ----------------
suppressWarnings(suppressMessages(library(grid)))
sayp <- function(...) { s <- paste0(...); cat(s, "\n") }

# ---- sizes. Positions below are printed inches inside the content box (PW x PH, from its top left); the canvas is 1/S times the printed size.
S <- 0.5; MRG <- 0.03; PW <- 7.84; PH <- 9.69                 # content box 7.84 x 9.69 in, a 0.03 in white margin round it (trimmed in the appendix)
WCV <- (PW + 2 * MRG) / S; HCV <- (PH + 2 * MRG) / S          # canvas 15.8 x 19.5 in
fs <- function(pt) pt / S                                     # font size on the canvas for a printed size (pt)
gs <- function(pt) pt / S / .pt                               # geom text size (mm) for a printed size (pt)
OLD <- 0.3092                                                 # the figure at its default sizes printed at 0.3092 of its drawn size (trimmed 22.24 x 31.53 in, box 7.9 x 9.75)
lw <- function(mm, f) mm * OLD / S * f                        # a default line width (mm) at f times its printed width at the default sizes
TX <- list(fig = 12, panel = 10, sub = 8, bhead = 9, lvl1 = 8.5, lvl2 = 8, region = 8, winletter = 9.5, colhead = 9, mapsub = 8,
           rowletter = 12, rowname = 9, desc = 8, ann = 8, scale = 8, leghead = 9, leg = 8)   # printed pt
X <- function(x) unit((MRG + x) / S, "in"); Y <- function(y) unit((MRG + PH - y) / S, "in"); LEN <- function(v) unit(v / S, "in")
put <- function(p, x, y, w, h) { pushViewport(viewport(X(x), Y(y), LEN(w), LEN(h), just = c("left", "top"))); grid.draw(ggplotGrob(p)); popViewport() }
txt <- function(s, x, y, pt, face = "plain", col = INK, hjust = 0, vjust = 1)
  grid.text(s, X(x), Y(y), hjust = hjust, vjust = vjust, gp = gpar(fontfamily = "serif", fontface = face, fontsize = fs(pt), col = col, lineheight = 1.15))
tw <- function(s, pt, face = "plain") vapply(s, function(v) convertWidth(grobWidth(textGrob(v, gp = gpar(fontfamily = "serif", fontface = face,
  fontsize = fs(pt)))), "in", TRUE) * S, 0)                   # printed width (in), measured on the open device
bare <- theme(plot.margin = margin(0, 0, 0, 0), plot.title = element_blank(), plot.subtitle = element_blank())
MAPB <- theme(panel.border = element_rect(fill = NA, colour = "#bdbdbd", linewidth = lw(0.6, 1.2)))

# ---- the texts, taken from the panels built above
T_FIG <- FIG$patches$annotation$title
T_A <- pA$labels$title; S_A <- pA$labels$subtitle; T_B <- pB$labels$title; S_B <- pB$labels$subtitle
COLH <- vapply(2:4, function(j) HDR[[j]]$layers[[1]]$aes_params$label, "")
SUBS <- lapply(seq_along(L), function(k) vapply(2:4, function(j) ROWS[[k]][[j]]$labels$subtitle, ""))
stopifnot(nzchar(T_FIG), nzchar(T_A), nzchar(S_A), nzchar(T_B), nzchar(S_B), length(COLH) == 3L, all(lengths(SUBS) == 3L))

# ---- vertical plan (printed in): title; panel titles; subtitles; panel b's bars (17.84 row units at UB pt each) and panel a's map;
#      column headings; three rows (count line, map M); legend. M is what is left.
UB <- 11.5; NB <- 0.6 - (min(R$y) - 0.6); HB <- NB * UB / 72
Y_PT <- 0.27; Y_SUB <- Y_PT + 0.18; Y_BARS <- Y_SUB + 0.17; Y_MAPA <- Y_SUB + 0.30; Y_BEND <- Y_BARS + HB
Y_HDR <- Y_BEND + 0.11; Y_ROW1 <- Y_HDR + 0.20; SUBH <- 0.15; RGAP <- 0.07; LEGH <- 0.70; LEGGAP <- 0.10
M <- (PH - Y_ROW1 - 3 * SUBH - 2 * RGAP - LEGGAP - LEGH) / 3
Y_ROWS <- Y_ROW1 + (0:2) * (SUBH + M + RGAP); Y_LEG <- Y_ROWS[3] + SUBH + M + LEGGAP
GAPM <- 0.45; XM <- PW - 0.03 - M - (2:0) * (M + GAPM)        # left edges of the three small maps (the right-hand heading, a little wider than its map, inside the box)
bbA <- c(bb$xmin - 1500, bb$xmax + 1500, bb$ymin - 1500, bb$ymax + 1500); ASPA <- unname((bbA[2] - bbA[1]) / (bbA[4] - bbA[3]))
HA <- Y_BEND - Y_MAPA                                          # the most height panel a's map can have; its width is set once panel b's is known
gcl <- function(p) unname(vapply(p$layers, function(l) class(l$geom)[1], ""))   # layer names dropped (ggplot2 4 names them)
sayp("layers: panel a ", paste(gcl(pA), collapse = ", "), "; row c maps ", paste(gcl(ROWS[[1]][[2]]), collapse = ", "), " | ",
     paste(gcl(ROWS[[1]][[3]]), collapse = ", "), " | ", paste(gcl(ROWS[[1]][[4]]), collapse = ", "))
stopifnot(identical(gcl(pA), c("GeomSf", rep("GeomPoint", 4), "GeomSf", "GeomLabel", "GeomRect", "GeomLabel")))

# ---- the small maps: the three maps of each row, text and lines for print; the counts are drawn above them (below)
for (k in seq_along(L)) {
  x <- L[[k]]; m1 <- ROWS[[k]][[2]]; m2 <- ROWS[[k]][[3]]; m3 <- ROWS[[k]][[4]]
  stopifnot(identical(gcl(m1), c("GeomSf", "GeomRect", "GeomSegment", "GeomText")),
            identical(gcl(m2), c("GeomSf", "GeomSf", "GeomSf", "GeomTextRepel")),
            identical(gcl(m3), c("GeomSf", "GeomSf", "GeomSf")))
  # scale bar: the bar stays 100 m at its place; the label and its white backing sized for the larger text (metres per printed pt)
  mpp <- 2 * x$w$half / (M * 72); x0 <- x$w$cx - x$w$half + 25; y0 <- x$w$cy - x$w$half + 22
  m1$layers[[2]]$data <- data.frame(xmin = x0 - 3 * mpp, xmax = x0 + 100 + 3 * mpp, ymin = y0 - 3.5 * mpp, ymax = y0 + 2.5 * mpp + 0.75 * TX$scale * mpp + 3 * mpp)
  m1$layers[[3]]$aes_params$linewidth <- lw(1.6, 1.15)
  m1$layers[[4]]$data <- data.frame(x = x0 + 50, y = y0 + 2.5 * mpp)
  m1$layers[[4]]$aes_params$size <- gs(TX$scale)
  m2$layers[[1]]$aes_params$linewidth <- lw(0.5, 1.2)
  m2$layers[[2]]$aes_params$linewidth <- lw(0.3, 1.2); m2$layers[[3]]$aes_params$linewidth <- lw(0.3, 1.2)
  m2$layers[[4]]$aes_params$size <- gs(TX$ann); m2$layers[[4]]$aes_params$segment.size <- lw(0.45, 1.2)
  m2$layers[[4]]$geom_params$force <- 2; m2$layers[[4]]$geom_params$max.time <- 120; m2$layers[[4]]$geom_params$max.iter <- 1e5   # more room to settle (larger labels); a step limit, not a time limit, so runs repeat exactly
  m3$layers[[1]]$aes_params$linewidth <- lw(0.5, 1.2); m3$layers[[3]]$aes_params$linewidth <- lw(0.3, 1.2)
  L[[k]]$maps <- list(m1 + bare + MAPB, m2 + bare + MAPB, m3 + bare + MAPB) }

# ---- draw
FT <- outp("maps", "Supplementary Appendix Figure 4.tiff")
ragg::agg_tiff(FT, width = WCV, height = HCV, units = "in", res = 300, compression = "lzw", background = "white")
grid.newpage()
# panel b's columns: the bar scale B (printed in for all 764,203 footprints) as long as the labels and values allow
w1 <- tw(R$lab, ifelse(R$lvl == 2, TX$lvl2, TX$lvl1)); wv <- tw(R$val, ifelse(R$lvl == 2, TX$lvl2, TX$lvl1))
lneed <- function(B) max(ifelse(R$lvl == 2, 0.035, 0.02) * B + w1)
rneed <- function(B) max((R$n / n_in + 0.015) * B + wv)
PADB <- 0.02; B <- 1.6                                         # the bar scale (printed in for all 764,203 footprints; about 1.7 in at the default sizes)
WB <- lneed(B) + rneed(B) + 2 * PADB; XB <- PW - WB; KB <- B / n_in; X0B <- lneed(B) + PADB   # panel b's width; bar origin from its left edge
XLn <- -X0B / KB; XRn <- (WB - X0B) / KB
# ---- panel a: the map in the width left, its dots kept at their old share of the map; text and lines for print
WA <- min(HA * ASPA, XB - 0.22); HAM <- WA / ASPA
# at the default sizes the map printed at 1 in = 40.1 km (a 2,400 m square was 58 px wide on its 300 dpi canvas, printed at 0.3092); here 1 in = (width / WA)
KM_OLD <- 2400 / (58 / 300 * OLD); KM_NEW <- (bbA[2] - bbA[1]) / WA; FDOT <- OLD / S * KM_OLD / KM_NEW
pAn <- pA + bare
for (j in 2:5) pAn$layers[[j]]$aes_params$size <- pA$layers[[j]]$aes_params$size * FDOT
pAn$layers[[6]]$aes_params$linewidth <- lw(0.5, 1.2)
pAn$layers[[7]]$aes_params$size <- gs(TX$region)
pAn$layers[[8]]$aes_params$linewidth <- lw(1.1, 1.0)
pAn$layers[[9]]$aes_params$size <- gs(TX$winletter)
pBn <- ggplot(R) +
  geom_rect(aes(xmin = 0, xmax = n, ymin = y - h, ymax = y + h, fill = I(fill)), colour = ifelse(R$fill %in% c(OSMF, TAG), INK, NA), linewidth = lw(0.4, 1.3)) +
  geom_text(aes(x = ifelse(lvl == 2, -0.035 * n_in, -0.02 * n_in), y = y, label = lab, size = ifelse(lvl == 2, gs(TX$lvl2), gs(TX$lvl1))), hjust = 1, family = "serif", colour = INK) +
  geom_text(aes(x = n + 0.015 * n_in, y = y, label = val, size = ifelse(lvl == 2, gs(TX$lvl2), gs(TX$lvl1))), hjust = 0, family = "serif", colour = INK) +
  geom_text(data = H, aes(x = XLn, y = y, label = lab), hjust = 0, family = "serif", fontface = "bold", size = gs(TX$bhead), colour = INK) +
  scale_size_identity() + coord_cartesian(xlim = c(XLn, XRn), ylim = c(min(R$y) - 0.6, 0.6), expand = FALSE, clip = "off") +
  theme_void() + theme(plot.margin = margin(0, 0, 0, 0))
# title, panel titles and subtitles
txt(T_FIG, PW / 2, 0, TX$fig, "bold", hjust = 0.5)
txt(T_A, 0, Y_PT, TX$panel, "bold"); txt(sub(", ", ",\n", S_A, fixed = TRUE), 0, Y_SUB, TX$sub, col = INK2)
txt(T_B, XB, Y_PT, TX$panel, "bold"); txt(S_B, XB, Y_SUB, TX$sub, col = INK2)
put(pAn, 0, Y_MAPA, WA, HAM)
put(pBn, XB, Y_BARS, WB, HB)
# column headings, centred over the maps
for (j in 1:3) txt(COLH[j], XM[j] + M / 2, Y_HDR, TX$colhead, "bold", hjust = 0.5)
# rows c to e: letter, area and description, the three maps, their counts centred above them
for (k in seq_along(L)) {
  y <- Y_ROWS[k]; d <- DESC[[L[[k]]$w$name]]
  txt(letters[k + 2], 0, y, TX$rowletter, "bold")
  txt(d[1], 0, y + 0.25, TX$rowname, "bold")
  for (j in 2:length(d)) txt(d[j], 0, y + 0.25 + 0.17 + (j - 2) * 0.143, TX$desc)
  for (j in 1:3) { txt(SUBS[[k]][j], XM[j] + M / 2, y, TX$mapsub, hjust = 0.5); put(L[[k]]$maps[[j]], XM[j], y + SUBH, M, M) } }
# legend: the entries, two columns, the second flush right
KW <- 0.16; KH <- 0.105; KG <- 0.05; LP <- 0.145
wl <- tw(LG$lab, TX$leg); XL2 <- PW - KW - KG - max(wl[LG$col == 2]); LX <- c(0, XL2)
for (j in 1:2) txt(LH$lab[j], LX[j], Y_LEG, TX$leghead, "bold")
for (r in seq_len(nrow(LG))) { yc <- Y_LEG + 0.2 + (LG$row[r] - 1) * LP; x <- LX[LG$col[r]]
  grid.rect(X(x), Y(yc), LEN(KW), LEN(KH), just = c("left", "centre"),
            gp = gpar(fill = LG$fill[r], col = if (is.na(LG$line[r])) NA else LG$line[r], lwd = lw(0.5, 1.3) * .pt))
  txt(LG$lab[r], x + KW + KG, yc, TX$leg, vjust = 0.5) }
# clear space on one line (printed in): the count lines over neighbouring maps, the column headings, the legend's two columns
csp <- function(a, b, d) d - (max(a) + max(b)) / 2
WS <- lapply(1:3, function(j) tw(vapply(SUBS, `[`, "", j), TX$mapsub)); WH <- tw(COLH, TX$colhead, "bold")
gap12 <- csp(WS[[1]], WS[[2]], XM[2] - XM[1]); gap23 <- csp(WS[[2]], WS[[3]], XM[3] - XM[2])
hgap12 <- csp(WH[1], WH[2], XM[2] - XM[1]); hgap23 <- csp(WH[2], WH[3], XM[3] - XM[2])
lgap <- XL2 - (KW + KG + max(wl[LG$col == 1]))
wsa <- max(tw(strsplit(sub(", ", ",\n", S_A, fixed = TRUE), "\n")[[1]], TX$sub)); wta <- tw(T_A, TX$panel, "bold")
wdesc <- max(tw(unlist(lapply(DESC, `[`, -1)), TX$desc)); wname <- max(tw(vapply(DESC, `[`, "", 1), TX$rowname, "bold"))
invisible(dev.off())

# ---- checks of the plan (printed in) and the printed size
sayp(sprintf("clear space (printed in): count lines %.2f and %.2f, column headings %.2f and %.2f, legend columns %.2f; panel a's title %.2f and subtitle %.2f wide for %.2f before panel b; descriptions %.2f and area names %.2f wide for %.2f before the maps",
             gap12, gap23, hgap12, hgap23, lgap, wta, wsa, XB, wdesc, wname, XM[1]))
OK <- min(gap12, gap23, hgap12, hgap23, lgap) > 0.1 && max(wta, wsa) < XB - 0.1 && max(wdesc, wname) < XM[1] - 0.1
sayp("check of the clear spaces (each over 0.1 in): ", if (OK) "PASS" else "FAIL")
sayp(sprintf("plan (printed in): panel a map %.2f x %.2f (room %.2f tall); panel b %.2f wide, bar scale %.2f in for %s footprints, rows %.1f pt apart (the default figure's units); small maps %.3f in, %.2f in apart; legend columns at 0 and %.2f",
             WA, HAM, HA, WB, B, fj(n_in), UB, M, GAPM, XL2))
sayp(sprintf("panel a's dots at %.3f of their default size (its map printed at 1 in = %.1f km, now %.1f km)", FDOT, KM_OLD / 1000, KM_NEW / 1000))
im <- magick::image_read(FT); inf <- magick::image_info(im)
tr <- magick::image_trim(im); ti <- magick::image_info(tr)
sc <- min(7.9 / (ti$width / 300), 9.75 / (ti$height / 300))     # printed in per canvas in, after the trim
pw <- ti$width / 300 * sc; ph <- ti$height / 300 * sc
sayp(sprintf("wrote %s: %d x %d px, %s dpi tag, MD5 %s", basename(FT), inf$width, inf$height, paste(magick::image_info(im)$density), unname(tools::md5sum(FT))))
sayp(sprintf("trimmed %d x %d px (%.2f x %.2f in at 300 dpi); fitted to the 7.9 x 9.75 in box it prints %.2f x %.2f in at %.4f of its drawn size (%.0f dpi)",
             ti$width, ti$height, ti$width / 300, ti$height / 300, pw, ph, sc, 300 / sc))
sayp(sprintf("text at print: smallest %.1f pt (designed 8 pt x %.3f); panel b rows %.1f and %.1f pt, headings %.1f, column headings %.1f, title %.1f",
             8 * sc / S, sc / S, TX$lvl1 * sc / S, TX$lvl2 * sc / S, TX$bhead * sc / S, TX$colhead * sc / S, TX$fig * sc / S))
stopifnot(OK)
