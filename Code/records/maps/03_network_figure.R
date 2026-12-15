# Supplementary Appendix Figure 3: Riyadh's road network, with close-ups of the walking network, drawn for the printed page of the appendix.
#
# This script cannot run from the deposited files alone. It needs the official district map of the Riyadh Region Municipality, which is
# not redistributed (README.md in this folder says what each file holds).
#
# How the figure is made:
#   - Roads: every street piece of the car network that is not taken out, the pieces added by the corrections, and the drawn access
#     roads as service roads (their class in the model); each gets its class from its OpenStreetMap highway tag, and the layer is cut at
#     the city boundary, the union of the official districts (lib/maps_network_figure.R).
#   - Walking network: every line of the deposited walking network with its kind (pavement, crossing, mapped path and so on, from
#     line_kinds.json), the drawn access roads (walkable) and the three drawn links between drawn access roads that the walks use. Lines
#     with both ends inside the city are kept whole; the others are cut at the boundary. The lines are drawn in six groups: pavements
#     (with joins and drawn access roads); pavements of private streets, where a walk may only start or end; crossings; mapped paths,
#     drawn walkways and links; walks inside metro stations.
#   - The figure: the city's road map on the left with three boxed places and the key under it; on the right, close-ups of these places
#     with both networks and the metro entrance doors. It is drawn for the appendix's figure box (at most 7.9 in wide and 9.75 in tall,
#     where the figure is trimmed of its white border and scaled to fit): the key, the close-ups' scale bars and the north arrow's letter
#     print at TARGET pt, the city's scale bar at TARGET + 1, the close-ups' titles at TARGET + 1.5, the box numbers at TARGET + 2 and the
#     title at TARGET + 4; the key, scale bars and north arrow grow with their text, and each map's lines keep their size relative to the
#     map. The close-ups are drawn on panels 9.13 in wide and the city map's lines are scaled by its width / 12.77 in, the sizes at which
#     the figure was first drawn (24 x 14 in).
#
# Inputs:
#   - the official district map (not deposited): Data/official_district_map.geojson, or the file named by the environment variable
#     CDOE_DISTRICT_MAP; 190 districts with the properties "district" and "region"
#   - data record, networks/car/: car_pieces.csv, car_extra_pieces.csv, car_drawn_roads.csv
#   - data record, networks/walk/: manifest.json, node_x.f64, node_y.f64, adj_u.i32, adj_v.i32, street_xy.f64, entrance_joins.csv,
#     drawn_links.csv, and the kinds of the walking network's lines: line_kinds.json, line_a.i32, line_b.i32, line_kind.u8 (checked in
#     full against the network by check_walk_line_kinds.py in this folder)
# Output (output folder, maps/): Supplementary Appendix Figure 3.tiff (RGB, LZW, 300 dpi)
# Run from the repository's top folder:  Rscript Code/records/maps/03_network_figure.R   (about 20 minutes; it holds about 1.8 million
# lines in memory)
source("Code/paths.R")
TARGET <- 8   # printed pt of the smallest texts

suppressWarnings(suppressMessages({ library(sf); library(dplyr); library(data.table); library(sfheaders); library(jsonlite); library(tibble)
  library(ggplot2); library(ragg); library(ggspatial); library(magick); library(grid) }))
options(warn = 1, width = 200)
F_DIST <- need(Sys.getenv("CDOE_DISTRICT_MAP", dat("official_district_map.geojson")))
F_PC <- need(drec("networks", "car", "car_pieces.csv"), "1247f004")
F_PX <- need(drec("networks", "car", "car_extra_pieces.csv"), "1a8de8b4")
F_DR <- need(drec("networks", "car", "car_drawn_roads.csv"), "295e0978")
F_MAN <- need(drec("networks", "walk", "manifest.json"), "4e7232e8")
F_NX <- need(drec("networks", "walk", "node_x.f64"), "0151b39a")
F_NY <- need(drec("networks", "walk", "node_y.f64"), "547d5a5d")
F_AU <- need(drec("networks", "walk", "adj_u.i32"), "c4253a95")
F_AV <- need(drec("networks", "walk", "adj_v.i32"), "0ebbbf34")
F_SXY <- need(drec("networks", "walk", "street_xy.f64"), "c48a82e1")
F_EJ <- need(drec("networks", "walk", "entrance_joins.csv"), "76209188")
F_DL <- need(drec("networks", "walk", "drawn_links.csv"), "35416c66")
F_KJ <- need(drec("networks", "walk", "line_kinds.json"), "2152ac9d")
F_LA <- need(drec("networks", "walk", "line_a.i32"), "1d6d8ca0")
F_LB <- need(drec("networks", "walk", "line_b.i32"), "6b7eeffb")
F_LK <- need(drec("networks", "walk", "line_kind.u8"), "e3079d9d")
say <- function(...) cat(paste0(...), "\n", sep = "")
md5 <- function(f) unname(tools::md5sum(f))
t00 <- Sys.time(); tm <- function() sprintf("[%5.1f min]", as.numeric(Sys.time() - t00, units = "mins")); f0 <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
say("official district map: ", F_DIST, ", MD5 ", md5(F_DIST),
    if (md5(F_DIST) == "03535068e0da44e1a5752c07029b2aed") " (the file used for the article)" else " (NOT the file used for the article: the figure may differ)")
source(file.path(ROOT, "Code", "records", "maps", "lib", "maps_network_figure.R"))
suppressMessages(sf::sf_use_s2(FALSE))                                    # the layers are cut and drawn with sf's planar engine

# ---------------- the car network ----------------
P <- rbind(fread(F_PC), fread(F_PX)); stopifnot(!anyDuplicated(P$i), all(P$i == seq_len(nrow(P)) - 1L))
say("car network: ", f0(nrow(P)), " street pieces (", f0(sum(P$i >= 496746)), " added by the fixes), ", f0(sum(P$removed == 1)), " taken out, ",
    f0(sum(P$oneway == 1 & P$removed == 0)), " one-way, ", f0(sum(P$closed == 1 & P$removed == 0)), " closed to through traffic or bus-only")
DR <- fread(F_DR); say("drawn access roads: ", f0(uniqueN(DR[, .(place, road)])), " roads, ", f0(nrow(DR)), " drawn segments")
Pk <- P[removed == 0]
L1 <- data.frame(id = rep(seq_len(nrow(Pk)), each = 2), x = as.vector(rbind(Pk$ax, Pk$bx)), y = as.vector(rbind(Pk$ay, Pk$by)))
L2 <- data.frame(id = nrow(Pk) + rep(seq_len(nrow(DR)), each = 2), x = as.vector(rbind(DR$x1, DR$x2)), y = as.vector(rbind(DR$y1, DR$y2)))
roads_sf <- sfheaders::sf_linestring(rbind(L1, L2), x = "x", y = "y", linestring_id = "id"); st_crs(roads_sf) <- 32638; rm(L1, L2)
roads_sf$highway <- c(Pk$hw, rep("service", nrow(DR))); roads_sf$piece <- c(Pk$i, rep(-1L, nrow(DR)))
roads_sf$source <- c(ifelse(Pk$i >= 496746, "fix", "street"), rep("drawn", nrow(DR))); roads_sf$oneway <- c(Pk$oneway, rep(0L, nrow(DR)))
roads_sf$closed <- c(Pk$closed, rep(0L, nrow(DR)))

# ---------------- the road classes and the cut at the city boundary ----------------
dist <- st_read(F_DIST, quiet = TRUE) %>% rename(district_name_in_english = district, new_region = region); stopifnot(nrow(dist) == 190)
RM_WHOLE <- dist; riyadh_merged_2 <- dist
roads_sf <- road_classes_and_clip(roads_sf, riyadh_merged_2)
say(tm(), " roads after the classes and the cut: ", f0(nrow(roads_sf)), " features; by class ", paste(names(table(roads_sf$road_class)), f0(as.vector(table(roads_sf$road_class))), collapse = ", "),
    "; by source ", paste(names(table(roads_sf$source)), f0(as.vector(table(roads_sf$source))), collapse = ", "))
stopifnot(!anyNA(roads_sf$road_class))

# ---------------- the walking network ----------------
man <- fromJSON(F_MAN); kj <- fromJSON(F_KJ)
stopifnot(kj$n_nodes == man$n_nodes)
n <- man$n_nodes
rb <- function(f, what, n, size, signed = TRUE) { con <- file(f, "rb"); on.exit(close(con)); readBin(con, what, n = n, size = size, signed = signed, endian = "little") }
nx <- rb(F_NX, "double", n, 8); ny <- rb(F_NY, "double", n, 8); stopifnot(length(nx) == n, length(ny) == n)
lon <- 46.7 + nx / KX; lat <- 24.7 + ny / KY                            # the walking network's flat map: x = (lon - 46.7) KX, y = (lat - 24.7) KY
# check: the walking network's street lines are the car network's street pieces, in the same order
ns <- file.size(F_SXY) / 32; sx <- matrix(rb(F_SXY, "double", 4 * ns, 8), ncol = 4, byrow = TRUE)
S0 <- P[i < ns]; stopifnot(nrow(S0) == ns)
pa <- st_coordinates(st_transform(st_as_sf(data.frame(x = S0$ax, y = S0$ay), coords = c("x", "y"), crs = 32638), 4326))
pb <- st_coordinates(st_transform(st_as_sf(data.frame(x = S0$bx, y = S0$by), coords = c("x", "y"), crs = 32638), 4326))
hypot <- function(dx, dy) sqrt(dx^2 + dy^2)
dA <- hypot((pa[, 1] - (46.7 + sx[, 1] / KX)) * KX, (pa[, 2] - (24.7 + sx[, 2] / KY)) * KY)
dB <- hypot((pb[, 1] - (46.7 + sx[, 3] / KX)) * KX, (pb[, 2] - (24.7 + sx[, 4] / KY)) * KY)
say(tm(), " CHECK the walking network's ", f0(ns), " street lines against the car network's first ", f0(ns), " street pieces, same order: largest endpoint distance ",
    sprintf("%.3f", max(dA, dB)), " m (", ifelse(max(dA, dB) < 0.5, "PASS", "FAIL"), ")")
stopifnot(max(dA, dB) < 0.5); rm(sx, pa, pb, dA, dB, S0)
m <- kj$n_lines
ea <- rb(F_LA, "integer", m, 4) + 1L; eb <- rb(F_LB, "integer", m, 4) + 1L   # the lines' two ends, numbered from 1 here
ek <- rb(F_LK, "integer", m, 1, FALSE); stopifnot(length(ea) == m, length(eb) == m, length(ek) == m)
# check: the kinds are those of the deposited walking network's lines (each line is listed twice in its adjacency, once from each end;
# check_walk_line_kinds.py also checks the order and the lengths)
au <- rb(F_AU, "integer", 2 * m, 4); av <- rb(F_AV, "integer", 2 * m, 4)
K1 <- data.table(a = pmin(ea, eb) - 1L, b = pmax(ea, eb) - 1L)[, .N, by = .(a, b)]; setkey(K1, a, b)
K2 <- data.table(a = pmin(au, av), b = pmax(au, av))[, .N, by = .(a, b)]; setkey(K2, a, b)
ok <- file.size(F_AU) == 8 * m && nrow(K1) == nrow(K2) && all(K1$a == K2$a & K1$b == K2$b & 2L * K1$N == K2$N)
say("CHECK the ", f0(m), " lines of the kinds file are the lines of the deposited walking network: ", if (ok) "PASS" else "FAIL")
stopifnot(ok); rm(au, av, K1, K2)
KL <- unlist(kj$kinds); kind <- unname(KL[as.character(ek)]); stopifnot(!anyNA(kind))
keep <- ea != eb & (lon[ea] != lon[eb] | lat[ea] != lat[eb])
say("walking lines: ", f0(m), " (", f0(sum(!keep)), " of no length left out: self-joins or two points at one place)")
ea <- ea[keep]; eb <- eb[keep]; kind <- kind[keep]
WL <- data.frame(id = rep(seq_along(ea), each = 2), x = as.vector(rbind(lon[ea], lon[eb])), y = as.vector(rbind(lat[ea], lat[eb])))
DRl <- st_coordinates(st_transform(st_as_sf(data.frame(x = c(DR$x1, DR$x2), y = c(DR$y1, DR$y2)), coords = c("x", "y"), crs = 32638), 4326))
k0 <- length(ea); nd <- nrow(DR)
DL <- fread(F_DL); stopifnot(identical(DL$link, c("D1", "D3", "G1"))); nl <- nrow(DL)
say("drawn links between drawn access roads: ", paste(DL$link, collapse = ", "))
WL <- rbind(WL, data.frame(id = k0 + rep(seq_len(nd), each = 2), x = as.vector(rbind(DRl[1:nd, 1], DRl[nd + 1:nd, 1])), y = as.vector(rbind(DRl[1:nd, 2], DRl[nd + 1:nd, 2]))))
WL <- rbind(WL, data.frame(id = k0 + nd + rep(seq_len(nl), each = 2), x = as.vector(rbind(DL$lon1, DL$lon2)), y = as.vector(rbind(DL$lat1, DL$lat2))))
walk_sf <- sfheaders::sf_linestring(WL, x = "x", y = "y", linestring_id = "id"); st_crs(walk_sf) <- 4326; rm(WL)
walk_sf$kind <- c(kind, rep("drawn access road (walkable)", nd), rep("drawn link between drawn access roads", nl))
walk_sf$a <- c(ea, rep(NA_integer_, nd + nl)); walk_sf$b <- c(eb, rep(NA_integer_, nd + nl))
walk_sf$phase2 <- walk_sf$kind == "pavement usable only to start or end a walk"
# the cut: lines with both ends inside the city boundary are kept whole; the others are cut at the boundary
bnd <- RM_WHOLE %>% sf::st_make_valid() %>% sf::st_union()
pin <- lengths(st_intersects(st_as_sf(data.frame(x = lon, y = lat), coords = c("x", "y"), crs = 4326), bnd)) > 0
ins <- c(pin[ea] & pin[eb], rep(NA, nd + nl))
dri <- lengths(st_within(walk_sf[is.na(ins), ], bnd)) > 0; ins[is.na(ins)] <- dri
cut <- suppressWarnings(st_intersection(walk_sf[!ins, ], bnd)); cut <- cut[!st_is_empty(cut), ]
gt <- as.character(st_geometry_type(cut))
if (any(gt == "GEOMETRYCOLLECTION")) cut <- rbind(cut[gt != "GEOMETRYCOLLECTION", ], suppressWarnings(st_collection_extract(cut[gt == "GEOMETRYCOLLECTION", ], "LINESTRING")))
cut <- cut[as.character(st_geometry_type(cut)) %in% c("LINESTRING", "MULTILINESTRING"), ]
cut <- suppressWarnings(st_cast(st_cast(cut, "MULTILINESTRING"), "LINESTRING"))
walk_sf <- rbind(walk_sf[ins, ], cut[, names(walk_sf)])
say(tm(), " walking lines inside the city boundary: ", f0(sum(ins)), " whole, ", f0(sum(!ins)), " cut at it (", f0(nrow(cut)), " pieces kept)")
tab <- walk_sf %>% st_drop_geometry() %>% count(kind) %>% arrange(desc(n))
km <- tapply(as.numeric(st_length(st_transform(walk_sf, 32638))) / 1000, walk_sf$kind, sum)
for (j in seq_len(nrow(tab))) say("   ", tab$kind[j], ": ", f0(tab$n[j]), " lines, ", sprintf("%.1f", km[tab$kind[j]]), " km")
# the metro entrances (their doors in the walking network) for the close-ups
ej <- fread(F_EJ); ej1 <- ej[!duplicated(ej$entry)]; dn <- ej1$door_node
ent <- st_as_sf(data.frame(entry = ej1$entry, lon = lon[dn], lat = lat[dn]), coords = c("lon", "lat"), crs = 4326)
say("metro entrance doors: ", nrow(ent))

# ---------------- the layers for drawing: the walking lines' groups, the roads by class, the close-ups ----------------
stopifnot(all(walk_sf$kind %in% names(GRP))); walk_sf$grp <- unname(GRP[walk_sf$kind])
say("walking line groups: ", paste(names(table(walk_sf$grp)), f0(as.vector(table(walk_sf$grp))), collapse = ", "))
R_city <- comb(roads_sf, "road_class")
gt <- as.character(st_geometry_type(roads_sf)); say("road features by geometry type: ", paste(names(table(gt)), table(gt), collapse = ", "))
RL <- st_cast(st_cast(roads_sf[gt %in% c("LINESTRING", "MULTILINESTRING"), ], "MULTILINESTRING"), "LINESTRING")   # close-ups only (they lie inside the city)
stopifnot(all(st_geometry_type(walk_sf) == "LINESTRING"))
RCo <- st_coordinates(RL); WCo <- st_coordinates(walk_sf)
cus <- lapply(seq_len(nrow(CU)), closeup)                                       # the three close-ups
rm(walk_sf, WCo, RCo, RL, roads_sf); invisible(gc())

# ---------------- sizes ----------------
BOX <- c(7.9, 9.75)                       # the appendix's figure box (in)
MW_OLD <- 3831 / 300; CW <- 2740 / 300    # the city map's and the close-ups' panel widths (in) as first drawn at 24 x 14 in
P_SB_CITY <- TARGET + 1; P_CU_T <- TARGET + 1.5; P_BOX <- TARGET + 2; P_TITLE <- TARGET + 4   # printed pt; the smallest text is TARGET
G_COL <- 0.16; G_CU <- 0.08; G_MK <- 0.06; G_TIT <- 0.12; MARG <- 0.12                         # gaps and white border at print (in)
ASP_M <- 3541 / 3831                      # the city map's panel, height / width (set again from the drawing below)
NA_DOWN <- 0.20                           # the north arrow's top, as a share of the map's height down from its top: at its print size the arrow would
                                          # overlap the city's north-west arm in the corner, so it sits lower on the left edge, west of the city
EM_X <- 2.136; EM_Y <- 1.7                # the key's units in ems of its text: across 2.136 (its glyphs 2.56 em long); down 1.7 em
TITLE <- "Riyadh City Road Network, with Close-ups of the Walking Network"

cu_print <- function(i, s) {   # close-up i, its title, scale bar and the white box under the bar grown for print
  p <- cus[[i]]; b <- bb_of(CU[i, ]); lays <- p$layers
  isg <- function(cl) which(vapply(lays, function(l) inherits(l$geom, cl), logical(1)))
  kr <- isg("GeomRect"); ks <- isg("GeomScaleBar")
  stopifnot(length(kr) == 1L, length(ks) == 1L, isTRUE(lays[[ks]]$geom_params$text_cex == 1.0), isTRUE(lays[[kr]]$aes_params$alpha == 0.85))
  f <- TARGET / s / 12                     # the bar's label: 12 pt (text_cex 1.0) as first drawn; the bar, its pads and lines grow with it
  lays[[ks]] <- annotation_scale(location = "bl", width_hint = 0.2, style = "bar", text_cex = f, pad_x = unit(0.25 * f, "cm"), pad_y = unit(0.25 * f, "cm"),
                                 height = unit(0.25 * f, "cm"), text_pad = unit(0.15 * f, "cm"), line_width = f)
  # the white box: 0.26 x 0.075 of the panel as first drawn = the 400 m bar (1/6 of the 2,400 m panel) + pads, label and margin; all but the bar grow by f
  rx <- 1 / 6 + (0.26 - 1 / 6) * f; ry <- 0.075 * f
  lays[[kr]] <- annotate("rect", xmin = b[["xmin"]], xmax = b[["xmin"]] + rx * (b[["xmax"]] - b[["xmin"]]), ymin = b[["ymin"]],
                         ymax = b[["ymin"]] + ry * (b[["ymax"]] - b[["ymin"]]), fill = "white", alpha = 0.85, colour = NA)
  p$layers <- lays
  p + theme(plot.title = element_text(size = P_CU_T / s, face = "bold", hjust = 0, margin = margin(b = 4 * (P_CU_T / s) / 17)), plot.margin = margin(0, 0, 0, 0))
}
map_print <- function(s, MW) {   # the city map: lines scaled with the map; box numbers, scale bar and north arrow grown for print
  km <- MW / MW_OLD; f_sb <- P_SB_CITY / s / 18; f_na <- TARGET / s / 10   # as first drawn: the scale label 18 pt (12 x 1.5), the north arrow's N 10 pt
  bx <- city_boxes(); stopifnot(length(bx) == 2L)
  l_box <- if (inherits(bx[[1]], "ggproto")) bx[[1]] else bx[[1]][[1]]; l_num <- bx[[2]]     # geom_sf() comes as a list (the layer and a coord)
  stopifnot(inherits(l_box$geom, "GeomSf"), inherits(l_num$geom, "GeomText"), isTRUE(l_box$aes_params$linewidth == 1.0), isTRUE(l_num$aes_params$size == 8))
  l_box$aes_params$linewidth <- 1.0 * km   # (layers are environments: changed in place, inside bx)
  szb <- P_BOX / s / .pt; l_num$aes_params$size <- szb
  off <- 0.006 * (szb / 8) * (MW_OLD / MW)  # a number's distance from its box (0.006 degrees as first drawn), grown with the number
  l_num$data$x <- vapply(seq_len(nrow(CU)), function(i) { b <- bb_of(CU[i, ]); if (CU$side[i] == "left") b[["xmin"]] - off else b[["xmax"]] + off }, numeric(1))
  stopifnot(isTRUE(all.equal(bx[[2]]$data$x, l_num$data$x)), isTRUE(all.equal(l_box$aes_params$linewidth, 1.0 * km)))
  ggplot() + geom_sf(data = riyadh_merged_2, fill = NA, color = "black", linewidth = 0.2 * km) + roads_layers(km) + bx +
    annotation_scale(location = "bl", width_hint = 0.2, style = "ticks", text_cex = 1.5 * f_sb, pad_x = unit(0.5 * f_sb, "cm"), pad_y = unit(0.5 * f_sb, "cm"),
                     height = unit(0.25 * f_sb, "cm"), text_pad = unit(0.15 * f_sb, "cm"), line_width = f_sb) +
    annotation_north_arrow(location = "tl", which_north = "true", height = unit(1.2 * f_na, "cm"), width = unit(1.2 * f_na, "cm"),
                           pad_x = unit(0.2 * f_na, "cm"), pad_y = unit(NA_DOWN * MW * ASP_M, "in"),
                           style = north_arrow_fancy_orienteering(text_size = 10 * f_na, line_width = f_na)) +
    base_theme() + theme(plot.margin = margin(0, 0, 0, 0))
}
KROWS <- c("#Close-ups", "road", "pave", "pave_end", "cross", "path", "station", "entrance")   # the key's rows
key_print <- function(s) {   # the key at its print size
  fk <- TARGET / s / (4.4 * .pt)            # its text: 4.4 mm (12.5 pt) as first drawn
  kp <- key_panel(KROWS, 4.4 * fk); gf <- fk  # its lines and point grow with its text
  for (l in kp$layers) {
    if (inherits(l$geom, "GeomSegment")) l$aes_params$linewidth <- l$aes_params$linewidth * gf
    if (inherits(l$geom, "GeomPoint")) { l$aes_params$size <- l$aes_params$size * gf; l$aes_params$stroke <- l$aes_params$stroke * gf }
  }
  kp + coord_cartesian(expand = FALSE) + theme(plot.margin = margin(0, 0, 0, 0))
}
gsz <- function(p) {   # a plot's fixed widths and heights (in, on the open device) and its panel's height / width
  g <- ggplotGrob(p); wn <- grid::unitType(g$widths) == "null"; hn <- grid::unitType(g$heights) == "null"
  list(g = g, fw = sum(convertWidth(g$widths[!wn], "in", valueOnly = TRUE)), fh = sum(convertHeight(g$heights[!hn], "in", valueOnly = TRUE)),
       asp = if (any(wn) && any(hn)) sum(as.numeric(g$heights[hn])) / sum(as.numeric(g$widths[wn])) else NA_real_)
}
strw <- function(x, size, family = "serif", face = "plain") {   # widest line of x (in)
  pushViewport(viewport(gp = gpar(fontfamily = family, fontsize = size, fontface = face)))
  w <- max(convertWidth(stringWidth(unlist(strsplit(x, "\n", fixed = TRUE))), "in", valueOnly = TRUE)); popViewport(); w }
strh <- function(x, size, family = "serif", face = "plain")
  convertHeight(grobHeight(textGrob(x, gp = gpar(fontfamily = family, fontsize = size, fontface = face))), "in", valueOnly = TRUE)

# ---------------- layout: the close-ups keep their panel width; the map's width and the print scale s make the columns end level ----------------
# canvas inches; s = printed inches per canvas inch. Text-made heights are fixed at print, so on the canvas they are (printed height) / s.
# Right column: sum(title_i + CW * asp_i) + 2 gaps; left: MW * asp_m + gap + key. Width: MW + gap + CW = BOX[1] / s.
scr <- tempfile(fileext = ".png"); agg_png(scr, width = 40, height = 30, units = "in", res = 72)
s <- 0.39; MW <- 10.4
szm <- gsz(map_print(s, MW))   # the map's panel shape (fixed by its extent) and its fixed sizes (none: no title, no margin)
stopifnot(abs(szm$asp / ASP_M - 1) < 0.002); ASP_M <- szm$asp
for (it in 1:3) {
  szc <- lapply(seq_len(nrow(CU)), function(i) gsz(cu_print(i, s)))
  A <- sum(sapply(szc, `[[`, "fh")) * s + 2 * G_CU                      # printed: the close-ups' titles and gaps
  KH_P <- (key_rows(KROWS)$tot + 0.2) * EM_Y * TARGET / 72              # printed: the key's height
  B <- G_MK + KH_P + szm$fh * s                                          # printed: gap, key and the map's fixed heights (none)
  sumCH <- sum(CW * sapply(szc, `[[`, "asp")); fwx <- (szm$fw + max(sapply(szc, `[[`, "fw"))) * s
  s_new <- (BOX[1] - G_COL - fwx - (A - B) / szm$asp) / (sumCH / szm$asp + CW)
  MW <- (sumCH + (A - B) / s_new) / szm$asp
  say(sprintf("layout step %d: s %.4f -> %.4f printed in per drawn in; map %.3f in wide (as first drawn: %.2f), close-ups %.3f in", it, s, s_new, MW, MW_OLD, CW))
  s <- s_new
}
szc <- lapply(seq_len(nrow(CU)), function(i) gsz(cu_print(i, s))); szm <- gsz(map_print(s, MW))
EM <- TARGET / s / 72; UX <- EM_X * EM; UY <- EM_Y * EM; KW <- 10 * UX; KH <- (key_rows(KROWS)$tot + 0.2) * UY
kl <- unlist(lapply(KROWS, function(r) if (startsWith(r, "#")) substring(r, 2) else KEYS[[r]]$lab))
kw_text <- strw(kl, TARGET / s); stopifnot(1.7 * UX + kw_text < 9.8 * UX)                  # every label inside the key's panel
cu_tw <- sapply(seq_len(nrow(CU)), function(i) strw(CU$lab[i], P_CU_T / s, face = "bold")); stopifnot(all(cu_tw < CW))   # titles narrower than their panels
TH <- strh(TITLE, P_TITLE / s, face = "bold"); TW <- strw(TITLE, P_TITLE / s, face = "bold")
invisible(dev.off()); unlink(scr)
hR <- sapply(szc, function(z) z$fh + CW * z$asp); RIGHT <- sum(hR) + 2 * G_CU / s
LEFT <- szm$fh + MW * szm$asp + G_MK / s + KH
WT <- MW + szm$fw + G_COL / s + CW + max(sapply(szc, `[[`, "fw")); HT <- TH + G_TIT / s + max(RIGHT, LEFT)
M <- MARG / s; WC <- WT + 2 * M; HC <- HT + 2 * M
stopifnot(TW < WT, abs(LEFT - RIGHT) < 0.02)
say(sprintf("canvas %.3f x %.3f in; content %.3f x %.3f in, so printed %.3f x %.3f in (s = %.4f); left column %.3f in, right %.3f in",
            WC, HC, WT, HT, WT * s, HT * s, s, LEFT, RIGHT))

# ---------------- draw ----------------
F_TIF <- outp("maps", "Supplementary Appendix Figure 3.tiff")
place <- function(p, x, y, w, h) print(p, vp = viewport(x = unit(x, "in"), y = unit(y, "in"), width = unit(w, "in"), height = unit(h, "in"), just = c("left", "bottom")), newpage = FALSE)
agg_tiff(F_TIF, width = WC, height = HC, units = "in", res = 300, compression = "lzw", background = "white")
grid.newpage()
grid.text(TITLE, x = unit(M + WT / 2, "in"), y = unit(HC - M, "in"), just = c("centre", "top"), gp = gpar(fontfamily = "serif", fontface = "bold", fontsize = P_TITLE / s))
top <- HC - M - TH - G_TIT / s
place(map_print(s, MW), M, top - (szm$fh + MW * szm$asp), MW + szm$fw, szm$fh + MW * szm$asp)
place(key_print(s), M, top - (szm$fh + MW * szm$asp) - G_MK / s - KH, KW, KH)
xr <- M + MW + szm$fw + G_COL / s; yt <- top
for (i in seq_len(nrow(CU))) { place(cu_print(i, s), xr, yt - hR[i], CW + szc[[i]]$fw, hR[i]); yt <- yt - hR[i] - G_CU / s }
invisible(dev.off())
say(tm(), " wrote ", F_TIF, " (MD5 ", md5(F_TIF), ")")

# ---------------- the sizes at print: the figure trimmed of its white border and fitted, same shape, in the appendix's box ----------------
im <- image_trim(image_read(F_TIF)); inf <- image_info(im); wi <- inf$width / 300; hi <- inf$height / 300; rm(im); invisible(gc())
sc <- min(BOX[1] / wi, BOX[2] / hi)
inf <- image_info(image_read(F_TIF))
say(sprintf("TIFF: %d x %d px, %s, density %s; trimmed %.3f x %.3f in, so it prints %.3f x %.3f in (scale %.4f)",
            inf$width, inf$height, inf$colorspace, inf$density, wi, hi, wi * sc, hi * sc, sc))
TXT <- data.frame(text = c("figure title", "close-ups' titles", "box numbers 1 to 3", "city scale bar (20 km)", "key: heading and labels",
                           "close-ups' scale bars (400 m)", "north arrow's N"),
                  drawn_pt = c(P_TITLE, P_CU_T, P_BOX, P_SB_CITY, TARGET, TARGET, TARGET) / s)
TXT$printed_pt <- round(TXT$drawn_pt * sc, 2)
for (r in seq_len(nrow(TXT))) say(sprintf("   %-30s printed %5.2f pt", TXT$text[r], TXT$printed_pt[r]))
say(sprintf("   smallest text at print: %.2f pt", min(TXT$printed_pt)))
