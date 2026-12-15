# 06_tornado_figure.R: Supplementary Appendix Figure 21, the tornado chart of the break-even sensitivity analysis (the uniform sample),
#   at the size it is printed, and the table of its values.
# The chart: 16 panels (sector and trip start by the four targets); 12 rows in a fixed order (all together; walking speed, waits, crowding,
#   stop time, red lanes, parking; walking weight, change penalty, preference weights, selection tolerance, priority ranking), thin lines
#   between the three groups; every bar measured from the main analysis's break-even (zero): a two-sided bar to both its values, the lighter
#   part (the 50% tint, outlined in the full colour) to the first value in the row label and the darker part to the second, the longer part
#   drawn behind; a one-sided bar dark, to its one value; the all-together bar dark, from the lowest to the highest break-even. Parking:
#   car-initiated trips two-sided (at the station only, at the facility only); walk-initiated trips one-sided (the driver at the facility),
#   the run with parking at the station only being the main analysis for them (checked here). An open circle marks an end with no
#   break-even within the speeds modelled, drawn at 5 km/h, as is the main analysis's break-even where it has none.
# The printed figure: the appendix prints each figure with its white border trimmed (grey below 250 of 255 is ink; 0.04 in of border kept)
#   and fitted, same shape, into a box 7.9 in wide and 9.75 in tall. The chart is drawn on a canvas whose trimmed drawing fits that box
#   with the 12 pt texts at 8.5 pt in print, and each kind of text is set to its printed size (row labels 8.0 pt, subtitle 8.25, tick and
#   key labels 8.5, strip texts 10.0, the x axis title 10.5 on two lines, the title 11.5).
# Checks (the run stops unless each holds): the rows' own main run equals the main analysis; parking at the station only leaves the
#   walk-initiated trips as in the main analysis; no curve keeps 50% or more at 80 km/h; every curve without a break-even is below 50% at
#   5 km/h; each all-together low end is at or below its high end; the drawing fits the box at the aimed scale with white on every side;
#   every text prints at its size or above, the order of the text sizes kept; tick labels and rows clear of each other.
# Inputs (outputs/ first, then the data record's checkpoints, MD5 checked): breakeven_speeds_s<n>.csv (the main analysis), the rows'
#   sensitivity/rows/breakeven_speeds_<row>_s<n>.csv (01_row_travel_times.R), sensitivity/together/row_ends_s<n>.csv (03_together_ends.R).
# Writes: outputs/figures/Supplementary Appendix Figure 21.tiff (300 dpi, RGB, LZW; its size in inches is the printed size) and
#   'Supplementary Appendix Figure 21 (preview).png' (127 pixels an inch, about the page at 100% zoom); outputs/sensitivity/tornado_values_s<n>.csv.
# Usage, from the repository's top folder: Rscript Code/sensitivity/06_tornado_figure.R 1      About 1 minute.
source("Code/paths.R")
suppressMessages({ library(data.table); library(ggplot2); library(magick) })
SAMPLE <- as.integer(commandArgs(TRUE)[1]); stopifnot(!is.na(SAMPLE))
source(file.path(ROOT, "Code", "lib", "sensitivity_checkpoints.R"))   # ckpt(): outputs/ first, then the deposited copy (MD5 checked)
cat(sprintf("Supplementary Appendix Figure 21: the tornado chart of the break-even sensitivity analysis (sample %d).\n", SAMPLE))

# ---- the break-evens: the main analysis's, each row's, and the all-together row's ends
K <- c("anchor", "Mode", "Init")
AN <- c("nearest_priv", "nearest_pub", "median_priv", "median_pub", "farthest_priv", "farthest_pub", "random_priv", "random_pub")
rd <- function(f) {
  x <- fread(f)
  stopifnot(nrow(x) == 48L, setequal(x$anchor, AN), setequal(x$Mode, c("Metro-only", "Multimodal", "Best mode")),
            setequal(x$Init, c("car", "walk")), !anyDuplicated(x[, K, with = FALSE]))
  x[, c(K, "be", "pct5", "pct80"), with = FALSE] }
TAGS <- c("main", "kmh2", "kmh6", "wbest", "wworst", "missed3", "stop0.25", "stop1", "redv", "parkst",
          "parkcl", "walk6", "walk18", "chg2", "chg10", "nowt", "tol05", "tol30", "rankoff")
main <- rd(ckpt(sprintf("breakeven_speeds_s%d.csv", SAMPLE)))
R <- lapply(setNames(TAGS, TAGS), function(t) rd(ckpt(sprintf("sensitivity/rows/breakeven_speeds_%s_s%d.csv", t, SAMPLE))))
E <- fread(ckpt(sprintf("sensitivity/together/row_ends_s%d.csv", SAMPLE)))

# ---- checks
same <- function(a, b) {   # the same break-evens (to 1e-9 km/h), the same curves without one, the same shares at 5 and 80 km/h
  x <- merge(a, b, by = K); if (nrow(x) != nrow(a) || nrow(x) != nrow(b)) return(FALSE)
  identical(is.na(x$be.x), is.na(x$be.y)) && all(abs(x$be.x - x$be.y) < 1e-9, na.rm = TRUE) &&
    all(abs(x$pct5.x - x$pct5.y) < 1e-9) && all(abs(x$pct80.x - x$pct80.y) < 1e-9) }
stopifnot("the row runs' own main is not the main analysis" = same(main, R$main))
stopifnot("parking at the station only changes walk-initiated trips" = same(main[Init == "walk"], R$parkst[Init == "walk"]))
for (nm in c("main", TAGS)) {
  x <- if (nm == "main") main else R[[nm]]
  if (any(x$pct80 >= 50)) stop(nm, ": a curve with 50% or more still at 80 km/h (not drawn by this script)")
  if (any(is.na(x$be) & x$pct5 >= 50)) stop(nm, ": a curve without a break-even whose share at 5 km/h is 50% or more")
}
stopifnot(nrow(E) == 96L, setequal(E$end, c("low", "high")), all(E$kind %in% c("break-even", "below 5 km/h")),
          identical(is.na(E$value), E$kind != "break-even"), !anyDuplicated(E[, c(K, "end"), with = FALSE]))
EW <- dcast(E, anchor + Mode + Init ~ end, value.var = "value")
stopifnot(nrow(EW) == 48L, all(is.na(EW$low) | is.na(EW$high) | EW$low <= EW$high), !any(is.na(EW$high) & !is.na(EW$low)))
cat(sprintf("sample %d: inputs read (the main analysis, %d rows, the all-together row's ends)\n", SAMPLE, length(TAGS) - 1L))
cat("checks: the row runs' own main = the main analysis (48 curves); parking at the station only = the main analysis for walk-initiated trips;\n",
    "        no curve with 50% or more at 80 km/h; every curve without a break-even is below 50% at 5 km/h; ends low <= high\n", sep = "")

# ---- the rows, in their order and with their labels
ROWDEF <- data.table(
  rkey = c("all", "kmh", "wait", "crowd", "stop", "red", "park", "wwt", "chg", "nowt", "tol", "rank"),
  label = c("All together", "Walking speed (2 or 6 km/h)", "Waits (best or worst hour)", "Crowding (3 missed, metro and BRT)",
            "Stop time (0.25 or 1 min)", "Cars in the BRT red lanes", "Parking search, 15 min (station or facility)",
            "Walking weight (half or 1.5 times)", "Change penalty (2 or 10 min)", "Preference weights off",
            "Selection tolerance (5% or 30%)", "Priority ranking off"),
  first = c(NA, "kmh2", "wbest", NA, "stop0.25", NA, "parkst", "walk6", "chg2", NA, "tol05", NA),
  second = c(NA, "kmh6", "wworst", "missed3", "stop1", "redv", "parkcl", "walk18", "chg10", "nowt",
             "tol30", "rankoff"))
ROWDEF[, ynum := nrow(ROWDEF):1]
MODES <- c("Metro-only", "Multimodal")
CUR <- main[Mode %in% MODES, .(anchor, Mode, Init, be_main = be)]
CUR[, m := fifelse(is.na(be_main), 5, be_main)]
getbe <- function(tag) R[[tag]][Mode %in% MODES, c(K, "be"), with = FALSE]
V <- rbindlist(lapply(seq_len(nrow(ROWDEF)), function(i) {
  r <- ROWDEF[i]; x <- copy(CUR)
  if (r$rkey == "all") {
    x[EW, `:=`(v1 = i.low, v2 = i.high), on = K]; x[, has1 := TRUE]
  } else {
    x[, `:=`(v1 = NA_real_, v2 = NA_real_, has1 = !is.na(r$first))]
    if (!is.na(r$first)) x[getbe(r$first), v1 := i.be, on = K]
    x[getbe(r$second), v2 := i.be, on = K]
  }
  x[, `:=`(rkey = r$rkey, label = r$label, ynum = r$ynum)]
  x }), use.names = TRUE)
stopifnot(nrow(V) == 12L * 32L)
V[rkey == "park" & Init == "walk", has1 := FALSE]   # walk-initiated parking: one-sided, the driver at the facility (checked above)
V[, `:=`(e1 = fifelse(is.na(v1), 5, v1), e2 = fifelse(is.na(v2), 5, v2))]
V[, `:=`(c1 = fifelse(has1, e1 - m, NA_real_), c2 = e2 - m, o1 = has1 & is.na(v1), o2 = is.na(v2))]
V[, `:=`(type = factor(sub("_.*", "", anchor), levels = c("nearest", "median", "farthest", "random"),
                       labels = c("Nearest", "Median", "Farthest", "Random")),
         Ownership = factor(fifelse(grepl("_priv$", anchor), "Private", "Public"), levels = c("Private", "Public")),
         Initiation = factor(fifelse(Init == "car", "Car-initiated", "Walk-initiated"), levels = c("Car-initiated", "Walk-initiated")),
         y = ynum + fifelse(Mode == "Metro-only", 0.19, -0.19))]

# ---- the marks: bars (the longer part of a two-sided bar first, so the shorter is drawn over it) and open circles
EPS <- 1e-9; H <- 0.17
B <- rbindlist(list(
  V[rkey == "all" & abs(c2 - c1) > EPS, .(anchor, Mode, Init, rkey, type, Ownership, Initiation, y, xmin = pmin(c1, c2), xmax = pmax(c1, c2),
                                       part = "dark", len = abs(c2 - c1))],
  V[rkey != "all" & has1 & abs(c1) > EPS, .(anchor, Mode, Init, rkey, type, Ownership, Initiation, y, xmin = pmin(0, c1), xmax = pmax(0, c1),
                                         part = "light", len = abs(c1))],
  V[rkey != "all" & abs(c2) > EPS, .(anchor, Mode, Init, rkey, type, Ownership, Initiation, y, xmin = pmin(0, c2), xmax = pmax(0, c2),
                                   part = "dark", len = abs(c2))]))
B[, fk := paste0(fifelse(Mode == "Metro-only", "M", "B"), fifelse(part == "dark", "D", "L"))]
setorderv(B, c("anchor", "Mode", "Init", "rkey", "len"), c(1L, 1L, 1L, 1L, -1L))
O <- rbindlist(list(V[o1 == TRUE, .(Mode, type, Ownership, Initiation, y, x = c1)], V[o2 == TRUE, .(Mode, type, Ownership, Initiation, y, x = c2)]))
O <- unique(O)   # the two ends of a row at the same spot draw one circle

# ---- the chart (plasma colours of the article's figures; the 50% tints for the first values)
MD <- "#0D0887"; ML <- "#8683C3"; BD <- "#BF3984"; BL <- "#DE9CC2"
FILL <- c(MD = MD, ML = ML, BD = BD, BL = BL)
FLAB <- c(MD = "Metro-only: the second value, a one-sided bar, all together", ML = "Metro-only: the first value",
          BD = "Multimodal: the second value, a one-sided bar, all together", BL = "Multimodal: the first value")
OUTL <- c(MD = NA, ML = MD, BD = NA, BL = BD)
CIRC <- "No break-even within the speeds modelled at that end (drawn at 5 km/h)"
base_theme <- theme_bw(base_size = 11) + theme(panel.grid.minor = element_blank(),
  panel.grid.major.x = element_line(color = "grey88", linewidth = 0.4), panel.grid.major.y = element_blank(), legend.position = "bottom",
  plot.title = element_text(face = "bold", size = 18), plot.subtitle = element_text(size = 11),
  axis.title.x = element_text(face = "bold", size = 14), axis.text.x = element_text(size = 12),
  legend.title = element_text(face = "bold", size = 13), legend.text = element_text(size = 12),
  strip.text = element_text(face = "bold", size = 13), strip.background = element_blank(), plot.caption = element_text(hjust = 0, size = 8.5))
p <- ggplot() + facet_grid(Ownership + Initiation ~ type) +
  geom_hline(yintercept = c(11.5, 5.5), colour = "grey70", linewidth = 0.3) +
  geom_vline(xintercept = 0, colour = "grey40", linewidth = 0.5) +
  geom_rect(data = B, aes(xmin = xmin, xmax = xmax, ymin = y - H, ymax = y + H, fill = fk, colour = fk), linewidth = 0.35) +
  geom_point(data = O[Mode == "Metro-only"], aes(x = x, y = y, shape = CIRC), colour = MD, fill = "white", size = 2.1, stroke = 0.8) +
  geom_point(data = O[Mode == "Multimodal"], aes(x = x, y = y, shape = CIRC), colour = BD, fill = "white", size = 2.1, stroke = 0.8) +
  scale_fill_manual(values = FILL, breaks = names(FILL), labels = FLAB, name = NULL, drop = FALSE) +
  scale_colour_manual(values = OUTL, breaks = names(FILL), na.value = NA, guide = "none") +
  scale_shape_manual(values = c(21), name = NULL) +
  scale_y_continuous(breaks = ROWDEF$ynum, labels = ROWDEF$label, expand = expansion(add = 0.6)) +
  scale_x_continuous(expand = expansion(mult = 0.04)) +
  guides(fill = guide_legend(nrow = 2, byrow = TRUE, order = 1, override.aes = list(colour = unname(OUTL), linewidth = 0.35)),
         shape = guide_legend(order = 2, override.aes = list(colour = "#333333", fill = "white", size = 2.6, stroke = 0.9))) +
  labs(x = "Change in break-even speed from the main analysis (km/h)   (left = lowers, right = raises)", y = NULL,
       title = "Impact of Modelling-assumption Sweeps on the Break-even Speed",
       subtitle = "Break-even = speed where 50% of trips become slower than driving.") +
  base_theme + theme(legend.box = "vertical", legend.spacing.y = unit(2, "pt"))

# ---- the appendix's trim and fit: white border trimmed (grey below 250 of 255 is content, 0.04 in of border kept at the file's dpi),
#      then fitted, same shape, in 7.9 x 9.75 in
BOX <- c(7.9, 9.75)
d80 <- function(f) {
  img <- image_flatten(image_background(image_read(f)[1], "white"))
  info <- image_info(img); W <- info$width; H <- info$height
  d <- image_data(image_convert(img, colorspace = "gray"), channels = "gray")
  stopifnot(dim(d)[1] == 1, dim(d)[2] == W, dim(d)[3] == H)
  g <- matrix(as.integer(as.vector(unclass(d))), nrow = W, ncol = H); k <- g < 250; rm(g, d)
  xs <- which(rowSums(k) > 0); ys <- which(colSums(k) > 0); rm(k)
  dens <- suppressWarnings(as.numeric(strsplit(as.character(image_info(image_read(f)[1])$density), "x")[[1]][1]))
  if (!is.finite(dens) || dens < 50) dens <- 300
  p <- round(0.04 * dens)
  x0 <- max(0, min(xs) - 1 - p); x1 <- min(W, max(xs) + p); y0 <- max(0, min(ys) - 1 - p); y1 <- min(H, max(ys) + p)
  cw <- x1 - x0; ch <- y1 - y0; s <- min(BOX[1] / cw, BOX[2] / ch)
  list(img = img, W = W, H = H, dens = dens, x0 = x0, y0 = y0, cw = cw, ch = ch, w_in = cw * s, h_in = ch * s, scale = s * dens,
       edge = c(left = min(xs) - 1, right = W - max(xs), top = min(ys) - 1, bottom = H - max(ys)))   # white pixels left at each edge
}

# ---- every text drawn, read from the plot's own grobs (font size in pt on the canvas)
TXTNAME <- c(title = "figure title", subtitle = "subtitle", `strip-t` = "strip texts, columns (Nearest ... Random)",
             `strip-r` = "strip texts, rows (sector; trip start), turned", `axis-l` = "row labels on the left (y tick labels)",
             `axis-b` = "x tick labels", `xlab-b` = "x axis title", `guide-box-bottom` = "key labels (legend)")
texts_of <- function(pl) {
  pdf(NULL); on.exit(dev.off())                                  # a null device: nothing written
  gt <- ggplotGrob(pl); res <- list()
  rec <- function(g, comp, fs) {
    if (!is.null(g$gp) && !is.null(g$gp$fontsize)) fs <- g$gp$fontsize
    if (!is.null(g$gp) && !is.null(g$gp$cex)) fs <- fs * g$gp$cex
    if (inherits(g, "text")) res[[length(res) + 1L]] <<- data.frame(comp = comp, n = length(g$label), fs = fs)
    if (inherits(g, "gtable")) for (j in seq_along(g$grobs)) rec(g$grobs[[j]], comp, fs)
    else if (inherits(g, "gTree")) for (ch in g$children) rec(ch, comp, fs)
  }
  for (j in seq_along(gt$grobs)) rec(gt$grobs[[j]], gt$layout$name[j], NA_real_)
  x <- do.call(rbind, res); x$key <- sub("^(strip-[tr]|axis-[lb]).*$", "\\1", x$comp)
  x <- x[x$n > 0 & nzchar(x$key), ]
  a <- do.call(rbind, lapply(split(x, x$key), function(z) data.frame(key = z$key[1], grobs = nrow(z), labels = sum(z$n),
                                                                       pt_min = min(z$fs), pt_max = max(z$fs))))
  stopifnot(setequal(a$key, names(TXTNAME)))                     # exactly these eight kinds of text, nothing else
  a[match(names(TXTNAME), a$key), ] }

# ---- the print version
S_PRINT <- 8.5 / 12                                              # printed inch per canvas inch: the 12 pt texts print at 8.5 pt
PR <- c(`axis-l` = 8.0, subtitle = 8.25, `axis-b` = 8.5, `guide-box-bottom` = 8.5, `strip-t` = 10.0, `strip-r` = 10.0,
        `xlab-b` = 10.5, title = 11.5)                           # printed pt, in the order of the chart's own sizes
SPLIT <- list(x = c("   (", "\n("))                              # the x axis title on two lines, same words
mk_print <- function(s) {
  cp <- function(x) x / s                                        # canvas pt for a printed size
  q <- p + theme(axis.text.y = element_text(size = cp(PR[["axis-l"]])), plot.subtitle = element_text(size = cp(PR[["subtitle"]])),
                 axis.text.x = element_text(size = cp(PR[["axis-b"]])), legend.text = element_text(size = cp(PR[["guide-box-bottom"]])),
                 strip.text = element_text(size = cp(PR[["strip-t"]])), axis.title.x = element_text(size = cp(PR[["xlab-b"]])),
                 plot.title = element_text(size = cp(PR[["title"]])))
  for (nm in names(SPLIT)) {                                     # the same words, one line break added in place of the spaces given
    old <- q$labels[[nm]]; new <- sub(SPLIT[[nm]][1], SPLIT[[nm]][2], old, fixed = TRUE)
    stopifnot(grepl(SPLIT[[nm]][1], old, fixed = TRUE), identical(gsub("\\s+", " ", new), gsub("\\s+", " ", old)))
    q <- q + do.call(labs, setNames(list(new), nm)) }
  q }
# the x tick labels of neighbouring panels, and the rows: from the plot's own layout on a canvas of the given size (a null device; string
# widths in the plot's tick font). Returns canvas pt: the smallest gap between the last label of one panel and the first of the next, the
# smallest gap between neighbouring labels inside a panel, and the distance between two rows.
layout_gaps <- function(pl, cw, ch) {
  pdf(NULL, width = cw, height = ch); on.exit(dev.off())
  b <- ggplot_build(pl); gt <- ggplot_gtable(b); th <- ggplot2:::plot_theme(pl)
  fs <- calc_element("axis.text.x.bottom", th)$size
  sizes <- function(u, total) { n <- length(u); isn <- vapply(seq_len(n), function(i) grid::unitType(u[i]) == "null", NA); v <- numeric(n)
    v[!isn] <- vapply(which(!isn), function(i) grid::convertWidth(u[i], "in", valueOnly = TRUE), 0)
    v[isn] <- vapply(which(isn), function(i) as.numeric(u[i]), 0) / sum(vapply(which(isn), function(i) as.numeric(u[i]), 0)) * (total - sum(v[!isn])); v }
  win <- sizes(gt$widths, cw); left <- c(0, cumsum(win))[seq_along(win)]
  hin <- vapply(seq_along(gt$heights), function(i) if (grid::unitType(gt$heights[i]) == "null") NA_real_ else grid::convertHeight(gt$heights[i], "in", valueOnly = TRUE), 0)
  hin[is.na(hin)] <- (ch - sum(hin, na.rm = TRUE)) / sum(is.na(hin))
  pnl <- gt$layout[grepl("^panel", gt$layout$name), ]; pb <- pnl[pnl$t == max(pnl$t), ]; pb <- pb[order(pb$l), ]   # gtable names panels panel-<col>-<row>
  lay <- b$layout$layout; bot <- lay[lay$ROW == max(lay$ROW), ]; bot <- bot[order(bot$COL), ]
  grid::pushViewport(grid::viewport(gp = grid::gpar(fontsize = fs)))
  e <- do.call(rbind, lapply(seq_len(nrow(bot)), function(j) {
    pp <- b$layout$panel_params[[bot$PANEL[j]]]; rg <- pp$x$continuous_range; br <- pp$x$breaks; lb <- pp$x$get_labels()
    k <- !is.na(br); br <- br[k]; lb <- lb[k]; col <- pb$l[bot$COL[j]]
    x <- left[col] + (br - rg[1]) / diff(rg) * win[col]
    hw <- vapply(lb, function(s) grid::convertWidth(grid::stringWidth(s), "in", valueOnly = TRUE), 0, USE.NAMES = FALSE) / 2
    data.frame(col = bot$COL[j], lo = x - hw, hi = x + hw) }))
  grid::popViewport()
  between <- min(vapply(seq_len(nrow(bot) - 1L), function(k) min(e$lo[e$col == k + 1L]) - max(e$hi[e$col == k]), 0))
  within <- min(unlist(lapply(split(e, e$col), function(z) { z <- z[order(z$lo), ]; z$lo[-1] - z$hi[-nrow(z)] })))
  yr <- b$layout$panel_params[[1]]$y$continuous_range
  c(between = between * 72, within = within * 72, row = hin[pnl$t[1]] / diff(yr) * 72) }
# pass 1: measure the white border on a trial canvas; pass 2: the canvas whose trimmed figure fits the box at S_PRINT (the height binding,
# aimed 0.01 in under the box, so that every text prints at its size or a hair above, never below)
C1 <- BOX / S_PRINT + 0.3; P1 <- file.path(tempdir(), "figure21_pass1.tiff")
ggsave(P1, mk_print(S_PRINT), width = C1[1], height = C1[2], dpi = 300, compression = "lzw", bg = "white")
t1 <- d80(P1); border <- C1 - c(t1$cw, t1$ch) / 300
CAN <- round(c((BOX[1] - 0.04) / S_PRINT, (BOX[2] - 0.01) / S_PRINT) + border, 3)
TIF <- outp("figures", "Supplementary Appendix Figure 21.tiff")
ggsave(TIF, mk_print(S_PRINT), width = CAN[1], height = CAN[2], dpi = 300, compression = "lzw", bg = "white")
tn <- d80(TIF); S <- tn$scale
ti <- image_info(image_read(TIF))
cat(sprintf("canvas %.3f x %.3f in at 300 dpi = %d x %d px; trimmed %.3f x %.3f in; in the %.2f x %.2f in box it prints %.2f x %.2f in (scale %.4f, aimed %.4f), %.0f dpi at print\n",
            CAN[1], CAN[2], ti$width, ti$height, tn$cw / 300, tn$ch / 300, BOX[1], BOX[2], tn$w_in, tn$h_in, S, S_PRINT, 300 / S))
cat(sprintf("  white pixels between the drawing and each edge of the canvas: left %d, right %d, top %d, bottom %d (nothing touches an edge)\n",
            tn$edge[["left"]], tn$edge[["right"]], tn$edge[["top"]], tn$edge[["bottom"]]))
stopifnot(all(tn$edge > 0), S >= S_PRINT, S < S_PRINT * 1.004)

# ---- the preview: trimmed and fitted as the appendix does, at 127 pixels per inch (about the page at 100% zoom)
preview <- function(t, out) {
  im <- image_crop(t$img, geometry_area(t$cw, t$ch, t$x0, t$y0))
  pw <- round(t$w_in * 127); ph <- round(t$h_in * 127)
  pv <- image_resize(im, geometry_size_pixels(pw, ph, preserve_aspect = FALSE), filter = "Lanczos")
  image_write(pv, out, format = "png", density = "127x127", defines = c("png:exclude-chunk" = "date,tIME,tEXt,zTXt,iTXt"))
  c(w = t$w_in, h = t$h_in, px_w = pw, px_h = ph) }
PV <- outp("figures", "Supplementary Appendix Figure 21 (preview).png"); pn <- preview(tn, PV)
cat(sprintf("preview (127 ppi): %d x %d px (%.2f x %.2f in)\n", pn[["px_w"]], pn[["px_h"]], pn[["w"]], pn[["h"]]))

# ---- every text at print (pt), read from the grobs of the chart and of its print version
tb <- texts_of(p); ta <- texts_of(mk_print(S_PRINT))
stopifnot(identical(tb$labels, ta$labels), all(tb$pt_min == tb$pt_max), all(abs(ta$pt_min - ta$pt_max) < 1e-9))
TXT <- data.frame(text = unname(TXTNAME[tb$key]), labels = tb$labels, chart_pt = round(tb$pt_min, 2), canvas_pt = round(ta$pt_min, 2),
                  printed_pt = round(ta$pt_min * S, 2), aimed = unname(PR[tb$key]))
TXT <- TXT[order(TXT$printed_pt, TXT$chart_pt), ]
cat("texts (pt; 'labels' = the number of separate texts of that kind; no other text is drawn):\n")
op <- options(width = 200); print(TXT, row.names = FALSE); options(op)
stopifnot(all(ta$pt_min * S >= PR[ta$key] - 1e-9))
ord_ok <- all(outer(tb$pt_min, tb$pt_min, ">") <= outer(ta$pt_min, ta$pt_min, ">"))
cat("  order of sizes kept (every text that is larger than another in the chart is larger in print): ", ord_ok, "\n", sep = ""); stopifnot(ord_ok)
cat("  set on two lines, same words: the x axis title (", sub("\n", " / ", mk_print(S_PRINT)$labels$x, fixed = TRUE), ")\n", sep = "")
ga <- layout_gaps(mk_print(S_PRINT), CAN[1], CAN[2]) * S
cat(sprintf("x tick labels, in print: gap between the last label of one panel and the first of the next %.1f pt; smallest gap between neighbouring labels inside a panel %.1f pt; rows one every %.1f pt\n",
            ga[["between"]], ga[["within"]], ga[["row"]]))
stopifnot(ga[["between"]] > 3, ga[["within"]] > 3, ga[["row"]] > PR[["axis-l"]] + 1.5)

# ---- the values: the table, and what the console shows
TAB <- V[, .(target = as.character(type), sector = as.character(Ownership), start = Init, mode = Mode, row = label,
             main = be_main, first = fifelse(has1, v1, NA_real_), second = v2, change_first = c1, change_second = c2,
             none_first = o1, none_second = o2)]
TF <- outp("sensitivity", sprintf("tornado_values_s%d.csv", SAMPLE))
fwrite(TAB, TF)
cat(sprintf("\ndrawn: %d bars (%d lighter parts, %d darker), %d open circles; %s %s, preview %s; values %s %s\n", nrow(B),
            sum(B$part == "light"), sum(B$part == "dark"), nrow(O), basename(TIF), md5_8(TIF), md5_8(PV), basename(TF), md5_8(TF)))
xr <- range(c(B$xmin, B$xmax, O$x)); cat(sprintf("the x scale's data run from %+.2f to %+.2f km/h\n\n", xr[1], xr[2]))
cat("each row's changes from the main analysis (km/h; the lowest and the highest over the 16 panels, open circles counted at 5 km/h)\n")
for (k in ROWDEF$rkey) for (mo in MODES) {
  z <- V[rkey == k & Mode == mo]; cc <- c(z$c1, z$c2); cc <- cc[!is.na(cc)]
  cat(sprintf("  %-46s %-10s %+6.2f to %+6.2f   parts at zero %2d of %2d   open circles %2d\n", ROWDEF[rkey == k]$label, mo, min(cc), max(cc),
              sum(abs(cc) <= EPS), length(cc), sum(z$o1) + sum(z$o2)))
}
out <- V[rkey == "all" & !is.na(be_main) & ((!is.na(v1) & v1 > be_main + EPS) | (is.na(v2) | v2 < be_main - EPS))]
cat(sprintf("\nall together: curves with a main break-even outside the row's range: %d of %d\n", nrow(out), V[rkey == "all" & !is.na(be_main), .N]))
cat("\nevery value (km/h; NA = no break-even within the speeds modelled):\n")
print(TAB[, .(target, sector, start, mode, row, main = round(main, 2), first = round(first, 2), second = round(second, 2))], nrows = 500,
      row.names = FALSE)
