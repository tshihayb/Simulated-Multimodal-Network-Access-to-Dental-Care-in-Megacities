# travel_time_figures.R: the drawing code of the travel-time figures (functions only; sourced by Code/12_travel_time_figures.R).
#
#   Main Figures 2, 3 and 4: the mean travel time, the share of trips faster than driving (with the break-even speeds) and the
#     mean time saved over driving, by target and sector, against the average speed of the car, every 0.25 km/h from 5 to
#     80 km/h. FIG$mk_fig2(), FIG$mk_fig3() and FIG$mk_fig4() build them; draw_main_figures() passes them to be written
#     (16 x 9 in, 300 dpi).
#   Supplementary Appendix Figure 17: multimodal minus metro-only, the mean travel time and the mean time saved, taken from the
#     points Figures 2 and 4 plot (draw_differences()), then set at its printed size (print_size_difference_figure()).
#   The time-saved comparison quoted in the Results (time_saved_comparison()), and two checks: every plotted point equals its
#     input (check_points()), and Figure 3's break-even lines and labels are the break-even speeds (check_be()).
# The functions take the sample's tag: "unweighted" is the uniform sample (sample 1); "weighted" is the population-weighted
#   sample (sample 3), whose inputs are not public; its versions differ only in their titles and axis ranges.
# Packages: ggplot2, dplyr (with tibble), ggh4x (Figure 17's panels), viridisLite (the colours), ragg (the drawing device) and
#   magick (the white border from which the printed size is measured).

suppressWarnings(suppressMessages({ library(dplyr); library(ggplot2); library(magick) }))

# ---- the inputs, in the figures' layout ----
MODES <- c("Car", "Metro-only", "Multimodal")    # the curves drawn (step 10's best-mode curves are not drawn)
FIG_SPEEDS <- seq(5, 80, by = 0.25)               # the speeds drawn: every 0.25 km/h from 5 to 80 km/h (301 speeds)
# prep(): one sample's curves and break-even speeds from step 10, as the figures take them: the car, metro-only and multimodal
#   curves at the 301 speeds, sorted by target, mode, way to the first stop and speed; the metro-only and multimodal break-evens.
prep <- function(f_ev, f_be) {
  ev <- as.data.frame(readRDS(f_ev)); be <- read.csv(f_be, stringsAsFactors = FALSE)
  ev <- ev[ev$Mode %in% MODES & ev$speed %in% FIG_SPEEDS, ]; ev <- ev[order(ev$anchor, ev$Mode, ev$Init, ev$speed), ]; rownames(ev) <- NULL
  be <- be[be$Mode %in% MODES[-1], c("anchor", "Mode", "Init", "be")]
  list(ev_fine = ev, be = be) }

# ---- Figures 2 to 4: the colours, the theme and the drawing functions ----
#   PAL: the colours (plasma, as in the article; a grey set is kept for a black-and-white print); mk_fig2(): the mean travel
#   time (hours); mk_fig3(): the share of trips faster than the car (%), with the break-even speeds as vertical lines and
#   numbers (bold: by car to the first stop; italic: on foot); mk_fig4(): the mean time saved (hours; 0 to 7 h shown, 0 to 6 h
#   for the population-weighted sample); to_fd(): the curves and break-even speeds in the figures' layout.
#   Targets: Nearest, Specific (labelled "Median"), Farthest and Random; sectors: Private and Public.
FIG <- local({
  plasma3 <- viridisLite::plasma(3, end = 0.9)
  PAL <- list(
    colour = c("Car-only (direct to clinic)"="grey50", "Metro-only"=plasma3[1], "Multimodal"=plasma3[2]),
    grey   = c("Car-only (direct to clinic)"="grey72", "Metro-only"="grey10",    "Multimodal"="grey52"))
  amap <- tibble::tribble(~anchor,~Type,~Target,
    "nearest_priv","Private","Nearest","median_priv","Private","Specific","farthest_priv","Private","Farthest","random_priv","Private","Random",
    "nearest_pub","Public","Nearest","median_pub","Public","Specific","farthest_pub","Public","Farthest","random_pub","Public","Random")
  TARGET_LV <- c("Nearest","Specific","Farthest","Random")
  tlab2 <- labeller(Target = c(Nearest="Nearest", Specific="Median", Farthest="Farthest", Random="Random"))
  mode_lab2 <- c("Car-only (direct to clinic)"="Car to facility directly", "Metro-only"="Through metro-only", "Multimodal"="Through metro and/or bus (multimodal)")
  base_theme <- theme_bw(base_size=14) + theme(
    panel.grid.major=element_blank(), panel.grid.minor=element_blank(), panel.border=element_blank(),
    axis.line=element_blank(), axis.ticks=element_blank(), legend.position="bottom", legend.box="horizontal",
    plot.title=element_text(face="bold"), plot.subtitle=element_text(size=10), axis.title=element_text(face="bold"),
    legend.title=element_text(face="bold"), strip.text=element_text(face="bold"), strip.background=element_blank(),
    panel.spacing.x=unit(1,"lines"), panel.spacing.y=unit(1.4,"lines"), legend.key.width=unit(1.4,"cm"))
  .lt <- scale_linetype_manual(values=c("Car-initiated"="solid","Walk-initiated"="longdash"))
  .lt_pt <- 72.27/25.4
  make_key_twoline <- function(c1, c2) function(data, params, size) {      # legend key: two coloured segments with the key's line type
    lt <- data$linetype; if (is.null(lt) || length(lt)==0 || is.na(lt)) lt <- 1
    grid::gList(
      grid::segmentsGrob(0.05, 0.70, 0.95, 0.70, gp=grid::gpar(col=c1, lwd=1.3*.lt_pt, lty=lt)),
      grid::segmentsGrob(0.05, 0.30, 0.95, 0.30, gp=grid::gpar(col=c2, lwd=1.3*.lt_pt, lty=lt)))
  }
  .init_dummy <- function(yvar) {
    d <- data.frame(speed=NA_real_, Initiation=factor(c("Car-initiated","Walk-initiated"), levels=c("Car-initiated","Walk-initiated")))
    d[[yvar]] <- NA_real_; d
  }
  WT <- function(tag) if (tag=="weighted") "Weighted " else ""
  .alpha_mode <- function(grey) c("Car-only (direct to clinic)"=1, "Metro-only"=1, "Multimodal"=if (grey) 1 else 0.65)
  mk_fig2 <- function(fd, tag, grey=FALSE) {
    pal <- if(grey) PAL$grey else PAL$colour
    kt  <- make_key_twoline(unname(pal["Metro-only"]), unname(pal["Multimodal"]))
    dummy <- data.frame(speed=NA_real_, mean_time=NA_real_, Initiation=factor(c("Car-initiated","Walk-initiated"), levels=c("Car-initiated","Walk-initiated")))
    p <- ggplot(fd$d, aes(speed, mean_time/60)) +
      geom_line(aes(color=Mode_family,linetype=Initiation,alpha=Mode_family),linewidth=1.0, show.legend=c(colour=TRUE, linetype=FALSE)) +
      geom_line(data=dummy, aes(linetype=Initiation), colour=NA, na.rm=TRUE, key_glyph=kt, show.legend=c(colour=FALSE, linetype=TRUE)) +
      scale_color_manual(values=pal, labels=mode_lab2) + scale_alpha_manual(values=.alpha_mode(grey), guide="none")+.lt+
      scale_x_continuous(limits=c(5,80),breaks=seq(10,80,10)) +
      labs(title=sprintf("Mean Travel Time from %sRandom Point to Dental Facility by Target and Sector",WT(tag)),
           x="Average speed for car (km/h)", y="Mean travel time (hours)", color="Travel mode", linetype="Transit travel initiation") +
      base_theme +
      guides(color=guide_legend(order=1, override.aes=list(linewidth=1.3, alpha=1)), linetype=guide_legend(order=2)) +
      theme(axis.ticks = element_line(colour="grey45", linewidth=0.3), axis.ticks.length = unit(2.6,"pt"), legend.key.height = unit(0.75,"cm"))
    if (tag == "weighted")
      p + facet_grid(Type~Target, scales="fixed", labeller=tlab2, axes="all") + scale_y_continuous(breaks=seq(0,8,2)) + coord_cartesian(ylim=c(0,8))
    else
      p + facet_grid(Type~Target, scales="free_y", labeller=tlab2, axes="all")
  }
  mk_fig3 <- function(fd, tag, grey=FALSE) {
    pal <- if(grey) PAL$grey else PAL$colour
    dd <- fd$d %>% filter(Mode_family!="Car-only (direct to clinic)")
    .splay <- function(z) z %>% group_by(Type, Target) %>% mutate(be_lo=be50==min(be50), be_x=ifelse(be_lo, be50-1.2, be50+1.2), be_h=ifelse(be_lo, 1, 0)) %>% ungroup()
    bkc <- fd$be %>% filter(Initiation=="Car-initiated",  is.finite(be50)) %>% .splay()
    bkw <- fd$be %>% filter(Initiation=="Walk-initiated", is.finite(be50)) %>% .splay()
    ggplot(dd, aes(speed, pct)) +
      geom_hline(yintercept=50, color="grey80", linetype="dotted") +
      geom_vline(data=bkc, aes(xintercept=be50,color=Mode_family),linetype="dashed",linewidth=0.4,alpha=0.6,inherit.aes=FALSE,show.legend=FALSE) +
      geom_vline(data=bkw, aes(xintercept=be50,color=Mode_family),linetype="dotted",linewidth=0.4,alpha=0.55,inherit.aes=FALSE,show.legend=FALSE) +
      geom_text(data=bkc, aes(x=be_x, y=-6,    label=sprintf("%.0f",be50), color=Mode_family, hjust=be_h), vjust=0.5, size=3,   fontface="bold",   show.legend=FALSE, inherit.aes=FALSE) +
      geom_text(data=bkw, aes(x=be_x, y=-13, label=sprintf("%.0f",be50), color=Mode_family, hjust=be_h), vjust=0.5, size=2.7, fontface="italic", show.legend=FALSE, inherit.aes=FALSE) +
      geom_line(aes(color=Mode_family,linetype=Initiation,alpha=Mode_family),linewidth=1.0, show.legend=c(colour=TRUE, linetype=FALSE)) +
      geom_line(data=.init_dummy("pct"), aes(linetype=Initiation), colour=NA, na.rm=TRUE,
                key_glyph=make_key_twoline(unname(pal["Metro-only"]), unname(pal["Multimodal"])), show.legend=c(colour=FALSE, linetype=TRUE)) +
      facet_grid(Type~Target, labeller=tlab2, axes="all") + scale_color_manual(values=pal, labels=mode_lab2) + scale_alpha_manual(values=.alpha_mode(grey), guide="none")+.lt+
      scale_y_continuous(limits=c(-15,100),breaks=seq(0,100,20))+scale_x_continuous(limits=c(5,80),breaks=seq(10,80,10)) +
      labs(title=sprintf("Percentage of %sPublic Transit Trips Faster than Direct Driving by Target and Sector",WT(tag)),
           x="Average speed for car (km/h)", y="Percentage faster than car (%)", color="Travel mode", linetype="Transit travel initiation") +
      base_theme +
      guides(color=guide_legend(order=1, override.aes=list(linewidth=1.3, alpha=1)), linetype=guide_legend(order=2)) +
      theme(axis.ticks = element_line(colour="grey45", linewidth=0.3), axis.ticks.length = unit(2.6,"pt"), legend.key.height = unit(0.75,"cm"))
  }
  mk_fig4 <- function(fd, tag, grey=FALSE) {
    pal <- if(grey) PAL$grey else PAL$colour
    dd <- fd$d %>% filter(Mode_family!="Car-only (direct to clinic)")
    ytop <- if (tag=="weighted") 6 else 7
    ggplot(dd, aes(speed, saved)) +
      scale_x_continuous(limits=c(5,80),breaks=seq(10,80,10)) +
      labs(title=sprintf("Mean Time Saved by %sTransit over Direct Driving by Target and Sector",WT(tag)),
           x="Average speed for car (km/h)", y="Mean time saved (hours)") +
      geom_line(aes(color=Mode_family,linetype=Initiation,alpha=Mode_family),linewidth=1.0,na.rm=TRUE, show.legend=c(colour=TRUE, linetype=FALSE)) +
      geom_line(data=.init_dummy("saved"), aes(linetype=Initiation), colour=NA, na.rm=TRUE,
                key_glyph=make_key_twoline(unname(pal["Metro-only"]), unname(pal["Multimodal"])), show.legend=c(colour=FALSE, linetype=TRUE)) +
      facet_grid(Type~Target, scales="fixed", labeller=tlab2, axes="all") + scale_color_manual(values=pal, labels=mode_lab2) + scale_alpha_manual(values=.alpha_mode(grey), guide="none") + .lt +
      scale_y_continuous(breaks=seq(0,ytop,1)) + coord_cartesian(ylim=c(0,ytop)) +
      labs(color="Travel mode", linetype="Transit travel initiation") + base_theme +
      guides(color=guide_legend(order=1, override.aes=list(linewidth=1.3, alpha=1)), linetype=guide_legend(order=2)) +
      theme(axis.ticks = element_line(colour="grey45", linewidth=0.3), axis.ticks.length = unit(2.6,"pt"), legend.key.height = unit(0.75,"cm"))
  }
  # the curves on the 0.25 km/h grid and the exact break-evens, in the figures' layout
  to_fd <- function(ev, be) { e <- ev; e$Mode_family <- ifelse(e$Mode == "Car", "Car-only (direct to clinic)", e$Mode); e$Initiation <- ifelse(e$Init == "car", "Car-initiated", "Walk-initiated")
    e <- e[, c("anchor", "Mode_family", "Initiation", "speed", "mean_time", "pct", "saved")]
    b <- data.frame(anchor = be$anchor, Mode_family = be$Mode, Initiation = ifelse(be$Init == "car", "Car-initiated", "Walk-initiated"), be50 = be$be, stringsAsFactors = FALSE)
    fac <- function(x) x %>% mutate(Mode_family = factor(Mode_family, levels = c("Car-only (direct to clinic)", "Metro-only", "Multimodal")),
      Initiation = factor(Initiation, levels = c("Car-initiated", "Walk-initiated")), Target = factor(Target, levels = TARGET_LV), Type = factor(Type, levels = c("Private", "Public")))
    list(d = e %>% left_join(amap, by = "anchor") %>% fac(), be = b %>% left_join(amap, by = "anchor") %>% fac()) }
  environment() })

# draw_main_figures(): the three figures of one sample (travel time, share faster, time saved), each passed to sv(file, plot,
#   width, height) at 16 x 9 in. For the uniform sample ("unweighted") they are the article's Figures 2, 3 and 4.
draw_main_figures <- function(RES, tag, ids, sv) { fd <- FIG$to_fd(RES[[tag]]$ev_fine, RES[[tag]]$be)
  sv(paste0(ids[1], ".tiff"), FIG$mk_fig2(fd, tag, FALSE), 16, 9); sv(paste0(ids[2], ".tiff"), FIG$mk_fig3(fd, tag, FALSE), 16, 9); sv(paste0(ids[3], ".tiff"), FIG$mk_fig4(fd, tag, FALSE), 16, 9) }

# pivot_wider_base(): one column per value of names_from, filled from values_from, the other columns identifying a row (as
#   tidyr::pivot_wider(data, names_from = , values_from = ) does), in base R.
pivot_wider_base <- function(data, names_from, values_from) {    # tidyr::pivot_wider(data, names_from = , values_from = ) in base R
  nf <- deparse(substitute(names_from)); vf <- deparse(substitute(values_from))
  d  <- as.data.frame(data); ic <- setdiff(names(d), c(nf, vf))  # the other columns identify a row, in their order
  key <- do.call(paste, c(lapply(d[ic], function(v) if (is.double(v)) sprintf("%.17g", v) else as.character(v)), sep = "\r"))
  first <- !duplicated(key); row <- match(key, key[first])        # rows in order of first appearance, as tidyr
  out <- d[first, ic, drop = FALSE]; rownames(out) <- NULL
  for (m in unique(as.character(d[[nf]]))) {                      # one column per value, in order of first appearance, as tidyr
    sel <- d[[nf]] == m; stopifnot(!anyDuplicated(row[sel]))
    v <- d[[vf]][rep(NA_integer_, sum(first))]; v[row[sel]] <- d[[vf]][sel]; out[[m]] <- v }
  tibble::as_tibble(out) }

# ---- Supplementary Appendix Figure 17 (the uniform sample; Figure 18 is the population-weighted one) ----
# draw_differences(): for each sample in SAMPLES, the points that Figures 2 and 4 plot (in minutes), multimodal minus
#   metro-only at each speed, drawn in four rows (the mean travel time and the mean time saved, private and public) by target;
#   each figure is passed to sv(file, plot, width, height) at 16 x 13 in. Returns the differences, one table per sample.
draw_differences <- function(RES, SAMPLES, sv) {
  TL <- c(Nearest = "Nearest", Specific = "Median", Farthest = "Farthest", Random = "Random")
  pal <- FIG$PAL$colour
  plotted <- function(p, what) {          # the drawn points of a built figure, in minutes (both figures plot hours)
    b <- ggplot_build(p); L <- b$data[[1]]; lay <- b$layout$layout
    L$Type <- as.character(lay$Type[match(L$PANEL, lay$PANEL)]); L$Target <- as.character(lay$Target[match(L$PANEL, lay$PANEL)])
    L$mode <- names(pal)[match(L$colour, pal)]; L$Initiation <- c(solid = "Car-initiated", longdash = "Walk-initiated")[as.character(L$linetype)]
    stopifnot(!anyNA(L$mode), !anyNA(L$Initiation), !anyNA(L$Type), !anyNA(L$Target))
    L %>% filter(mode %in% c("Metro-only", "Multimodal"), is.finite(x), is.finite(y)) %>% transmute(Type, Target, mode, Initiation, speed = x, value = y * 60, measure = what) }
  diff_of <- function(P) P %>% pivot_wider_base(names_from = mode, values_from = value) %>% filter(is.finite(`Metro-only`), is.finite(Multimodal)) %>% mutate(diff = Multimodal - `Metro-only`)
  SECT <- c(Private = "#0D0887", Public = "#BF3984")
  th <- FIG$base_theme + theme(axis.ticks = element_line(colour = "grey45", linewidth = 0.3), axis.ticks.length = unit(2.6, "pt"), legend.key.height = unit(0.75, "cm"))
  TITLE <- "Difference in Mean Travel Time and Mean Time Saved, Multimodal minus Metro-only, by Target and Sector"
  ROWS <- c("Mean travel time,\nprivate", "Mean travel time,\npublic", "Mean time saved,\nprivate", "Mean time saved,\npublic")
  kt <- FIG$make_key_twoline(unname(SECT["Private"]), unname(SECT["Public"]))
  dummy <- data.frame(speed = NA_real_, diff = NA_real_, Initiation = factor(c("Car-initiated", "Walk-initiated"), levels = c("Car-initiated", "Walk-initiated")))
  out <- list()
  for (tg in SAMPLES) { fd <- FIG$to_fd(RES[[tg]]$ev_fine, RES[[tg]]$be)
    D <- diff_of(bind_rows(plotted(FIG$mk_fig2(fd, tg, FALSE), "time"), plotted(FIG$mk_fig4(fd, tg, FALSE), "saved")))
    id <- if (tg == "weighted") "Figure S18" else "Figure S17"; tt <- if (tg == "weighted") paste0(TITLE, "\n(Population-weighted)") else TITLE
    d <- D %>% mutate(Target = factor(Target, levels = FIG$TARGET_LV), Type = factor(Type, levels = c("Private", "Public")),
                      Initiation = factor(Initiation, levels = c("Car-initiated", "Walk-initiated")), row = factor(ROWS[(measure == "saved") * 2 + (Type == "Public") + 1], levels = ROWS))
    p <- ggplot(d, aes(speed, diff, colour = Type, linetype = Initiation)) + geom_hline(yintercept = 0, colour = "grey35", linewidth = 0.5) +
      geom_line(linewidth = 0.9, na.rm = TRUE, show.legend = c(colour = TRUE, linetype = FALSE)) +
      geom_line(data = dummy, aes(speed, diff, linetype = Initiation), colour = NA, na.rm = TRUE, inherit.aes = FALSE, key_glyph = kt, show.legend = c(colour = FALSE, linetype = TRUE)) +
      ggh4x::facet_grid2(row ~ Target, scales = "free_y", independent = "y", labeller = labeller(Target = TL), axes = "all") +
      scale_colour_manual(values = SECT) + FIG$.lt + scale_x_continuous(limits = c(5, 80), breaks = seq(10, 80, 10)) +
      labs(title = tt, x = "Average speed for car (km/h)", y = "Multimodal minus metro-only (minutes)", colour = "Sector", linetype = "Transit travel initiation") + th +
      guides(colour = guide_legend(order = 1, override.aes = list(linewidth = 1.3)), linetype = guide_legend(order = 2))
    sv(paste0(id, ".tiff"), p, 16, 13); out[[tg]] <- D }
  out }

# ---- the time-saved comparison quoted in the Results: multimodal against metro-only, from the time-saved rows of Figure 17 as
#      drawn, every plotted speed from 10 to 40 km/h, the median, farthest and random targets, both sectors, each way to the
#      first stop ----
# time_saved_comparison(): writes f_points (every point) and f_summary (for each way to the first stop: the points where the
#   multimodal trip saves more time than the metro-only trip, the same or less; the median gain; the largest gain and loss;
#   the farthest public target from 10 to 20 km/h), and prints the summary.
time_saved_comparison <- function(DIFF, f_points, f_summary) {
  SAMPLE <- c(unweighted = "uniform", weighted = "population-weighted"); TL <- c(Nearest = "Nearest", Specific = "Median", Farthest = "Farthest", Random = "Random")
  A <- bind_rows(lapply(names(DIFF), function(tg) DIFF[[tg]] %>% filter(measure == "saved") %>% mutate(sample = SAMPLE[[tg]], Target = unname(TL[Target]))))
  B <- A %>% filter(Target %in% c("Median", "Farthest", "Random"), speed >= 10 - 1e-9, speed <= 40 + 1e-9) %>% arrange(sample, Initiation, Target, Type, speed)
  # "the same" = numerically zero: the same journeys give exactly 0 or floating-point noise below 1e-12 min, every other point differs by 1e-9 min or more
  EPS <- 1e-9; ad <- abs(B$diff); stopifnot(!any(ad >= 1e-12 & ad < EPS))
  fmt_at <- function(r) sprintf("%+.2f min (%+.1f s) at %s %s, %.2f km/h", r$diff, 60 * r$diff, tolower(r$Target), tolower(r$Type), r$speed)
  stats <- function(S, label) { pos <- S$diff[S$diff >= EPS]; fp <- S %>% filter(Target == "Farthest", Type == "Public"); lo20 <- fp %>% filter(speed <= 20 + 1e-9, diff <= -EPS)
    data.frame(set = label, points = nrow(S), more = sum(S$diff >= EPS), same = sum(abs(S$diff) < EPS), less = sum(S$diff <= -EPS),
               median_positive_s = if (length(pos)) 60 * median(pos) else NA_real_, median_all_s = 60 * median(S$diff),
               largest_positive = if (length(pos)) fmt_at(S[which.max(S$diff), ]) else "none", largest_negative = if (any(S$diff <= -EPS)) fmt_at(S[which.min(S$diff), ]) else "none",
               farthest_public_points = nrow(fp), farthest_public_less = sum(fp$diff <= -EPS), farthest_public_less_10_20 = nrow(lo20),
               farthest_public_range_10_20 = if (nrow(lo20)) sprintf("%.2f to %.2f min", min(-lo20$diff), max(-lo20$diff)) else "none", stringsAsFactors = FALSE) }
  SETS <- list(c("uniform", "Car-initiated"), c("population-weighted", "Car-initiated"), c("uniform", "Walk-initiated"), c("population-weighted", "Walk-initiated"))
  R <- do.call(rbind, lapply(SETS, function(s) if (any(B$sample == s[1])) stats(B %>% filter(sample == s[1], Initiation == s[2]), paste(s[2], s[1]))))
  write.csv(B %>% transmute(sample, initiation = Initiation, target = Target, sector = Type, speed, metro_only_min = `Metro-only`, multimodal_min = Multimodal, diff_min = diff),
            f_points, row.names = FALSE)
  write.csv(R, f_summary, row.names = FALSE)
  print(R, row.names = FALSE) }

# ---- checks: every plotted point against its input; Figure 3's break-even lines and labels ----
# check_points(): the points of a figure's curves (as ggplot draws them) against the input (yv: the column; div: the figure's
#   own arithmetic, as Figure 2 plots mean_time / 60); returns the points, the undefined ones and the largest gap.
# check_be(): Figure 3's vertical lines against the break-even speeds, and its labels against the speeds rounded.
curve_layer <- function(p) which(vapply(p$layers, function(l) inherits(l$geom, "GeomLine") && inherits(l$data, "waiver"), NA))[1]
check_points <- function(p, fd, yv, div, pal, with_car) {     # div: the figure's own arithmetic (Figure 2 plots mean_time/60)
  b <- ggplot_build(p); L <- b$data[[curve_layer(p)]]; lay <- b$layout$layout
  L$Type <- as.character(lay$Type[match(L$PANEL, lay$PANEL)]); L$Target <- as.character(lay$Target[match(L$PANEL, lay$PANEL)])
  L$Mode_family <- names(pal)[match(L$colour, pal)]; L$Initiation <- c(solid = "Car-initiated", longdash = "Walk-initiated")[as.character(L$linetype)]
  stopifnot(!anyNA(L$Mode_family), !anyNA(L$Initiation), !anyNA(L$Type), !anyNA(L$Target))
  E <- fd$d %>% mutate(across(c(Type, Target, Mode_family, Initiation), as.character)) %>% as.data.frame()
  if (!with_car) E <- E[E$Mode_family != "Car-only (direct to clinic)", ]
  E$y_exp <- E[[yv]] / div
  M <- merge(L[, c("Type", "Target", "Mode_family", "Initiation", "x", "y")], E[, c("Type", "Target", "Mode_family", "Initiation", "speed", "y_exp")],
             by.x = c("Type", "Target", "Mode_family", "Initiation", "x"), by.y = c("Type", "Target", "Mode_family", "Initiation", "speed"), all = TRUE)
  stopifnot(nrow(M) == nrow(E), nrow(M) == nrow(L), identical(is.finite(M$y), is.finite(M$y_exp)))
  f <- is.finite(M$y); c(points = sum(f), undefined = sum(!f), max_gap = if (any(f)) max(abs(M$y[f] - M$y_exp[f])) else 0) }
check_be <- function(p, fd) {
  b <- ggplot_build(p)
  vl <- which(vapply(p$layers, function(l) inherits(l$geom, "GeomVline"), NA)); tx <- which(vapply(p$layers, function(l) inherits(l$geom, "GeomText"), NA))
  got_v <- sort(unlist(lapply(vl, function(k) b$data[[k]]$xintercept))); exp_v <- sort(fd$be$be50[is.finite(fd$be$be50)])
  got_t <- unname(sort(unlist(lapply(tx, function(k) as.character(b$data[[k]]$label))))); exp_t <- sort(sprintf("%.0f", exp_v))
  c(lines = length(got_v), lines_gap = if (length(got_v) == length(exp_v)) max(abs(got_v - exp_v), 0) else NA, labels_equal = identical(got_t, exp_t)) }

# ---- the printed size of Appendix Figure 17 ----
# The appendix prints each figure inside a box of 7.9 x 9.75 in (BOX), after trimming its white border: fit_to_box() takes a
#   figure file, flattens it on white, counts every pixel darker than grey 250 as content, keeps 0.04 in of white around it and
#   returns the trimmed size and the scale at which it fits the box (printed inch per pixel times the resolution).
BOX <- c(7.9, 9.75)
fit_to_box <- function(f) {                                          # flattened on white; grey below 250 is content; 0.04 in kept; fitted in BOX
  img <- image_read(f)[1]; img <- image_flatten(image_background(img, "white"))
  info <- image_info(img); W <- info$width; H <- info$height
  d <- image_data(image_convert(img, colorspace = "gray"), channels = "gray")
  g0 <- matrix(as.integer(as.vector(unclass(d))), nrow = W, ncol = H); kk <- g0 < 250; rm(d, g0)
  xs <- which(rowSums(kk) > 0); ys <- which(colSums(kk) > 0); rm(kk)
  dens <- suppressWarnings(as.numeric(strsplit(as.character(image_info(image_read(f)[1])$density), "x")[[1]][1])); if (!is.finite(dens) || dens < 50) dens <- 300
  pd <- round(0.04 * dens)
  x0 <- max(0, min(xs) - 1 - pd); x1 <- min(W, max(xs) + pd); y0 <- max(0, min(ys) - 1 - pd); y1 <- min(H, max(ys) + pd)
  cw <- x1 - x0; ch <- y1 - y0; si <- min(BOX[1] / cw, BOX[2] / ch)
  list(img = image_crop(img, geometry_area(cw, ch, x0, y0)), W = W, H = H, dens = dens, cw = cw, ch = ch, w_in = cw * si, h_in = ch * si, scale = si * dens) }

# lay(): the layout of a figure on a canvas of w x h in (ragg, 300 dpi, as ggsave draws): the fixed heights, the number of
#   panel rows, the space left of the panels, and the widths of the title and of the keys (in).
# th_size(): the size (pt) of every text of a figure, as drawn on its canvas.
lay <- function(p, w, h) {
  tf <- tempfile(fileext = ".png"); ragg::agg_png(tf, width = w, height = h, units = "in", res = 300, background = "white")
  on.exit({ invisible(grDevices::dev.off()); unlink(tf) }, add = TRUE)
  gt <- ggplotGrob(p); hs <- gt$heights; nul <- grid::unitType(hs) == "null"
  pn <- gt$layout[grepl("^panel", gt$layout$name), ]; lft <- sum(grid::convertWidth(gt$widths[seq_len(min(pn$l) - 1L)], "in", valueOnly = TRUE))
  gw <- function(nm) { j <- which(gt$layout$name == nm); if (length(j) != 1L) return(NA_real_); grid::convertWidth(grid::grobWidth(gt$grobs[[j]]), "in", valueOnly = TRUE) }
  c(fixed = sum(grid::convertHeight(hs[!nul], "in", valueOnly = TRUE)), rows = sum(as.numeric(hs[nul])), panel_left = lft,
    title_w = gw("title"), legend_w = gw("guide-box-bottom")) }
th_size <- function(p) { th <- ggplot2:::plot_theme(p)
  EL <- c("figure title" = "plot.title", "strip texts, top" = "strip.text.x.top", "strip texts, right" = "strip.text.y.right", "axis title, x" = "axis.title.x.bottom",
          "axis title, y" = "axis.title.y.left", "key titles" = "legend.title", "tick labels, x" = "axis.text.x.bottom", "tick labels, y" = "axis.text.y.left", "key labels" = "legend.text")
  s1 <- vapply(EL, function(e) calc_element(e, th)$size, 0)
  tl <- Filter(function(l) inherits(l$geom, "GeomText"), p$layers)
  s2 <- vapply(tl, function(l) l$aes_params$size * .pt, 0); names(s2) <- vapply(tl, function(l) sprintf("break-even numbers, %s", c(bold = "car-initiated (bold)", italic = "walk-initiated (italic)")[[l$aes_params$fontface]]), "")
  c(s1, s2) }

# The printed sizes: S_PRINT is the printed inch per canvas inch at which the figures' tick and key labels (0.8 of their 14 pt
#   base) print at 8 pt; PR holds the printed sizes (pt) of the texts; cp() turns a printed size into the canvas size.
# mk_print(): the figure with its texts at those sizes; Figures 17 and 18: the title on two lines (the same words).
S_PRINT <- 8 / (14 * 0.8)                                       # printed inch per canvas inch: the tick and key labels (0.8 x 14 pt) print at 8 pt
PR <- c(small = 8, axis_title = 9.5, strip = 10.5, fig_title = 11)   # printed pt
cp <- function(x) x / S_PRINT                                     # canvas pt for a printed size
mk_print <- function(k, p) {
  q <- p + theme(axis.text = element_text(size = cp(PR[["small"]])), legend.text = element_text(size = cp(PR[["small"]])),
                 axis.title = element_text(size = cp(PR[["axis_title"]])), legend.title = element_text(size = cp(PR[["axis_title"]])),
                 strip.text = element_text(size = cp(PR[["strip"]])), plot.title = element_text(size = cp(PR[["fig_title"]])))
  if (k %in% c("S17", "S18")) { old <- q$labels$title; flat <- gsub("\n", " ", old, fixed = TRUE)          # the title on two lines, same words
    stopifnot(grepl("Metro-only, by Target", flat, fixed = TRUE)); nw <- sub("Metro-only, by Target", "Metro-only,\nby Target", flat, fixed = TRUE)
    stopifnot(identical(gsub("\n", " ", nw, fixed = TRUE), flat)); q <- q + labs(title = nw) }
  q }

# print_size_difference_figure(): sets Figure 17 (k = "S17"; "S18" for the population-weighted Figure 18) at its printed size
#   and writes it to TIF (300 dpi, RGB, LZW). p: the figure as draw_differences() makes it (16 x 13 in).
#   The canvas is chosen so that, trimmed and fitted to the box, the tick and key labels print at 8 pt (S_PRINT); every line,
#   key and space grows with them, in the same proportions. The height: each panel row prints at least as tall as it did at
#   16 x 13 in and tall enough for its two-line row label on the right. The width: pass 1 measures the white border at the
#   sides; pass 2 is the canvas whose trimmed width just fits the box. The larger texts print at 9.5 pt (axis and key titles),
#   10.5 pt (panel titles) and 11 pt (the figure title, set on two lines, same words, as one line would run past the edge).
print_size_difference_figure <- function(k, p, TIF) {
  w0 <- 16; h0 <- 13                                              # the figure's size before it was set for the printed page
  OLD <- tempfile(fileext = ".tiff"); ggsave(OLD, p, width = w0, height = h0, dpi = 300, bg = "white", compression = "lzw")
  s0 <- fit_to_box(OLD)$scale; unlink(OLD)                        # the scale at which the box printed it at that size
  p0 <- p; q <- mk_print(k, p)
  L0 <- lay(p0, w0, h0); hp0 <- (h0 - L0[["fixed"]]) / L0[["rows"]]                       # one panel row on the old canvas (in)
  old_row <- hp0 * s0; target_row <- old_row                                                # printed (in): kept
  WT <- BOX[1] / S_PRINT + 0.3; Lt <- lay(q, WT, 8)
  if (k %in% c("S17", "S18")) {                                   # the row labels on the right (two lines each), at print, against a panel row
    rl <- unlist(strsplit(levels(p$data$row), "\n", fixed = TRUE))
    tf <- tempfile(fileext = ".png"); ragg::agg_png(tf, width = 4, height = 4, units = "in", res = 300)
    lw <- max(vapply(rl, function(z) grid::convertWidth(grid::grobWidth(grid::textGrob(z, gp = grid::gpar(fontsize = cp(PR[["strip"]]), fontface = "bold"))), "in", valueOnly = TRUE), 0))
    invisible(grDevices::dev.off()); unlink(tf)
    target_row <- max(target_row, lw * S_PRINT + 2 * 0.8 * 7 / 72 * S_PRINT) }
  H2 <- round(Lt[["fixed"]] + Lt[["rows"]] * target_row / S_PRINT, 3)
  # pass 1: the white border trimmed at the sides; pass 2: the canvas whose trimmed width is just inside the box at S_PRINT
  T1 <- tempfile(fileext = ".tiff"); ggsave(T1, q, width = WT, height = H2, dpi = 300, compression = "lzw", bg = "white")
  z1 <- fit_to_box(T1); z1$img <- NULL; border <- WT - z1$cw / z1$dens; unlink(T1)
  W2 <- round((BOX[1] - 0.02) / S_PRINT + border, 3)
  ggsave(TIF, q, width = W2, height = H2, dpi = 300, compression = "lzw", bg = "white")
  z2 <- fit_to_box(TIF); z2$img <- NULL; S <- z2$scale; ii <- image_info(image_read(TIF)); L2 <- lay(q, W2, H2)
  stopifnot(S >= S_PRINT, z2$h_in <= BOX[2], !ii$matte)
  b <- th_size(q); stopifnot(min(b * S) >= 8)                     # every text prints at 8 pt or more
  cat(sprintf("   %s: canvas %.3f x %.3f in at 300 dpi = %d x %d px; trimmed and fitted to the %.1f x %.2f in box it prints %.2f x %.2f in (scale %.4f, aimed %.4f); panel rows print %.2f in tall (%.2f at 16 x 13 in); smallest text %.2f pt\n",
              basename(TIF), W2, H2, ii$width, ii$height, BOX[1], BOX[2], z2$w_in, z2$h_in, S, S_PRINT, (H2 - L2[["fixed"]]) / L2[["rows"]] * S, old_row, min(b * S)))
  invisible(c(width = W2, height = H2, scale = S)) }
