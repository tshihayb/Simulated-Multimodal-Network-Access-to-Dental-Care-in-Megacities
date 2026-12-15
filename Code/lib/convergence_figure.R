# convergence_figure.R: the Monte Carlo convergence of the random-target estimates and its figure (functions and settings only;
#   sourced by Code/15_monte_carlo_convergence_figure.R). Supplementary Appendix Figure 7.
#
#   Each home has 10 random targets per sector (private and public), drawn without replacement. For three measures (the road
#   distance, the metro-only total chain and the multimodal total best path, km), prep_tag() computes, for each sector:
#   - the estimate theta: each home's mean over its eligible draws (those with a value), then the mean over the homes with at
#     least one eligible draw;
#   - the Monte Carlo standard error with m draws per home: sqrt(sbar2W / (N pbar m)), where sbar2W is the mean within-home
#     variance of the draws, N the homes and pbar the share of draws that are eligible; with m from 1 to 100, both with
#     replacement and without replacement (times the finite-population correction 1 - m / M, M the facilities of the sector:
#     732 private, 34 public);
#   - the running estimate: the draws of each home in a random order (seed 7), the cumulative mean after m draws, averaged over
#     the homes, with its 95% band (theta plus or minus 1.96 standard errors).
#   FPC() and the script then keep the draws as made (without replacement); mk_wor() draws the figure: the running estimate
#   (left) and the Monte Carlo error (right), one row per measure, from RUNwb, MCwb, ann10wb and AGGb, which the script sets.
#   mk_print() and print_canvas() set it at its printed size.
# Packages: dplyr and tidyr (with tibble), ggplot2, patchwork (the two panels side by side) and magick (the white border).

suppressWarnings(suppressMessages({ library(dplyr); library(tidyr); library(ggplot2); library(patchwork); library(magick) }))

# ---- colours, labels, the measures and the theme ----
plasma3  <- viridisLite::plasma(3, end = 0.9)
PAL_COL  <- c(random_priv = unname(plasma3[1]), random_pub = unname(plasma3[2]))
PAL_GREY <- c(random_priv = "grey10",           random_pub = "grey52")
LAB_T    <- c(random_priv = "Random private-facility target", random_pub = "Random public-facility target")
M_FAC    <- c(random_priv = 732, random_pub = 34)   # facilities per ownership (for FPC)
WLV      <- c("Uniform (unweighted)", "Population-weighted")
DT_LV    <- c("random_priv", "random_pub")
METRICS  <- tibble::tribble(
  ~mkey,   ~mcol,                 ~mlab,
  "road",  "road_dist_m",         "Road distance",
  "metro", "metro_only_total_m",  "Metro-only total chain",
  "multi", "multi_total_m",       "Multimodal total best path")
MLV <- METRICS$mlab

base_theme <- theme_bw(base_size = 13) + theme(
  panel.grid.major = element_blank(), panel.grid.minor = element_blank(), panel.border = element_blank(),
  axis.line = element_blank(), axis.ticks = element_line(colour = "grey45", linewidth = 0.3),
  axis.ticks.length = unit(2.4, "pt"), legend.position = "bottom", legend.box = "vertical",
  plot.title = element_text(face = "bold"), plot.subtitle = element_text(size = 9),
  axis.title = element_text(face = "bold"), legend.title = element_text(face = "bold"),
  strip.text = element_text(face = "bold", size = 9.5), strip.background = element_blank(),
  panel.spacing.x = unit(1, "lines"), panel.spacing.y = unit(1.1, "lines"), legend.key.width = unit(1.3, "cm"))

# ---- prep_tag(): the statistics of one sample ("unweighted": the uniform sample), per measure, from its trips in FRAMES[[tag]]
#      (one row per draw: home rp_id, sector dest_type, draw k, clinic and the three measures in metres; set by the script) ----
SEED <- list(draws_convergence = 7L)             # the seed of the running estimate's random order of the draws
prep_tag <- function(tag, seed = SEED$draws_convergence) {
  res <- FRAMES[[tag]] %>%
    filter(grepl("^random", dest_type))
  RUN <- list(); MC <- list(); AGG <- list()
  for (i in seq_len(nrow(METRICS))) {
    mk <- METRICS$mkey[i]; mc <- METRICS$mcol[i]; ml <- METRICS$mlab[i]
    d <- res %>% transmute(dest_type = factor(dest_type, levels = DT_LV), rp_id, km = .data[[mc]] / 1000)
    po <- d %>% filter(is.finite(km)) %>% group_by(dest_type, rp_id) %>%
      summarise(mbar = mean(km), s2 = if (n() > 1) var(km) else NA_real_, ni = n(), .groups = "drop")
    agg <- po %>% group_by(dest_type) %>%
      summarise(theta = mean(mbar), sbar2W = mean(s2, na.rm = TRUE),
                Norig = n(), pbar = mean(ni) / 10, elig = sum(ni), .groups = "drop")
    # MCSE vs m (1..100), with + without replacement (WOR capped at M facilities)
    mc_curve <- agg %>% crossing(m = 1:100, scheme = c("With replacement", "Without replacement")) %>%
      mutate(Mf = M_FAC[as.character(dest_type)],
             fpc = ifelse(scheme == "Without replacement", pmax(1 - m / Mf, 0), 1),
             mcse = sqrt(sbar2W / (Norig * pbar * m)) * sqrt(fpc), pct = 100 * mcse / theta) %>%
      filter(!(scheme == "Without replacement" & m > Mf))
    # running estimate over eligible draws (random within-origin order)
    set.seed(seed)
    run <- d %>% group_by(dest_type, rp_id) %>% mutate(ord = sample.int(n())) %>%
      arrange(ord, .by_group = TRUE) %>%
      mutate(ce = cumsum(is.finite(km)), cs = cumsum(ifelse(is.finite(km), km, 0)),
             cummean = ifelse(ce > 0, cs / ce, NA_real_)) %>%
      group_by(dest_type, ord) %>% summarise(est = mean(cummean, na.rm = TRUE), .groups = "drop") %>%
      rename(m = ord) %>% left_join(agg, by = "dest_type") %>%
      mutate(mcse_m = sqrt(sbar2W / (Norig * pbar * m)), lo = theta - 1.96 * mcse_m, hi = theta + 1.96 * mcse_m)
    RUN[[mk]] <- run %>% mutate(mkey = mk, mlab = ml)
    MC[[mk]]  <- mc_curve %>% mutate(mkey = mk, mlab = ml)
    AGG[[mk]] <- agg %>% mutate(mkey = mk, mlab = ml)
  }
  tag_w <- if (tag == "unweighted") WLV[1] else WLV[2]
  list(run = bind_rows(RUN) %>% mutate(weighting = tag_w),
       mc  = bind_rows(MC)  %>% mutate(weighting = tag_w),
       agg = bind_rows(AGG) %>% mutate(weighting = tag_w))
}

# row_lab(): the figure's row of each statistic (sample and measure, on two lines)
row_lab <- function(df) df %>% mutate(row = factor(paste0(weighting, "\n", mlab),
  levels = as.vector(t(outer(WLV, MLV, function(w, m) paste0(w, "\n", m))))))

# ---- the draws as made (without replacement) ----
# FPC(): the finite-population correction of the standard error, sqrt(1 - m / M), M the facilities of the sector.
FPC <- function(dt, m) sqrt(pmax(1 - m / M_FAC[as.character(dt)], 0))

# mk_wor(): the figure: left, the running estimate with its band and the estimate (dashed); right, the Monte Carlo standard
#   error against the draws per home, with a note of its value at 10 draws (km and percent of the estimate).
mk_wor <- function(grey = FALSE) {
  pal <- if (grey) PAL_GREY else PAL_COL
  pA <- ggplot(RUNwb, aes(m, est, colour = dest_type, fill = dest_type)) +
    geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.15, colour = NA) +
    geom_hline(data = AGGb, aes(yintercept = theta, colour = dest_type), linetype = "dashed", linewidth = 0.35, alpha = 0.5) +
    geom_line(linewidth = 0.8) + geom_point(size = 1.2) +
    scale_colour_manual(values = pal, labels = LAB_T, name = NULL) +
    scale_fill_manual(values = pal, guide = "none") + scale_x_continuous(breaks = c(1, 4, 7, 10)) +
    facet_grid(row ~ ., scales = "free_y", switch = "y") +
    labs(title = "Convergence of the estimate", subtitle = "Running estimate (axis zoomed to the Monte Carlo scale).",
         x = "Draws per origin (m)", y = "Estimated mean (km)") +
    base_theme + theme(strip.placement = "outside", strip.text.y.left = element_text(angle = 0, size = 8.5))
  pB <- ggplot(MCwb, aes(m, mcse)) +
    geom_vline(xintercept = 10, linetype = "dotted", colour = "grey55", linewidth = 0.35) +
    geom_line(aes(colour = dest_type), linewidth = 0.8) +
    geom_text(data = ann10wb, aes(x = 10, y = mcse, label = lab), inherit.aes = FALSE, colour = "grey25", size = 2.3, hjust = -0.05, vjust = -0.8) +
    scale_colour_manual(values = pal, labels = LAB_T, name = NULL, guide = "none") +
    scale_x_continuous(breaks = c(1, 10, 50, 100)) + scale_y_continuous(expand = expansion(mult = c(0.03, 0.16))) +
    facet_grid(row ~ ., scales = "free_y") +
    labs(title = "Monte Carlo error", subtitle = "SE of the origin-aggregated mean; draws without replacement.",
         x = "Draws per origin (m)", y = "Monte Carlo standard error (km)") +
    base_theme + theme(strip.text.y = element_blank())
  (pA | pB) + plot_layout(guides = "collect") +
    plot_annotation(title = "Monte Carlo Convergence of the Random-Target Spatial Accessibility Estimate, by Metric",
                    theme = theme(plot.title = element_text(face = "bold", size = 14))) &
    theme(legend.position = "bottom", legend.key.height = unit(0.72, "cm")) }

# ---- the printed size ----
# The appendix prints the figure inside a box of at most 7.9 x 9.6 in (BOX), after trimming its white border. S_PRINT is the
#   printed inch per canvas inch at which the tick and key labels (0.8 of the 13 pt base) print at 8 pt; every line, point,
#   band, key and space grows with them, in the same proportions. mk_print(s): the figure with its texts at their printed
#   sizes (PR; the notes at 10 draws, the row labels on the left and the panel subtitles at 8 pt; each subtitle on two lines,
#   the same words, as at 8 pt it is wider than its panel). trim_in(): a figure file's size without its white border (in).
BOX     <- c(7.9, 9.6)                       # the appendix's figure box (in), after the white border is trimmed
S_PRINT <- 8 / (13 * 0.8)                    # printed inch per canvas inch: the tick and key labels (0.8 x 13 pt) print at 8 pt
PR      <- c(small = 8, axis_title = 9.5, panel_title = 10.5, fig_title = 11)   # printed pt
mk_print <- function(s) {
  cp  <- function(p) p / s                   # canvas pt for a printed size
  fig <- mk_wor(FALSE) & theme(axis.text = element_text(size = cp(PR[["small"]])), legend.text = element_text(size = cp(PR[["small"]])),
                               plot.subtitle = element_text(size = cp(PR[["small"]])), strip.text.y.left = element_text(size = cp(PR[["small"]])),
                               axis.title = element_text(size = cp(PR[["axis_title"]])), plot.title = element_text(size = cp(PR[["panel_title"]])))
  fig$patches$annotation$theme <- fig$patches$annotation$theme + theme(plot.title = element_text(size = cp(PR[["fig_title"]])))
  L <- fig[[2]]$layers[[3]]; stopifnot(inherits(L$geom, "GeomText"), isTRUE(all.equal(L$aes_params$size, 2.3)))
  L$aes_params$size <- cp(PR[["small"]]) / .pt   # the notes at 10 draws (mm)
  # at 8 pt each subtitle is wider than its panel (the right one ran past the figure's edge, the two nearly met): each on two lines, same words
  for (i in 1:2) { old <- fig[[i]]$labels$subtitle; brk <- c("Running estimate (", "mean; draws")[i]; stopifnot(grepl(brk, old, fixed = TRUE))
    new <- sub(brk, c("Running estimate\n(", "mean;\ndraws")[i], old, fixed = TRUE); stopifnot(identical(gsub("\n", " ", new, fixed = TRUE), old))
    fig[[i]] <- fig[[i]] + labs(subtitle = new) }
  fig }
trim_in <- function(f) { ti <- image_info(image_repage(image_trim(image_read(f), fuzz = 2))); c(ti$width, ti$height) / 300 }

# print_canvas(): draws the figure at its printed size into TIF (300 dpi, RGB, LZW). Pass 1 measures the white border the
#   layout leaves on a trial canvas; pass 2 is the canvas whose trimmed figure is the box at S_PRINT. Returns the canvas (in),
#   the trimmed size (in) and the scale at which it prints.
print_canvas <- function(TIF) {
  C1 <- BOX / S_PRINT + 0.3; P1 <- tempfile(fileext = ".tiff")
  ggsave(P1, mk_print(S_PRINT), width = C1[1], height = C1[2], dpi = 300, compression = "lzw", bg = "white")
  border <- C1 - trim_in(P1); unlink(P1)
  CAN <- round(c((BOX[1] - 0.02) / S_PRINT, BOX[2] / S_PRINT) + border, 3)
  ggsave(TIF, mk_print(S_PRINT), width = CAN[1], height = CAN[2], dpi = 300, compression = "lzw", bg = "white")
  TR <- trim_in(TIF); S <- min(BOX / TR); PRINTED <- TR * S
  list(canvas = CAN, trimmed = TR, scale = S, printed = PRINTED) }
