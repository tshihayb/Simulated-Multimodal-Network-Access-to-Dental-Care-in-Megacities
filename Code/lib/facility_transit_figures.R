# facility_transit_figures.R: the panel code of Supplementary Appendix Figures 11 to 14. Sourced by Code/22_facility_transit_figures.R.
#
# facility_figure_parts(fac, clinics_with_nearest) runs the figure code of the earlier, two-row version of these figures (Sections 14
# and 15 of the analysis script of version 1.0.0 of this repository) on the data it is given, and returns the environment that holds
# its tables (df_final, net_joined, df_net_*), panel functions (make_plot_net, calc_cumulative, get_labels), themes (annot_theme,
# cumul_theme, global_theme, legend_override), subtitle (sub_text) and category levels, from which Code/22 builds the final figures.
#   fac: one row per facility and stop type ("bus stop" or "metro station"): id, type, net_km_c2s (the road distance from the
#     facility to its nearest stop or station, km) and net_km_s2c (from the stop or station to the facility, km);
#   clinics_with_nearest: one row per facility: id, with_dental_services, private_or_public, type_with_dental, new_region, and
#     nearest_bus_m and nearest_metro_m (the straight-line distances to the stop and station, m).
# The code also draws its own eight figures (the straight-line and the two-row road figures) into a temporary folder; they are not
# kept. Drawing them first matters for the final files only to the pixel: ragg reuses, for later drawings in the same R session, the
# text measurements it made at a text's first drawing, so the final files' text sits where it sat when they were made.
# tidyr's pivot_longer and expand_grid are replaced by the two short functions below, which give the same rows in the same order.

# ---- the two tidyr functions the figure code calls
pivot_longer_base <- function(data, cols, names_to, values_to) {      # tidyr's order: row by row, the chosen columns in the order given
  nm <- names(dplyr::select(as.data.frame(data), {{ cols }})); keep <- setdiff(names(data), nm); n <- nrow(data); k <- length(nm)
  out <- tibble::as_tibble(data[rep(seq_len(n), each = k), keep, drop = FALSE])
  out[[names_to]] <- rep(nm, times = n)
  out[[values_to]] <- as.vector(t(as.matrix(as.data.frame(data)[nm])))
  out }
expand_grid_base <- function(...) {                                   # tidyr's order: the first argument varies slowest
  a <- list(...); n <- lengths(a)
  out <- lapply(seq_along(a), function(i) rep(rep(a[[i]], each = prod(n[-seq_len(i)])), times = prod(n[seq_len(i - 1L)])))
  names(out) <- names(a); tibble::as_tibble(out) }

# ---- the figure code, run on the data given; FIGS: the temporary folder for its own figures
facility_figure_parts <- function(fac, clinics_with_nearest, FIGS = file.path(tempdir(), "earlier_layout"), SEED = list(figure_jitter = 1234L)) {
  dir.create(FIGS, recursive = TRUE, showWarnings = FALSE)
  set.seed(SEED$figure_jitter)
  # ---- part 1 (Section 14 of the analysis script of version 1.0.0): the distance from each facility to its nearest bus stop
  # and metro station, in a straight line and by road, by sector, region and subtype (violins)


  # ==============================================================================
  # 1. FONT & STYLE CONFIGURATION
  # ==============================================================================

  # --- Font Family ---
  FONT_FAMILY <- "sans" # "sans" (Arial), "serif" (Times), "mono" (Courier)

  # --- Text Sizes ---
  SIZE_SUPER_TITLE <- 34   # Main Figure Title
  SIZE_SUB_TITLE   <- 28   # Panel Titles / Subtitles
  SIZE_TAG         <- 50   # Panel Tags (A, B, C, D)
  SIZE_FACET       <- 24   # Facet Labels ("Bus", "Metro")
  SIZE_AXIS_TITLE  <- 20   # Axis Labels ("Distance (km)")
  SIZE_AXIS_TEXT   <- 18   # Tick Labels
  SIZE_MEAN_TEXT   <- 6    # Mean Value Labels (Numbers above diamonds)

  # --- Boldness ---
  FACE_SUPER_TITLE <- "bold"
  FACE_SUB_TITLE   <- "bold"
  FACE_TAG         <- "bold"
  FACE_FACET       <- "bold"
  FACE_AXIS_TITLE  <- "bold"
  FACE_AXIS_TEXT   <- "plain"

  # ==============================================================================
  # 2. DATA PREPARATION
  # ==============================================================================

  # --- A. Load Actual Network Distances ---
  # the road distances between each facility and its nearest bus stop and metro station, one row per facility and stop type
  res_robust <- list(results = list(comparison_all = fac))
  comparison_all <- res_robust$results$comparison_all

  # one row per facility and stop type
  net_data <- comparison_all %>%
    mutate(id = as.character(id), type = tolower(trimws(type))) %>%
    group_by(id, type) %>% 
    slice(1) %>% 
    ungroup() %>%
    select(id, type, net_km_c2s, net_km_s2c)

  # --- B. Load Geometric Data ---

  clinics_df <- clinics_with_nearest %>%
    { if (inherits(., "sf")) sf::st_drop_geometry(.) else . } %>%
    filter(with_dental_services != "No") %>%
    mutate(id = dplyr::coalesce(as.character(id), as.character(row_number()))) %>%
    group_by(id) %>%
    slice(1) %>%
    ungroup() %>%
    mutate(
      private_or_public = tools::toTitleCase(tolower(trimws(as.character(private_or_public)))),
      type_with_dental  = tools::toTitleCase(tolower(trimws(as.character(type_with_dental)))),
      new_region        = tools::toTitleCase(tolower(trimws(as.character(new_region)))),
      geo_metro_km = nearest_metro_m / 1000,
      geo_bus_km   = nearest_bus_m   / 1000
    )

  # --- C. Merge Data ---
  df_long <- clinics_df %>%
    select(id, private_or_public, type_with_dental, new_region, geo_metro_km, geo_bus_km) %>%
    pivot_longer_base(cols = c(geo_metro_km, geo_bus_km), names_to = "t_raw", values_to = "geo_km") %>%
    mutate(type = ifelse(grepl("metro", t_raw), "metro station", "bus stop"))

  df_final <- df_long %>%
    left_join(net_data, by = c("id", "type")) %>%
    mutate(
      dist_c2s = net_km_c2s,
      dist_s2c = net_km_s2c,
      Transit_Type = tools::toTitleCase(gsub(" station| stop", "", type))
    )


  # ==============================================================================
  # 3. PLOTTING FUNCTIONS
  # ==============================================================================
  sec_lvls <- c("Private", "Public")
  reg_lvls <- c("Center", "South", "East", "North", "West")
  prv_lvls <- c("Dental Clinic Only", "Polyclinic/Cosmetic Clinic", "Hospital")
  pub_lvls <- c("Primary Care Center", "Specialized Dental Center")

  # --- Helper: Common Theme Settings ---
  custom_theme <- theme_minimal(base_size = 12, base_family = FONT_FAMILY) +
    theme(
      legend.position = "none",
      panel.grid.major = element_blank(), 
      panel.grid.minor = element_blank(),
      plot.background = element_rect(fill = "white", color = NA),

      # Apply Config
      plot.title    = element_text(size = SIZE_SUB_TITLE,  face = FACE_SUB_TITLE, hjust = 0.5),
      strip.text    = element_text(size = SIZE_FACET,      face = FACE_FACET),
      axis.title    = element_text(size = SIZE_AXIS_TITLE, face = FACE_AXIS_TITLE),
      axis.text.y   = element_text(size = SIZE_AXIS_TEXT,  face = FACE_AXIS_TEXT),
      axis.text.x   = element_text(size = SIZE_AXIS_TEXT,  face = FACE_AXIS_TEXT, angle = 45, hjust = 1)
    )

  # --- Function A: GEOMETRIC (Scales = Free) ---
  make_plot_geo <- function(data, x_var, x_lvls, y_col, y_max, title, x_lab) {
    df_plot <- data %>%
      mutate(.x = factor(.data[[x_var]], levels = x_lvls)) %>%
      filter(!is.na(.x)) %>%
      group_by(Transit_Type, .x) %>%
      mutate(label = paste0(.x, "\n(n=", n(), ")")) %>%
      ungroup()

    lbl_ord <- df_plot %>% distinct(.x, label) %>% arrange(.x) %>% pull(label)
    df_plot$label <- factor(df_plot$label, levels = lbl_ord)

    ggplot(df_plot, aes(x = label, y = .data[[y_col]], fill = .data[[x_var]])) +
      geom_violin(trim = FALSE, alpha = 0.5, scale = "width") +
      geom_jitter(height = 0, width = 0.1, alpha = 0.1, size = 1) +
      geom_boxplot(width = 0.15, alpha = 0.5, outlier.shape = NA, fill = "white") +
      stat_summary(fun = mean, geom = "point", shape = 23, size = 3, fill = "black") +
      stat_summary(fun = mean, geom = "text", aes(label=sprintf("%.1f", after_stat(y))), 
                   vjust=-1.5, size=SIZE_MEAN_TEXT, family=FONT_FAMILY) +

      facet_wrap(~Transit_Type, scales = "free") + 
      coord_cartesian(ylim = c(0, y_max)) +
      scale_fill_viridis_d(option = "plasma", end = 0.9) +
      labs(title = title, y = "Distance (km)", x = x_lab) +

      custom_theme
  }

  # --- Function B: NETWORK (Fixed Scales) ---
  make_plot_net <- function(data, x_var, x_lvls, y_col, y_max, title, x_lab) {
    df_plot <- data %>%
      mutate(.x = factor(.data[[x_var]], levels = x_lvls)) %>%
      filter(!is.na(.x)) %>%
      group_by(Transit_Type, .x) %>%
      mutate(label = paste0(.x, "\n(n=", n(), ")")) %>%
      ungroup()

    lbl_ord <- df_plot %>% distinct(.x, label) %>% arrange(.x) %>% pull(label)
    df_plot$label <- factor(df_plot$label, levels = lbl_ord)

    ggplot(df_plot, aes(x = label, y = .data[[y_col]], fill = .data[[x_var]])) +
      geom_violin(trim = FALSE, alpha = 0.5, scale = "width") +
      geom_jitter(height = 0, width = 0.1, alpha = 0.1, size = 1) +
      geom_boxplot(width = 0.15, alpha = 0.5, outlier.shape = NA, fill = "white") +
      stat_summary(fun = mean, geom = "point", shape = 23, size = 3, fill = "black") +
      stat_summary(fun = mean, geom = "text", aes(label=sprintf("%.1f", after_stat(y))), 
                   vjust=-1.5, size=SIZE_MEAN_TEXT, family=FONT_FAMILY) +

      facet_wrap(~Transit_Type) + # Fixed scales
      coord_cartesian(ylim = c(0, y_max)) +
      scale_fill_viridis_d(option = "plasma", end = 0.9) +
      labs(title = title, y = "Distance (km)", x = x_lab) +

      custom_theme
  }

  # ==============================================================================
  # 4. GENERATE FIGURES
  # ==============================================================================

  # --- Theme for Annotation (Tags, Main Title, Subtitle) ---
  annot_theme <- theme(
    text = element_text(family = FONT_FAMILY),
    plot.title    = element_text(size = SIZE_SUPER_TITLE, face = FACE_SUPER_TITLE, hjust = 0.5),
    # Plain, slightly smaller subtitle
    plot.subtitle = element_text(size = SIZE_SUB_TITLE - 4, face = "plain", hjust = 0.5), 
    # Tags (A, B, C, D) - Explicitly Bold and Large
    plot.tag      = element_text(size = SIZE_TAG, face = "bold") 
  )

  # --- New Explanatory Subtitle ---
  sub_text <- "Violin: Density | Boxplot: Median & Interquartile range | Diamond: Mean"

  # --- FIGURE 1 ---
  p1_sec <- make_plot_geo(df_final, "private_or_public", sec_lvls, "geo_km", 5, "By Sector", "Sector")
  p1_reg <- make_plot_geo(df_final, "new_region", reg_lvls, "geo_km", 7, "By Region", "Region")
  fig1 <- (p1_sec / p1_reg) + 
    plot_annotation(
      title = "Geometric Distance to Nearest Transit by Sector and Region", 
      subtitle = sub_text, 
      tag_levels = "A", 
      theme = annot_theme
    )
  agg_tiff(file.path(tempdir(), "Fig1_Geometric_SectorRegion.tiff"), width=16, height=18, units="in", res=300, compression="lzw", background="white"); print(fig1); dev.off()

  # --- FIGURE 2 ---
  p2_prv <- make_plot_geo(filter(df_final, private_or_public=="Private"), "type_with_dental", prv_lvls, "geo_km", 5, "By Private Subtype", "Subtype")
  p2_pub <- make_plot_geo(filter(df_final, private_or_public=="Public"), "type_with_dental", pub_lvls, "geo_km", 7, "By Public Subtype", "Subtype")
  fig2 <- (p2_prv / p2_pub) + 
    plot_annotation(
      title = "Geometric Distance to Nearest Transit by Sector Subtypes", 
      subtitle = sub_text, 
      tag_levels = "A", 
      theme = annot_theme
    )
  agg_tiff(file.path(tempdir(), "Fig2_Geometric_Subtypes.tiff"), width=16, height=18, units="in", res=300, compression="lzw", background="white"); print(fig2); dev.off()

  # --- FIGURE 3 ---
  # Titles: [Category]: [Direction]
  p3_sec_s2c <- make_plot_net(df_final, "private_or_public", sec_lvls, "dist_s2c", 6, "By Sector: Nearest Transit \u2192 Facility", "Sector")
  p3_sec_c2s <- make_plot_net(df_final, "private_or_public", sec_lvls, "dist_c2s", 6, "By Sector: Facility \u2192 Nearest Transit", "Sector")
  p3_reg_s2c <- make_plot_net(df_final, "new_region", reg_lvls, "dist_s2c", 8, "By Region: Nearest Transit \u2192 Facility", "Region")
  p3_reg_c2s <- make_plot_net(df_final, "new_region", reg_lvls, "dist_c2s", 8, "By Region: Facility \u2192 Nearest Transit", "Region")

  # no y-axis title on the right-hand panels
  p3_sec_c2s <- p3_sec_c2s + ylab(NULL)
  p3_reg_c2s <- p3_reg_c2s + ylab(NULL)

  fig3 <- (p3_sec_s2c + p3_sec_c2s) / (p3_reg_s2c + p3_reg_c2s) +
    plot_annotation(
      title = "Actual Directional Road Network Distance by Sector and Region", 
      subtitle = sub_text, 
      tag_levels = "A", 
      theme = annot_theme
    )
  agg_tiff(file.path(FIGS, "Figure S9.tiff"), width=20, height=20, units="in", res=300, compression="lzw", background="white"); print(fig3); dev.off()

  # --- FIGURE 4 ---
  # Titles: [Category]: [Direction]
  p4_prv_s2c <- make_plot_net(filter(df_final, private_or_public=="Private"), "type_with_dental", prv_lvls, "dist_s2c", 6, "By Private Subtype: Nearest Transit \u2192 Facility", "Subtype")
  p4_prv_c2s <- make_plot_net(filter(df_final, private_or_public=="Private"), "type_with_dental", prv_lvls, "dist_c2s", 6, "By Private Subtype: Facility \u2192 Nearest Transit", "Subtype")
  p4_pub_s2c <- make_plot_net(filter(df_final, private_or_public=="Public"), "type_with_dental", pub_lvls, "dist_s2c", 8, "By Public Subtype: Nearest Transit \u2192 Facility", "Subtype")
  p4_pub_c2s <- make_plot_net(filter(df_final, private_or_public=="Public"), "type_with_dental", pub_lvls, "dist_c2s", 8, "By Public Subtype: Facility \u2192 Nearest Transit", "Subtype")

  # no y-axis title on the right-hand panels
  p4_prv_c2s <- p4_prv_c2s + ylab(NULL)
  p4_pub_c2s <- p4_pub_c2s + ylab(NULL)

  fig4 <- (p4_prv_s2c + p4_prv_c2s) / (p4_pub_s2c + p4_pub_c2s) +
    plot_annotation(
      title = "Actual Directional Road Network Distance by Sector Subtypes", 
      subtitle = sub_text, 
      tag_levels = "A", 
      theme = annot_theme
    )
  agg_tiff(file.path(FIGS, "Figure S11.tiff"), width=20, height=20, units="in", res=300, compression="lzw", background="white"); print(fig4); dev.off()


  # ---- part 2 (Section 15 of the analysis script of version 1.0.0): the share of facilities within 0.2 to 1 km of their
  # nearest bus stop or metro station, in a straight line and by road, by sector, region and subtype (cumulative curves)


  # ==============================================================================
  # 1. FONT & STYLE CONFIGURATION
  # ==============================================================================
  FONT_FAMILY      <- "sans"

  # --- Text Sizes ---
  SIZE_SUPER_TITLE <- 34
  SIZE_SUB_TITLE   <- 28
  SIZE_TAG         <- 70
  SIZE_FACET       <- 26
  SIZE_AXIS_TITLE  <- 22
  SIZE_AXIS_TEXT   <- 18

  # --- Legend Control ---
  SIZE_LEGEND_TITLE <- 22   # Font size for Legend Title
  SIZE_LEGEND_TEXT  <- 20   # Font size for Legend Items
  SIZE_LEGEND_KEY_H <- 2  # Height of legend shapes (cm)
  SIZE_LEGEND_KEY_W <- 2  # Width of legend shapes (cm)

  # --- Font Faces ---
  FACE_SUPER_TITLE <- "bold"
  FACE_SUB_TITLE   <- "bold"
  FACE_TAG         <- "bold"
  FACE_FACET       <- "bold"
  FACE_AXIS_TITLE  <- "bold"
  FACE_AXIS_TEXT   <- "plain"

  # ==============================================================================
  # 2. DATA PREPARATION (ROBUST)
  # ==============================================================================

  # --- Define Ordered Levels ---
  sec_lvls <- c("Private", "Public")
  reg_lvls <- c("Center", "South", "East", "North", "West")
  prv_lvls <- c("Dental Clinic Only", "Polyclinic/Cosmetic Clinic", "Hospital")
  pub_lvls <- c("Primary Care Center", "Specialized Dental Center")

  # --- A. Load Data ---
  # the road distances between each facility and its nearest bus stop and metro station, one row per facility and stop type
  res_robust <- list(results = list(comparison_all = fac))
  comparison_all <- res_robust$results$comparison_all

  # Deduplicate Network Data
  net_data <- comparison_all %>%
    mutate(id = as.character(id), type = tolower(trimws(type))) %>%
    group_by(id, type) %>% slice(1) %>% ungroup() %>%
    select(id, type, net_km_c2s, net_km_s2c)

  if(!exists("clinics_with_nearest")) stop("clinics_with_nearest object missing!")

  # --- Ensure clinics_df is cleaned and FACTORS are applied ---
  clinics_df <- clinics_with_nearest %>%
    as.data.frame() %>%
    select(-matches("^geometry$|^geom$")) %>%
    filter(with_dental_services != "No") %>%
    mutate(id = dplyr::coalesce(as.character(id), as.character(row_number()))) %>%
    distinct(id, .keep_all=TRUE) %>%
    mutate(
      # 1. Clean Strings first
      private_or_public = tools::toTitleCase(tolower(trimws(as.character(private_or_public)))),
      new_region        = tools::toTitleCase(tolower(trimws(as.character(new_region)))),
      type_with_dental  = tools::toTitleCase(tolower(trimws(as.character(type_with_dental)))),

      # 2. Convert to Factors with Explicit Levels
      private_or_public = factor(private_or_public, levels = sec_lvls),
      new_region        = factor(new_region, levels = reg_lvls),

      geo_metro_km = nearest_metro_m / 1000,
      geo_bus_km   = nearest_bus_m    / 1000
    )

  # Join Network Data
  net_joined <- clinics_df %>%
    select(id, private_or_public, type_with_dental, new_region) %>%
    left_join(net_data, by = "id") %>%
    mutate(Transit_Type = tools::toTitleCase(gsub(" station| stop", "", type)))

  # --- B. Calculation Function ---
  calc_cumulative <- function(data, group_var, dist_col, threshold_seq = seq(0.2, 1.0, 0.1)) {
    data <- as.data.frame(data)

    # 1. Get Totals (N) per group
    totals <- data %>%
      group_by(.data[[group_var]]) %>%
      summarise(total_n = n(), .groups = "drop")

    # 2. Grid of Groups x Thresholds
    g_vals <- if(is.factor(data[[group_var]])) levels(data[[group_var]]) else unique(data[[group_var]])
    g_vals <- g_vals[g_vals %in% unique(data[[group_var]])]

    grid <- expand_grid_base(
      Group = g_vals,
      Threshold = threshold_seq
    )

    # 3. Calculate Counts
    res <- grid %>%
      left_join(totals, by = c("Group" = group_var))

    res$Count <- mapply(function(g, t) {
      vals <- data[[dist_col]][data[[group_var]] == g]
      sum(vals <= t, na.rm = TRUE)
    }, res$Group, res$Threshold)

    # 4. Final Percentage
    res <- res %>% mutate(Percentage = Count / total_n)

    res$Group <- factor(res$Group, levels = g_vals)

    return(res)
  }

  # --- C. Generate Plot Data ---

  # 1. GEOMETRIC
  get_geo_data <- function(grp_col, strat_label, force_levels = NULL) {
    df <- bind_rows(
      calc_cumulative(clinics_df, grp_col, "geo_bus_km") %>% mutate(Transit="Bus"),
      calc_cumulative(clinics_df, grp_col, "geo_metro_km") %>% mutate(Transit="Metro")
    ) %>% mutate(Stratum = strat_label)

    if(!is.null(force_levels)) {
      df$Group <- factor(df$Group, levels = force_levels)
    }
    return(df)
  }

  df_geo_sec <- get_geo_data("private_or_public", "Sector", sec_lvls)
  df_geo_reg <- get_geo_data("new_region", "Region", reg_lvls)
  df_geo_prv <- get_geo_data("type_with_dental", "Private", prv_lvls) %>% filter(Group %in% prv_lvls)
  df_geo_pub <- get_geo_data("type_with_dental", "Public", pub_lvls) %>% filter(Group %in% pub_lvls)

  # 2. NETWORK (Directional)
  get_net_data <- function(grp_col, strat_label, force_levels = NULL) {
    d_bus   <- net_joined %>% filter(Transit_Type == "Bus")
    d_metro <- net_joined %>% filter(Transit_Type == "Metro")

    s2c_bus   <- calc_cumulative(d_bus, grp_col, "net_km_s2c") %>% mutate(Transit="Bus", Direction="Nearest Transit -> Facility")
    s2c_metro <- calc_cumulative(d_metro, grp_col, "net_km_s2c") %>% mutate(Transit="Metro", Direction="Nearest Transit -> Facility")
    c2s_bus   <- calc_cumulative(d_bus, grp_col, "net_km_c2s") %>% mutate(Transit="Bus", Direction="Facility -> Nearest Transit")
    c2s_metro <- calc_cumulative(d_metro, grp_col, "net_km_c2s") %>% mutate(Transit="Metro", Direction="Facility -> Nearest Transit")

    df <- bind_rows(s2c_bus, s2c_metro, c2s_bus, c2s_metro) %>% mutate(Stratum = strat_label)

    if(!is.null(force_levels)) {
      df$Group <- factor(df$Group, levels = force_levels)
    }
    return(df)
  }

  df_net_sec <- get_net_data("private_or_public", "Sector", sec_lvls)
  df_net_reg <- get_net_data("new_region", "Region", reg_lvls)
  df_net_prv <- get_net_data("type_with_dental", "Private", prv_lvls) %>% filter(Group %in% prv_lvls)
  df_net_pub <- get_net_data("type_with_dental", "Public", pub_lvls) %>% filter(Group %in% pub_lvls)

  # ==============================================================================
  # 3. PLOTTING FUNCTIONS
  # ==============================================================================

  # --- Theme ---
  cumul_theme <- theme_minimal(base_size = 12, base_family = FONT_FAMILY) +
    theme(
      legend.position = "bottom",

      # --- Legend Font Sizes ---
      legend.title = element_text(size = SIZE_LEGEND_TITLE, face = "bold"),
      legend.text  = element_text(size = SIZE_LEGEND_TEXT),

      # --- Legend Shape/Key Sizes ---
      legend.key.height = unit(SIZE_LEGEND_KEY_H, "cm"),
      legend.key.width  = unit(SIZE_LEGEND_KEY_W, "cm"),

      plot.title = element_text(size = SIZE_SUB_TITLE, face = FACE_SUB_TITLE, hjust = 0.5),
      strip.text = element_text(size = SIZE_FACET, face = FACE_FACET),
      axis.title = element_text(size = SIZE_AXIS_TITLE, face = FACE_AXIS_TITLE),
      axis.text  = element_text(size = SIZE_AXIS_TEXT, face = FACE_AXIS_TEXT),
      plot.background = element_rect(fill = "white", color = NA),
      panel.grid.major.x = element_blank(),
      panel.grid.minor.x = element_blank(),
      panel.grid.minor.y = element_blank()
    )

  # --- Helper Labels ---
  get_labels <- function(data) {
    unique_groups <- data %>% 
      distinct(Group, total_n) %>%
      arrange(Group)

    stats::setNames(
      paste0(unique_groups$Group, " (n=", unique_groups$total_n, ")"),
      as.character(unique_groups$Group)
    )
  }

  # --- A. Single Plot (Geometric) ---
  make_cumul_single <- function(data, title) {
    lbls <- get_labels(data) 

    ggplot(data, aes(x = Threshold, y = Percentage, color = Group, linetype = Transit, shape = Transit)) +
      geom_line(linewidth = 1) +
      geom_point(size = 6) +
      scale_y_continuous(labels = percent_format(accuracy=1), limits = c(0, 1)) +
      scale_x_continuous(breaks = seq(0.2, 1.0, 0.1)) +
      scale_color_viridis_d(option = "plasma", end = 0.9, labels = lbls) +
      labs(title = title, x = "Distance Threshold (km)", y = "Cumulative % of facilities within distance\nthreshold") +
      guides(
        linetype = guide_legend(order = 1),
        shape    = guide_legend(order = 1),
        color    = guide_legend(order = 2)
      ) +
      cumul_theme
  }

  # --- B. Split Directional Plot (Network - MERGED TITLES) ---
  make_cumul_dir_split <- function(data, title) {
    lbls <- get_labels(data) 

    # the panel titles: the grouping and the direction
    t_left  <- paste0(title, ": Nearest Transit \u2192 Facility")
    t_right <- paste0(title, ": Facility \u2192 Nearest Transit")

    p_left <- ggplot(data %>% filter(Direction == "Nearest Transit -> Facility"), 
                     aes(x = Threshold, y = Percentage, color = Group, linetype = Transit, shape = Transit)) +
      geom_line(linewidth = 1) +
      geom_point(size = 5) +
      scale_y_continuous(labels = percent_format(accuracy=1), limits = c(0, 1)) +
      scale_x_continuous(breaks = seq(0.2, 1.0, 0.2)) +
      scale_color_viridis_d(option = "plasma", end = 0.9, labels = lbls) +

      # Use Combined Title
      labs(title = t_left, x = "Threshold (km)", y = "Cumulative % of facilities within distance\nthreshold") +

      guides(
        linetype = guide_legend(order = 1),
        shape    = guide_legend(order = 1),
        color    = guide_legend(order = 2)
      ) +
      cumul_theme + theme(legend.position = "none")

    p_right <- ggplot(data %>% filter(Direction == "Facility -> Nearest Transit"), 
                      aes(x = Threshold, y = Percentage, color = Group, linetype = Transit, shape = Transit)) +
      geom_line(linewidth = 1) +
      geom_point(size = 6) +
      scale_y_continuous(labels = percent_format(accuracy=1), limits = c(0, 1)) +
      scale_x_continuous(breaks = seq(0.2, 1.0, 0.2)) +
      scale_color_viridis_d(option = "plasma", end = 0.9, labels = lbls) +

      # Use Combined Title
      labs(title = t_right, x = "Threshold (km)", y = NULL) +

      guides(
        linetype = guide_legend(order = 1),
        shape    = guide_legend(order = 1),
        color    = guide_legend(order = 2)
      ) +
      cumul_theme + 
      theme(
        axis.text.y = element_blank(), 
        axis.ticks.y = element_blank(),
        legend.box = "vertical"
      )

    (p_left + p_right) + 
      plot_layout(widths = c(1, 1), guides = 'collect') + 
      plot_annotation(
        theme = theme(
          legend.position = "bottom"
        )
      )
  }

  # ==============================================================================
  # 4. GENERATE 4 FIGURES
  # ==============================================================================

  global_theme <- theme(
    text = element_text(family = FONT_FAMILY),
    plot.title = element_text(size = SIZE_SUPER_TITLE, face = FACE_SUPER_TITLE, hjust = 0.5),
    plot.subtitle = element_text(size = SIZE_SUB_TITLE - 4, face = "plain", hjust = 0.5),
    plot.tag = element_text(size = SIZE_TAG, face = FACE_TAG)
  )

  sub_txt <- "Line/Shape: Transit Type (Circle=Bus, Triangle=Metro) | Color: Group"

  # legend keys: lines of width 2, points of size 6
  legend_override <- guides(
    # Transit (Shape & Linetype) -> First
    linetype = guide_legend(order = 1, override.aes = list(linewidth = 2)),
    shape    = guide_legend(order = 1, override.aes = list(size = 6)),

    # Group (Color) -> Second
    color    = guide_legend(order = 2, override.aes = list(linewidth = 2, size = 6))
  )

  # --- FIGURE 5: Geometric (Sector + Region) ---
  p5_sec <- make_cumul_single(df_geo_sec, "By Sector")
  p5_reg <- make_cumul_single(df_geo_reg, "By Region")
  fig5 <- (p5_sec / p5_reg) + 
    plot_annotation(title = "Cumulative Geometric Distance between Facility and\nNearest Transit by Sector & Region", tag_levels = "A", theme = global_theme) & legend_override
  agg_tiff(file.path(tempdir(), "Fig5_Cumulative_Geo_SectorRegion.tiff"), width=22, height=20, units="in", res=300, compression="lzw", background="white"); print(fig5); dev.off()

  # --- FIGURE 6: Geometric (Subtypes) ---
  p6_prv <- make_cumul_single(df_geo_prv, "By Private Subtype")
  p6_pub <- make_cumul_single(df_geo_pub, "By Public Subtype")
  fig6 <- (p6_prv / p6_pub) + 
    plot_annotation(title = "Cumulative Geometric Distance between Facility and\nNearest Transit by Sector Subtypes", tag_levels = "A", theme = global_theme) & legend_override
  agg_tiff(file.path(tempdir(), "Fig6_Cumulative_Geo_Subtypes.tiff"), width=22, height=20, units="in", res=300, compression="lzw", background="white"); print(fig6); dev.off()

  # --- FIGURE 7: Network (Sector + Region) ---
  p7_sec <- make_cumul_dir_split(df_net_sec, "By Sector")
  p7_reg <- make_cumul_dir_split(df_net_reg, "By Region")
  fig7 <- (p7_sec / p7_reg) + 
    plot_annotation(title = "Cumulative Actual Directional Road Network Distance between\nFacility and Nearest Transit by Sector & Region", tag_levels = "A", theme = global_theme) & legend_override
  agg_tiff(file.path(FIGS, "Figure S10.tiff"), width=22, height=20, units="in", res=300, compression="lzw", background="white"); print(fig7); dev.off()

  # --- FIGURE 8: Network (Subtypes) ---
  p8_prv <- make_cumul_dir_split(df_net_prv, "By Private Subtype")
  p8_pub <- make_cumul_dir_split(df_net_pub, "By Public Subtype")
  fig8 <- (p8_prv / p8_pub) + 
    plot_annotation(title = "Cumulative Actual Directional Road Network Distance between\nFacility and Nearest Transit by Sector Subtypes", tag_levels = "A", theme = global_theme) & legend_override
  agg_tiff(file.path(FIGS, "Figure S12.tiff"), width=22, height=20, units="in", res=300, compression="lzw", background="white"); print(fig8); dev.off()
  environment()
}
