# maps_transit_figures.R: the drawing of Supplementary Appendix Figures 1 and 2 (the transit network; the density of the dental
# facilities with the transit network). The layers and the output file are set by the caller; each function draws one figure with
# ggplot2 and saves it with ggsave().
#
# fig_s1(metro_lines, out) and fig_s2(metro_lines, out) read these objects from the calling script's workspace: riyadh_merged_2 (the
# districts), riyadh_regions (the regions), bus_routes_rebuilt (the bus and rapid-bus rides, with route_type), bus_stops_network_sf
# (the stops, with route_type), stations (the metro stations, with metroline), gisdata (the dental facilities, with
# with_dental_services and private_or_public), master_crs and tm() (a time stamp for the progress lines). key_anchors() sets center_x,
# center_y and metro_dummy (the anchor of the invisible key entries); both figures call it, so either can be drawn alone.
# Used by Code/records/maps/01_transit_and_region_maps.R, which keeps each finished plot (its own ggsave) and writes it at print size.
  key_anchors <- function() {   # the anchor of the invisible key entries of Figures 1 and 2: the mean position of the bus stops
    center_x <<- mean(st_coordinates(bus_stops_network_sf)[, 1], na.rm = TRUE); center_y <<- mean(st_coordinates(bus_stops_network_sf)[, 2], na.rm = TRUE)
    metro_dummy <<- data.frame(metroline = rep(c("Line1", "Line2", "Line3", "Line4", "Line5", "Line6"), each = 2), x_dummy = center_x, y_dummy = center_y)
  }
  fig_s1 <- function(metro_lines, out) {
    key_anchors()
    p_fig1 <- ggplot() +
      geom_sf(data = riyadh_merged_2, fill = "white", color = "black", linewidth = 0.1) +
      geom_sf(data = riyadh_regions, fill = NA, color = "black", linewidth = 0.6) +
      geom_sf(data = bus_routes_rebuilt, aes(color = route_type, linewidth = route_type), alpha = 0.7, show.legend = FALSE) +
      geom_sf(data = bus_stops_network_sf, aes(color = route_type, size = route_type), shape = 16, alpha = 0.6, show.legend = FALSE) +
      geom_line(data = data.frame(x = c(center_x, center_x + 0.01), y = c(center_y, center_y), route_type = c("Rapid Transit", "Standard")),
                aes(x = x, y = y, color = route_type, linewidth = route_type), alpha = 0) +
      geom_point(data = data.frame(x = center_x, y = center_y, route_type = c("Rapid Transit", "Standard")), aes(x = x, y = y, color = route_type, size = route_type), shape = 16, alpha = 0) +
      scale_color_manual(name = "Bus Route", values = c("Rapid Transit" = "#8B4513", "Standard" = "#006064"),
                         guide = guide_legend(order = 2, title.position = "top", override.aes = list(alpha = 1, linewidth = c(2, 1), size = c(8, 6), shape = 16, linetype = "solid"))) +
      scale_linewidth_manual(values = c("Rapid Transit" = 0.9, "Standard" = 0.5), guide = "none") +
      scale_size_manual(values = c("Rapid Transit" = 1.5, "Standard" = 0.5), guide = "none") +
      ggnewscale::new_scale_color() +
      geom_sf(data = metro_lines, aes(color = as.character(metroline)), linewidth = 1, alpha = 0.8, show.legend = FALSE) +
      geom_sf(data = stations, aes(color = as.character(metroline)), size = 3, shape = 16, alpha = 1, show.legend = FALSE) +
      geom_line(data = metro_dummy, aes(x = x_dummy, y = y_dummy, color = as.character(metroline)), alpha = 0, inherit.aes = FALSE) +
      geom_point(data = metro_dummy, aes(x = x_dummy, y = y_dummy, color = as.character(metroline)), alpha = 0, inherit.aes = FALSE) +
      scale_color_manual(name = "Metro Line", values = c("Line1" = "#00ADE5", "Line2" = "#F0493A", "Line3" = "#F68D39", "Line4" = "#FFD105", "Line5" = "#43B649", "Line6" = "#984C9D"),
                         labels = c("1", "2", "3", "4", "5", "6"),
                         guide = guide_legend(order = 1, nrow = 1, title.position = "top", override.aes = list(alpha = 1, linewidth = 2, size = 8, shape = 16, linetype = "solid"))) +
      annotation_scale(location = "bl", width_hint = 0.2, style = "ticks", text_cex = 1.2, pad_x = unit(0.5, "cm"), pad_y = unit(0.5, "cm")) +
      annotation_north_arrow(location = "tl", which_north = "true", height = unit(1.2, "cm"), width = unit(1.2, "cm"), pad_x = unit(0.3, "cm"), pad_y = unit(0.3, "cm"),
                             style = north_arrow_fancy_orienteering) +
      coord_sf(expand = FALSE) +
      theme_minimal(base_size = 18, base_family = "serif") +
      theme(plot.background = element_rect(fill = "white", color = NA), panel.background = element_rect(fill = "white", color = NA), panel.border = element_blank(),
            panel.grid = element_blank(), axis.text = element_blank(), axis.ticks = element_blank(), axis.title = element_blank(),
            plot.title = element_text(size = 32, face = "bold", hjust = 0.5, margin = margin(b = 20)), legend.position = "bottom", legend.box = "horizontal", legend.box.just = "top",
            legend.spacing.x = unit(0.5, "cm"), legend.key = element_blank(), legend.background = element_rect(fill = "white", color = NA),
            legend.title = element_text(size = 22, face = "bold"), legend.text = element_text(size = 18), legend.key.size = unit(1.2, "cm"), plot.margin = margin(10, 10, 10, 10)) +
      labs(title = "Riyadh Public Transit Network: Metro Lines & Bus Routes")
    ggsave(filename = out, plot = p_fig1, width = 24, height = 14, units = "in", dpi = 300, compression = "lzw"); cat(sprintf("%s wrote %s\n", tm(), out)) }
  fig_s2 <- function(metro_lines, out) {
    key_anchors()   # the same anchors as Figure 1's, so that Figure 2 can also be drawn alone
    clinics_density_data <- gisdata %>% filter(with_dental_services == "Yes") %>% st_transform(master_crs) %>% mutate(X = st_coordinates(.)[, 1], Y = st_coordinates(.)[, 2])
    facet_labels <- clinics_density_data %>% st_drop_geometry() %>% dplyr::count(private_or_public) %>% mutate(label = paste0(private_or_public, " (n = ", n, ")")) %>% { setNames(.$label, .$private_or_public) }
    p_fig2 <- ggplot() +
      geom_sf(data = riyadh_merged_2, fill = NA, color = "black", linewidth = 0.2) +
      geom_sf(data = riyadh_regions, fill = NA, color = "black", linewidth = 0.8) +
      stat_density_2d(data = clinics_density_data, aes(x = X, y = Y, fill = after_stat(level), alpha = after_stat(level)), geom = "polygon", bins = 20, adjust = 1.2, color = "black", linewidth = 0.1) +
      scale_fill_viridis_c(option = "mako", direction = 1, name = "Facility Density",
                           guide = guide_colorbar(order = 1, direction = "horizontal", barwidth = unit(8, "cm"), barheight = unit(0.6, "cm"), title.position = "top", title.hjust = 0.5)) +
      scale_alpha_continuous(range = c(0.05, 0.7), guide = "none") +
      ggnewscale::new_scale_color() +
      geom_sf(data = bus_routes_rebuilt, aes(color = route_type, linewidth = route_type), alpha = 0.7, show.legend = FALSE) +
      geom_sf(data = bus_stops_network_sf, aes(color = route_type, size = route_type), shape = 16, alpha = 0.6, show.legend = FALSE) +
      geom_line(data = data.frame(x = c(center_x, center_x + 0.01), y = c(center_y, center_y), route_type = c("Rapid Transit", "Standard")),
                aes(x = x, y = y, color = route_type, linewidth = route_type), alpha = 0) +
      geom_point(data = data.frame(x = center_x, y = center_y, route_type = c("Rapid Transit", "Standard")), aes(x = x, y = y, color = route_type, size = route_type), shape = 16, alpha = 0) +
      scale_color_manual(name = "Bus Route", values = c("Rapid Transit" = "#8B4513", "Standard" = "#006064"),
                         guide = guide_legend(order = 3, title.position = "top", override.aes = list(alpha = 1, linewidth = c(2, 1), size = c(8, 6), shape = 16, linetype = "solid"))) +
      scale_linewidth_manual(values = c("Rapid Transit" = 0.9, "Standard" = 0.5), guide = "none") +
      scale_size_manual(values = c("Rapid Transit" = 1.5, "Standard" = 0.5), guide = "none") +
      ggnewscale::new_scale_color() +
      geom_sf(data = metro_lines, aes(color = as.character(metroline)), linewidth = 1, alpha = 0.8, show.legend = FALSE) +
      geom_sf(data = stations, aes(color = as.character(metroline)), size = 3, shape = 16, alpha = 1, show.legend = FALSE) +
      geom_line(data = metro_dummy, aes(x = x_dummy, y = y_dummy, color = as.character(metroline)), alpha = 0, inherit.aes = FALSE) +
      geom_point(data = metro_dummy, aes(x = x_dummy, y = y_dummy, color = as.character(metroline)), alpha = 0, inherit.aes = FALSE) +
      scale_color_manual(name = "Metro Line", values = c("Line1" = "#00ADE5", "Line2" = "#F0493A", "Line3" = "#F68D39", "Line4" = "#FFD105", "Line5" = "#43B649", "Line6" = "#984C9D"),
                         labels = c("1", "2", "3", "4", "5", "6"), guide = guide_legend(order = 2, nrow = 1, title.position = "top", override.aes = list(alpha = 1, linewidth = 2, size = 8, shape = 16))) +
      facet_wrap(~ private_or_public, labeller = labeller(private_or_public = facet_labels)) +
      annotation_scale(location = "bl", width_hint = 0.2, style = "ticks", text_cex = 1.5, pad_x = unit(0.5, "cm"), pad_y = unit(0.5, "cm")) +
      annotation_north_arrow(location = "tl", which_north = "true", height = unit(1.2, "cm"), width = unit(1.2, "cm"), pad_x = unit(0.2, "cm"), pad_y = unit(0.2, "cm"),
                             style = north_arrow_fancy_orienteering) +
      coord_sf(expand = FALSE) +
      theme_minimal(base_size = 18, base_family = "serif") +
      theme(plot.background = element_rect(fill = "white", color = NA), panel.background = element_rect(fill = "white", color = NA), panel.border = element_blank(),
            panel.grid = element_blank(), panel.spacing = unit(2, "cm"), axis.text = element_blank(), axis.ticks = element_blank(), axis.title = element_blank(),
            strip.text = element_text(size = 30, face = "bold", margin = margin(b = 10)), strip.background = element_rect(fill = "white", color = NA),
            plot.title = element_text(size = 36, face = "bold", hjust = 0.5, margin = margin(b = 20)), legend.position = "bottom", legend.box = "horizontal", legend.box.just = "top",
            legend.spacing.x = unit(0.5, "cm"), legend.key = element_blank(), legend.background = element_rect(fill = "white", color = NA),
            legend.title = element_text(size = 24, face = "bold"), legend.text = element_text(size = 20), legend.key.size = unit(1.5, "cm"), plot.margin = margin(10, 10, 10, 10)) +
      labs(title = "Dental Facility Density in Relation to Public Transit Network")
    ggsave(filename = out, plot = p_fig2, width = 24, height = 14, units = "in", dpi = 300, compression = "lzw"); cat(sprintf("%s wrote %s\n", tm(), out)) }
