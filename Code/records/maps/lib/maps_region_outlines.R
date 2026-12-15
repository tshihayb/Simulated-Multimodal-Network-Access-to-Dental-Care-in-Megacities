# maps_region_outlines.R: the outlines of the five regions for the appendix maps, without the slivers of the official district map.
#
# The official district map leaves thin slivers of land in no district between some neighbours (about 0.065 km2 in all). Dissolving the
# districts into regions turns every sliver into a hole, and a map draws a hole's edge as a thick region border. For the drawing of the
# region OUTLINES only, each sliver (a hole in the union of all districts) joins the region whose districts lie around most of it.
# The districts themselves, and every analysis, are untouched.
#
# regions_without_slivers(dist, say): dist = the districts (sf) with a column new_region; returns the regions (sf, in dist's coordinate
# reference system) and reports what it did through say(). The caller defines f0() (a number with thousands separators) and loads dplyr.
# Used by Code/records/maps/01_transit_and_region_maps.R and 02_buildings_figure.R.
regions_without_slivers <- function(dist, say = function(...) invisible(NULL)) {
  old <- sf::sf_use_s2(); suppressMessages(sf::sf_use_s2(FALSE)); on.exit(suppressMessages(sf::sf_use_s2(old)), add = TRUE)
  crs0 <- sf::st_crs(dist)
  d <- dist %>% sf::st_make_valid() %>% sf::st_transform(32638) %>% dplyr::mutate(new_region = as.character(new_region))
  U <- sf::st_union(d)
  rings <- list(); for (p in sf::st_cast(U, "POLYGON")) if (length(p) > 1) for (r in p[-1]) rings[[length(rings) + 1]] <- sf::st_polygon(list(r))
  holes <- sf::st_sfc(rings, crs = 32638)
  ha <- as.numeric(sf::st_area(holes))
  hb <- sf::st_buffer(holes, 2); ix <- sf::st_intersects(hb, d)
  reg <- vapply(seq_along(holes), function(i) { j <- ix[[i]]; a <- as.numeric(sf::st_area(suppressWarnings(sf::st_intersection(sf::st_geometry(d)[j], hb[i]))))
    r <- tapply(a, d$new_region[j], sum); names(r)[which.max(r)] }, "")
  regs <- d %>% dplyr::group_by(new_region) %>% dplyr::summarise(do_union = TRUE, .groups = "drop")
  n_before <- vapply(sf::st_geometry(regs), function(g) sum(vapply(sf::st_cast(sf::st_sfc(g), "POLYGON"), function(p) length(p) - 1L, 1L)), 1L)
  geoms <- do.call(c, lapply(seq_len(nrow(regs)), function(k) { h <- holes[reg == regs$new_region[k]]
    if (length(h)) sf::st_union(c(sf::st_geometry(regs)[k], h)) else sf::st_geometry(regs)[k] }))
  sf::st_geometry(regs) <- sf::st_make_valid(geoms)
  n_after <- vapply(sf::st_geometry(regs), function(g) sum(vapply(sf::st_cast(sf::st_sfc(g), "POLYGON"), function(p) length(p) - 1L, 1L)), 1L)
  say("region outlines: slivers in no district (holes in the union of the ", nrow(d), " districts): ", length(holes), ", ", sprintf("%.3f", sum(ha) / 1e6),
      " km2 (largest ", f0(round(max(ha))), " m2); given to ", paste(names(table(reg)), table(reg), collapse = ", "),
      "; holes in the region outlines before ", paste(regs$new_region, n_before, collapse = ", "), "; after ", paste(regs$new_region, n_after, collapse = ", "))
  sf::st_transform(regs, crs0)
}
