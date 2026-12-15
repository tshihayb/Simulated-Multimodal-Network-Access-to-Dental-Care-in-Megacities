# Appendix map figures 1, 2, 3, 4 and 10

These scripts draw Supplementary Appendix Figures 1, 2, 3, 4 and 10 at the size printed in the appendix. **They cannot run from the
deposited files alone**: every one of them draws the districts or regions of the official district map of the Riyadh Region
Municipality, which is not redistributed.

| Script | Figures | Run time |
|---|---|---|
| `01_transit_and_region_maps.R` | Figure 1 (the public transit network), Figure 2 (the density of the dental facilities, with the transit network) and Figure 10 (the official classification of the districts into five regions) | about 2 minutes |
| `02_buildings_figure.R` | Figure 4 (the building footprints from Microsoft and OpenStreetMap: kept and dropped) | under 1 minute |
| `03_network_figure.R` | Figure 3 (the road network, with close-ups of the walking network) | about 20 minutes, 2.5 GB of memory |
| `check_walk_line_kinds.py` | none: checks the kinds of the walking network's lines (below) against the deposited walking network | a few seconds |

Run from the repository's top folder, for example `Rscript Code/records/maps/01_transit_and_region_maps.R` (or `... 1,10` for some of
the figures). The figures are written to the output folder, `maps/`, as `Supplementary Appendix Figure <n>.tiff` (300 dpi, LZW).
The functions they use are in this folder's `lib/`: `maps_transit_figures.R` (Figures 1 and 2), `maps_region_outlines.R` (the
five regions dissolved from the districts, for the drawing) and `maps_network_figure.R` (Figure 3).

## The kinds of the walking network's lines

Figure 3 draws the walking network's lines by kind. The kinds are deposited with the walking network, in `data_record/networks/walk/`;
each line's kind is the part of the network's build that added it (the build program itself is not part of this repository):

- `line_kinds.json`: `n_nodes` (836,575, the walking network's points), `n_lines` (1,309,394), `kinds` (the label of each code), the
  number of lines and kilometres of each kind (`count`, `km`), and the length and MD5 of each of the three files below;
- `line_a.i32` and `line_b.i32`: the two ends of each line, as point numbers of the walking network counted from 0 (as in `adj_u.i32`
  and `adj_v.i32`), little-endian 32-bit integers, one per line;
- `line_kind.u8`: each line's code, one byte per line.

| Code | Kind | Lines |
|---|---|---|
| 1 | pavement | 734,638 |
| 2 | crossing | 509,904 |
| 3 | join between pavements or paths | 6,864 |
| 4 | path mapped for walkers | 16,388 |
| 5 | pavement added by hand | 3 |
| 6 | crossing drawn by hand | 4 |
| 7 | walk drawn at a rapid-bus station | 964 |
| 8 | walk drawn outside a metro station or along a transfer walk | 3,241 |
| 9 | walk inside a metro station | 702 |
| 10 | join of a drawn walk or a metro entrance to a pavement or path | 1,320 |
| 11 | link drawn across a gap to cut-off walkways | 38 |
| 12 | pavement usable only to start or end a walk | 35,328 |

The lines are listed in the order the build added them. Each line is two entries of the walking network's adjacency (`adj_u.i32`,
`adj_v.i32`), one at each end, and each point's entries are in that same order; `check_walk_line_kinds.py` rebuilds the adjacency from
the kinds' lines and requires that it equals the deposited one entry for entry, that both entries of each line have one length, and that
the entries usable only at a walk's start or end (phase 2) are exactly the lines of kind 12. Before drawing, `03_network_figure.R` checks
again that the kinds' lines are the network's lines, each listed twice in the adjacency.

R packages: sf, ggplot2, ggnewscale, ragg, ggspatial, dplyr, tibble, patchwork, ggrepel, viridisLite, stringr, magick, data.table,
sfheaders and jsonlite.

## What the reader must supply

1. **The official district map** (all three scripts), from the Riyadh Region Spatial Portal of the Riyadh Region Municipality: the 189
   districts of its district layer and the Diplomatic Quarter (Assafarat), which appears on its base map, 190 districts in all. Save
   them as one GeoJSON file in degrees (EPSG:4326), each district with the properties `district` (its English name) and `region`
   (Center, East, North, South or West), as `Data/official_district_map.geojson`, or name the file with the environment variable
   `CDOE_DISTRICT_MAP`. The scripts say whether the file is the one used for the article (by its MD5).
2. **The footprint layers of Figure 4** (`02_buildings_figure.R` only), in the folder named by the environment variable
   `CDOE_BUILDING_LAYERS` (default `Data/building_layers`). They are not deposited: they were made from Microsoft's Global ML Building
   Footprints, the deposited OpenStreetMap extract and the official district map, by applying the building rules of the home-drawing
   program (`Code/records/sampling/03_homes_in_buildings.py`) to every footprint. The script's header lists the files and their columns:
   the counts of footprints at each step and by kind of non-home land, the number of OpenStreetMap buildings in the 190 districts, every
   Microsoft footprint in the 190 districts with the step that dropped it, OpenStreetMap's building outlines, and the three squares of
   panels c to e.

## Deposited files used

| File | Used by |
|---|---|
| `data_record/points/facility_centres.csv` (the 766 dental facilities at their building centres) | Figure 2 |
| `data_record/networks/transit/map_bus_rides.geojson` (each bus ride between two consecutive stops as a line, 3,129 lines, with its route, whether it is a rapid route and how its line was made) | Figures 1 and 2 |
| `data_record/networks/transit/map_bus_stops.geojson` (the 2,624 bus stops) | Figures 1 and 2 |
| `data_record/networks/transit/map_metro_tracks.geojson` (the metro tracks between neighbouring stations, 88 lines) | Figures 1 and 2 |
| `data_record/networks/transit/map_metro_stations.geojson` (the 94 metro stops of the six lines, 83 stations) | Figures 1 and 2 |
| `data_record/networks/car/car_pieces.csv`, `car_extra_pieces.csv` and `car_drawn_roads.csv` (the street pieces, the pieces added by the corrections, and the drawn access roads) | Figure 3 |
| `data_record/networks/walk/manifest.json`, `node_x.f64`, `node_y.f64`, `adj_u.i32`, `adj_v.i32`, `street_xy.f64`, `entrance_joins.csv` and `drawn_links.csv` (the walking network's points, lines, street lines, metro entrance doors and the three drawn links between drawn access roads) | Figure 3 |
| `data_record/networks/walk/line_kinds.json`, `line_a.i32`, `line_b.i32` and `line_kind.u8` (the kind of each line of the walking network, above) | Figure 3; `check_walk_line_kinds.py`, which also reads `adj_w.f64` and `adj_phase.u8` |

## Comparing with the article's figures

The appendix's figures were drawn by the same computing lines, with these differences a reader will see:

- The ride layer holds the lines the model used: 2,912 routed on the road network and 217 drawn by hand on the map.
- Figure 3 is drawn from the final walking network. The appendix's figure was drawn from the version just before it: the same points,
  and two lines fewer: two of the four crossings drawn by hand (15 m and 36 m, at two junction corners). Both lie outside the figure's
  close-ups, and the city map draws roads only, so the figure comes out the same.
- Text is drawn with the system's serif font, so a machine with other fonts gives slightly different text shapes and positions.
