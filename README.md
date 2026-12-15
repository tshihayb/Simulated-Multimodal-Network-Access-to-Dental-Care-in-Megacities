# Simulated Multimodal Network Access to Dental Care in Megacities

[![Code licence: MIT](https://img.shields.io/badge/Code%20licence-MIT-blue.svg)](LICENSE)
[![Data licence: CC BY 4.0](https://img.shields.io/badge/Data%20licence-CC%20BY%204.0-lightgrey.svg)](DATA_LICENSE.md)
[![R 4.5.2](https://img.shields.io/badge/R-4.5.2-276DC3.svg)](SESSION.md)
[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.21381692.svg)](https://doi.org/10.5281/zenodo.21381692)

Code and public inputs for the article:

> Alshihayb TS, Aldossri M, Aldghim A, Alasmary SS, Almasoudi FK, Alghamdi RF, Albassri DK, Alowayyid HS. Simulated Multimodal Network Access to Dental Care in Megacities. *Community Dentistry and Oral Epidemiology*. doi:[10.1111/cdoe.70131](https://doi.org/10.1111/cdoe.70131)

The study builds directed road and walking networks of Riyadh, Saudi Arabia, with 766 private and public dental facilities, 83 metro stations and 2,624 bus stops. From 10,000 random homes it compares driving with metro-only and multimodal public transit (walking, metro, bus and rapid bus) to four facility targets (nearest, median, farthest and random), across road speeds from 5 to 80 km/h.

**Version 2.0.0** (December 2026) holds the code of the article's final results. **Version 1.0.0** (July 2026) held the code of the submitted manuscript; it remains archived on Zenodo (doi:[10.5281/zenodo.21381693](https://doi.org/10.5281/zenodo.21381693)).

## What this deposit reproduces

The article uses two samples of 10,000 homes: a **uniform** sample (area-averaged) and a **population-weighted** sample (person-averaged). Everything computed from the uniform sample, or from the facilities alone, reproduces from this repository and its data record. The population-weighted sample cannot be shared: it was drawn with per-district population figures that are restricted by the General Authority for Statistics, and its homes would reveal them.

| Result in the article | Reproduces from this deposit? | Code |
|---|---|---|
| Table 1 | Yes | Steps 01 to 09 |
| Figures 2, 3 and 4 | Yes | Steps 10 and 12 |
| Figure 1 (study workflow, a drawing) | Yes | `Code/records/figure1/` |
| Numbers in the text from the uniform sample (for example, the Abstract's 19 km/h) | Yes | Steps 09 to 22, `Code/08_route_search.R 1 --car shortest` and `Code/sensitivity/07_text_numbers.R` print them |
| Numbers from the population-weighted sample (for example, the Abstract's 85.1%, 69.9% and 11 km/h) | No: restricted population data | |
| Supplementary Appendix Tables 2 and 3 | Yes, the rows for the facilities and the uniform sample | Steps 07 and 16 to 19 |
| Supplementary Appendix Table 4 | No: population-weighted | |
| Supplementary Appendix Table 1 (agreement with Google Maps) | No: it needs Google Maps' answers, which cannot be shared | `Code/records/validation/` |
| Supplementary Appendix Figure 7 | The uniform curves | Step 15 |
| Supplementary Appendix Figures 8, 9, 11, 12, 13, 14 and 17 | Yes | Steps 13 (Figure 8), 14 (Figure 9), 22 (Figures 11 to 14) and 12 (Figure 17) |
| Supplementary Appendix Figure 21 (sensitivity analysis) | Yes (about 20 hours of computing) | `Code/sensitivity/` |
| Supplementary Appendix Figure 23 (by hour of the week) | The uniform lines, if you supply TomTom's hourly speeds (see below) | `Code/hour_of_week/` |
| Supplementary Appendix Figures 1, 2, 3, 4 and 10 (maps) | No: drawn on the official district map, which is not redistributed | `Code/records/maps/` |
| Supplementary Appendix Figures 5 and 6 | No: they show the population-weighted homes | |
| Supplementary Appendix Figures 15, 16, 18, 19, 20 and 22 | No: population-weighted | |

The uniform homes (in the data record) were drawn evenly by area over the populated districts and placed at the centre of a building; they show only which districts have residents, not how many.

## What you need

- **R 4.5.2** with the packages and versions in [SESSION.md](SESSION.md), all from CRAN. The route searches were run with **dodgr 0.4.3**; other versions may give slightly different routes. The figures are drawn with the package **ragg**, as the article's were; without it, some figure steps stop and the others fall back to R's own drawing device, whose pixels differ slightly (the plotted values are the same).
- **Python 3** with **numpy** (step 04), **Pillow** (the hour-of-the-week figure and Figure 1) and **shapely** (the records of the regions and the sampling). Supplementary Appendix Figure 23 is rendered with Google Chrome, Figure 1 with the R package magick (and saved as the article's file with Pillow).
- **The data record** (doi:[10.5281/zenodo.25231026](https://doi.org/10.5281/zenodo.25231026), about 2 GB, Open Database License): the networks, the homes and facilities with their joins to the networks, the OpenStreetMap extract and every step's output, with the values used in the article. Download its files and unpack them into a folder named `data_record` in the top folder of this repository, or anywhere else with the environment variable `CDOE_DATA_RECORD` set to that folder.
- About 16 GB of memory. The main steps take about 3 hours on a laptop; the sensitivity analysis takes about 20 hours more.

## How to run

Run every command from the top folder of this repository. The first argument of each step is the sample: `1` is the uniform sample, the only one whose inputs are shared.

| Step | Command | What it makes | Time |
|---|---|---|---|
| 01 | `Rscript Code/01_car_distances.R 1` | The drives between the homes, the facilities, the bus stops and the metro entrances, on the car network | about 25 min |
| 02 | `Rscript Code/02_walk_distances.R 1` | The walks between the homes, the facilities, the bus stops and the metro entrances, on the walking network | about 10 min |
| 03 | `Rscript Code/03_same_building.R 1` | The drive between a home and a facility in the same building set to 0 | about 1 min |
| 04 | `python Code/04_dropoff_walks.py` | The walk from where a car drops a rider to each rapid-bus platform | under 1 min |
| 05 | `Rscript Code/05_home_stop_walks.R 1` | Every home's walk to every bus stop and metro entrance | about 35 min |
| 06 | `Rscript Code/06_stop_walks.R` | The walk between every two bus stops | about 20 min |
| 07 | `Rscript Code/07_straight_line_choices.R 1` | The facility targets, stops and stations chosen by straight line | about 1 min |
| 08 | `Rscript Code/08_route_search.R 1` | The routes of every trip at every traffic speed | about 16 min |
| 09 | `Rscript Code/09_tables.R 1` | Table 1 | about 2 min |
| 10 | `Rscript Code/10_travel_times.R 1` | The travel-time measures at every speed and the break-even speeds | about 55 min |
| 11 | `Rscript Code/11_breakeven_speeds_in_text.R 1` | The break-even speeds quoted in the text | seconds |
| 12 | `Rscript Code/12_travel_time_figures.R` | Figures 2, 3 and 4, Supplementary Appendix Figure 17 and the time saved quoted in the Results | about 2 min |
| 13 | `Rscript Code/13_metro_speed_figure.R` | Supplementary Appendix Figure 8 | seconds |
| 14 | `Rscript Code/14_bus_speed_figure.R` | Supplementary Appendix Figure 9 | about 1 min |
| 15 | `Rscript Code/15_monte_carlo_convergence_figure.R` | Supplementary Appendix Figure 7 (the uniform curves) | about 1 min |
| 16 to 18 | `Rscript Code/16_facility_targets_three_ways.R 1`, `Rscript Code/17_first_stop_three_ways.R 1`, `Rscript Code/18_facility_stops_three_ways.R` | Supplementary Appendix Table 2 (the facility rows and the uniform rows) | under 1 min each |
| 19 | `Rscript Code/19_distances_three_ways.R facilities`, then `... 1` | Supplementary Appendix Table 3 (the facility rows and the uniform rows) | under 1 min each |
| 20, 21 | `Rscript Code/20_home_join_distances.R`, `Rscript Code/21_trip_paths.R 1` | Two numbers of the Methods: how far the homes are from where their trips start, and that every trip has a transit path | under 1 min |
| 22 | `Rscript Code/22_facility_transit_figures.R` | Supplementary Appendix Figures 11 to 14 | about 2 min |

The sensitivity analysis (Supplementary Appendix Figure 21 and its numbers in the text) runs after the main steps: `bash Code/sensitivity/run_sensitivity.sh` (about 20 hours; its steps and their times are listed at the top of that file). It begins with the shortest drives that one of its rows uses (`Rscript Code/01_car_distances.R 1 --shortest`, then `Rscript Code/03_same_building.R 1 --shortest`: every road weight 1). The hour-of-the-week analysis needs TomTom's hourly speeds (below); its three steps are `Rscript Code/hour_of_week/01_hour_of_week.R 1`, `python Code/hour_of_week/02_figure.py` and `python Code/hour_of_week/03_figure_tiff.py`.

Each step writes to `outputs/` (or to the folder in `CDOE_OUT`). It reads the outputs of earlier steps from `outputs/` when they are there, and otherwise from the copies in `data_record/checkpoints/`, which hold the values the article's results were computed from; so any step can be run on its own. Each deposited input is checked against its MD5 fingerprint before use.

To run all main steps in order: `bash Code/run_all.sh`.

## Inputs that are not shared

- **Per-district population** (General Authority for Statistics): restricted; not available from the authors. Without it, the population-weighted sample cannot be drawn. The code that drew both samples is in `Code/records/sampling/`, for reading.
- **The official district map** of the Riyadh Region Municipality, used for the maps and to name each home's and facility's region: available on the Riyadh Region Spatial Portal (<https://maps.alriyadh.gov.sa/geoportal/geomap>); it is not redistributed here. The region of every dental facility is deposited (`Data/regions_facilities.csv`), so no step of the analysis needs the map. `Code/records/maps/README.md` explains how to redraw the maps with it.
- **TomTom Traffic Index** hourly road speeds by weekday for Riyadh (<https://www.tomtom.com/traffic-index/>): not ours to share. The code holds only the few numbers the article uses from it: the all-day average (37.8 km/h, the mean of the 2024 hourly speeds for the city from 5 am to midnight), the evening rush-hour average (24.8 km/h) and the lowest and highest hourly speeds drawn in Supplementary Appendix Figure 9 (24.4 and 57.9 km/h). To draw Supplementary Appendix Figure 23, save TomTom's table as `Data/tomtom_hourly_speeds.csv` (its columns are described at the top of `Code/hour_of_week/01_hour_of_week.R`).
- **Google Maps**: departure times, station busyness and the walking routes of 10 homes that the walking network cannot reach (9 of the uniform sample) were taken from Google Maps. Google's content is not redistributed, apart from the lines of 36 bus rides drawn by hand along the bus line Google Maps shows and the positions of 161 bus stops placed where Google Maps shows them (in the data record; see its `NETWORKS.md`); the waits, crowding delays and walking lengths computed from it are (`Data/`, see `DATA_DICTIONARY.md`). The raw timetables are needed only to recompute the waits; that code is in `Code/not_runnable/`, `Code/sensitivity/not_runnable/` and `Code/hour_of_week/not_runnable/`.

## Folders

```
Code/                 the analysis, as numbered steps
Code/lib/             functions the steps share
Code/sensitivity/     the sensitivity analysis (Supplementary Appendix Figure 21)
Code/hour_of_week/    timing by hour of the week (Supplementary Appendix Figure 23)
Code/not_runnable/    how the waits were computed from Google Maps' departure times (for reading)
Code/records/         code that needs inputs which cannot be shared (maps, the comparison
                      with Google Maps, the drawing of the samples, the regions) and Figure 1
Data/                 small public inputs (described in DATA_DICTIONARY.md)
data_record/          the data record, downloaded separately (not tracked)
outputs/              made by the scripts (not tracked)
```

The data record holds `osm/` (the OpenStreetMap extract: Geofabrik's GCC States extract of 11 December 2025), `networks/` (the car, walking and transit networks as used), `points/` (the uniform homes and the facility centres, with their joins to the networks), `corrections/` (the hand corrections to the OpenStreetMap roads and paths), `checkpoints/` (every step's output, with the values used in the article) and `NETWORKS.md`, an account of how the networks were built. The scripts that built the networks are not part of the deposit; the networks are deposited as used.

## Data and licences

- Code: [MIT](LICENSE).
- Data in `Data/`: [CC BY 4.0](DATA_LICENSE.md) for the authors' data; the Royal Commission for Riyadh City's bus stop and metro station files, kept here as downloaded, remain under that portal's terms.
- The data record: Open Database License (it is built from OpenStreetMap data, © OpenStreetMap contributors); building footprints from Microsoft's Global ML Building Footprints (CDLA Permissive 2.0).
- The private dental facilities are reused from a separate field census. If you use the facility data, please cite it: Alshihayb TS, Aldossri M, Alasmary SS, et al. *Spatial Sampling Framework for Dental Facilities: Riyadh* [data and code]. Zenodo; 2026. doi:[10.5281/zenodo.21658240](https://doi.org/10.5281/zenodo.21658240).

## Citation

Please cite the article. To cite this code and data, use the concept DOI [10.5281/zenodo.21381692](https://doi.org/10.5281/zenodo.21381692), which always resolves to the latest version, or the version DOI shown on Zenodo; see [CITATION.cff](CITATION.cff).

## Contact

For questions, open an issue on GitHub, or write to the corresponding author named in the article.
