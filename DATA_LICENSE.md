# Data licence

The **code** in this repository (`Code/`) is licensed under the MIT License (see [`LICENSE`](LICENSE)). The **data** in `Data/` are licensed as described below. The road, walking and transit networks, the homes and facilities with their joins to the networks, and the intermediate results are in the separate data record (doi:10.5281/zenodo.25231026), under the Open Database License (see that record's `LICENSE.md`).

## Data compiled or computed by the authors (CC BY 4.0)

Released under the Creative Commons Attribution 4.0 International licence (<https://creativecommons.org/licenses/by/4.0/>):

- `all facilities.xlsx`: the 34 public facility records (compiled from the Saudi Ministry of Health), and this file's compilation and coding. The 876 private records are reused from a source study (below).
- `riyadh_bus_routes_by_code.rds` and `Final_Routes_Processed.csv`: bus-route tables derived from the transit stop data.
- The waits, crowding delays and walking lengths computed by the authors (files named in `DATA_DICTIONARY.md`): the expected wait by line, for the whole week and by hour, computed from the departure times published in Google Maps; the crowding delays by station and hour, computed from the station busyness in Google Maps' popular times; and, for the 9 homes of the uniform sample that the walking network cannot reach, the length in metres of the shortest walking route Google Maps offered to each of their stops, metro entrances and facilities (the article's tenth such home belongs to the population-weighted sample and is not shared). The waits and crowding delays are the authors' own computed numbers. Apart from those walking lengths, no Google Maps content (timetables, popular-times charts, route lines or other answers) is included.
- `regions_facilities.csv` and `regions_homes_s1.csv`: the region (one of five) of each facility and of each home of the uniform sample, read from the official district map of the Riyadh Region Municipality. The map itself is not included.

**Attribution:** Alshihayb TS, et al. *Simulated Multimodal Network Access to Dental Care in Megacities* (code and data, version 2.0.0). Zenodo; 2026. <https://doi.org/10.5281/zenodo.21381692>.

## Reused data: the private dental-facility census (CC BY 4.0)

The 876 private dental-facility records in `all facilities.xlsx` (of which 732 provide dental services) are the field-validated census of a separate study, reused under its CC BY 4.0 licence. If you use the facility data, please cite that source:

> Alshihayb TS, Aldossri M, Alasmary SS, et al. *Spatial Sampling Framework for Dental Facilities: Riyadh* [data and code]. Zenodo; 2026. <https://doi.org/10.5281/zenodo.21658240> (CC BY 4.0). Companion article: Alshihayb TS, Aldossri M, Alasmary SS, et al. Validating Dental Sampling Frames in Rapidly Expanding Cities: Riyadh Case. *JDR Clinical & Translational Research*. 2026. doi:10.1177/23800844261488852.

## Third-party data (original terms apply)

- `bus-stops-in-riyadh-by-bus-route-direction-and-shelter-type-2024.geojson` and `metro-stations-in-riyadh-by-metro-line-and-station-type-2024.geojson`: the Royal Commission for Riyadh City's open data (2024), redistributed unchanged, as downloaded, for reproducibility, under that portal's open-data terms.
- OpenStreetMap: the networks are built from OpenStreetMap data (© OpenStreetMap contributors, Open Database License). They are in the data record, not in this repository.

## Not distributed

- Per-district population figures for Riyadh (GASTAT) are restricted and are not included in any form, nor is anything derived from them (population-weighted points, weights or results).
- The official district map of the Riyadh Region Municipality is not redistributed; it is available on the Riyadh Region Spatial Portal (<https://maps.alriyadh.gov.sa/geoportal/geomap>).
- TomTom Traffic Index data are not redistributed. The code holds only a few numbers taken from TomTom's 2024 hourly speeds for Riyadh city, as the article uses them: the all-day average, 37.8 km/h (the mean from 5 am to midnight; kept unrounded in Supplementary Appendix Figure 9, with the lowest and highest of those hourly speeds, 24.4 and 57.9 km/h), and the evening rush-hour average, 24.8 km/h.
- Google Maps content is not redistributed, apart from the walking lengths above, the lines of 36 bus rides drawn by hand along the bus line Google Maps shows and the positions of 161 bus stops placed where Google Maps shows them (in the data record; see its `NETWORKS.md`).
