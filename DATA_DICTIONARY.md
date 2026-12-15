# Data dictionary

The small inputs kept in this repository, in [`Data/`](Data/). The networks, the homes and the facilities with their joins to the
networks, and the outputs of the long steps are in the separate data record (see the [README](README.md)); its `NETWORKS.md` describes
them. Coordinates are geographic (WGS84, EPSG:4326) unless noted; the scripts project them to UTM zone 38N (EPSG:32638) for distances.
Licences: [DATA_LICENSE.md](DATA_LICENSE.md).

| File | What it holds | Read by |
|---|---|---|
| `all facilities.xlsx` | The dental facility inventory (910 facilities, 766 with dental services) | `Code/records/regions/01_facility_regions.py` |
| `regions_facilities.csv` | The region of each of the 766 dental facilities | `Code/lib/facility_groups.R` |
| `regions_homes_s1.csv` | The region of each of the 10,000 homes of the uniform sample | no step (for readers) |
| `metro-stations-in-riyadh-by-metro-line-and-station-type-2024.geojson` | Riyadh Metro stations (open data, 2024) | `Code/01_car_distances.R` |
| `bus-stops-in-riyadh-by-bus-route-direction-and-shelter-type-2024.geojson` | Riyadh bus stops (open data, 2024) | the source of the bus stops in the data record |
| `Final_Routes_Processed.csv`, `riyadh_bus_routes_by_code.rds` | The order of the stops along each bus route, as in version 1.0.0 | not read by the scripts of this version |
| `waits_by_line.csv` | Each line's average wait over the week | `Code/08_route_search.R`, `Code/hour_of_week/01_hour_of_week.R` |
| `waits_sensitivity_rows.csv` | Each line's waits for the sensitivity analysis | `Code/08_route_search.R` (sensitivity rows) |
| `waits_by_line_and_hour.csv` | Each line's wait and crowding delay in each hour of the week | `Code/hour_of_week/01_hour_of_week.R` |
| `waits_by_mode_and_hour.csv` | Each mode's mean wait in each hour of the week | `Code/hour_of_week/02_figure.py` |
| `google_walks_s1.csv`, `google_walks_table_clinics_s1.csv`, `google_walks_trips_s1.csv` | Walking lengths for the 9 uniform homes the walking network cannot reach | `Code/08_route_search.R`, `Code/09_tables.R` |
| `validation/` | The list of journeys asked of Google Maps for Supplementary Appendix Table 1 | `Code/records/validation/` |

---

## `all facilities.xlsx` (sheet `Sheet1`)

Dental facility inventory for Riyadh. **910 rows**, **10 columns** (exactly the fields below; no contact, survey or quality-control
fields are distributed).

Of the 910 facilities, **766 provide dental services** (732 private and 34 public); the other 144 are facilities without dental
services, kept for context. Ownership overall: 876 private, 34 public.

> **Provenance.** The **876 private** facilities (including the 732 with dental services) are the field-validated census of a separate
> source study, reused here under CC BY 4.0: Alshihayb TS, Aldossri M, et al. *Spatial Sampling Framework for Dental Facilities:
> Riyadh*. Zenodo. <https://doi.org/10.5281/zenodo.21658240>. The **34 public** facilities were compiled from the Saudi Ministry of
> Health for this study. If you use the facility data, please cite that source dataset (and its companion article), not only this
> repository.

| Column | Type | Description | Values |
|---|---|---|---|
| `id` | integer | Facility identifier (unique within the file; the `id` of every other facility file). | |
| `district_in_arabic` | text | District of the facility (Arabic). | |
| `district_in_english` | text | District of the facility (English). | |
| `new_region` | categorical | Region of the facility. | `North`, `East`, `Center`, `West`, `South` |
| `type_of_clinic` | categorical | Facility type (full classification). | `Dental clinic only`; `Polyclinic/Cosmetic clinic with dental`; `Polyclinic/Cosmetic clinic without dental`; `Hospital with dental`; `Hospital without dental`; `Primary care center with dental clinic`; `Specialized dental center` |
| `longitudes` | numeric | Longitude (decimal degrees, WGS84). | |
| `latitudes` | numeric | Latitude (decimal degrees, WGS84). | |
| `type_with_dental` | categorical | For facilities **with** dental services, the facility category; blank otherwise. | `Dental clinic only`; `Polyclinic/Cosmetic clinic`; `Hospital`; `Primary care center`; `Specialized dental center` |
| `type_without_dental` | categorical | For facilities **without** dental services, the facility category; blank otherwise. | `Polyclinic/Cosmetic clinic`; `Hospital` |
| `private_or_public` | categorical | Ownership sector. | `Private`, `Public` |

A facility has dental services when `type_with_dental` is not blank. The analysis places each of the 766 at the centre of its
building (the data record's `points/facility_centres.csv`, described in its `NETWORKS.md`).

## `regions_facilities.csv`

The region of each of the 766 dental facilities, as the results by region use it (Supplementary Appendix Figures 11 and 12): the
region of the official district in which the facility's building centre lies. For every facility it is the same as `new_region` in
`all facilities.xlsx`. 766 rows.

| Column | Description |
|---|---|
| `id` | Facility identifier, as in `all facilities.xlsx`. |
| `region` | `Center`, `East`, `North`, `South` or `West`. |

## `regions_homes_s1.csv`

The region of each of the 10,000 homes of the uniform sample: the region of the official district that contains the home
(`Code/records/regions/02_home_regions_s1.py`). No step of the analysis reads it: the article's results by the homes' region are all from the
population-weighted sample. Center 764, East 2,825, North 1,953, South 3,145 and West 1,313 homes. 10,000 rows.

| Column | Description |
|---|---|
| `id` | Home identifier, as in the data record's `points/homes_uniform_s1.csv`. |
| `region` | `Center`, `East`, `North`, `South` or `West`. |

## GeoJSON layers (Royal Commission for Riyadh City, open data portal, 2024)

| File | Contents | Key properties |
|---|---|---|
| `metro-stations-in-riyadh-by-metro-line-and-station-type-2024.geojson` | Riyadh Metro stations by line and station type. | line, station type, geometry |
| `bus-stops-in-riyadh-by-bus-route-direction-and-shelter-type-2024.geojson` | Riyadh bus stops by route, direction and shelter type. | route, direction, shelter, geometry |

The data record's `NETWORKS.md` describes how the stops and stations of the transit network were taken from these layers and
corrected. The official district map of the Riyadh Region Municipality is not included (see the README).

## `Final_Routes_Processed.csv` and `riyadh_bus_routes_by_code.rds`

The order of the stops along each bus route, as used by version 1.0.0 of this code. The scripts of this version do not read them:
the transit network, with every route's rides, is in the data record. `Final_Routes_Processed.csv` has one row per consecutive stop
pair:

| Column | Description |
|---|---|
| `Route_ID` | Route and direction (for example `10_1`). |
| `Segment_Seq` | Order of the segment along the route. |
| `From_Name`, `To_Name` | Names of the two stops. |
| `Distance_m` | Length of the segment (metres). |
| `Status` | Processing status flag. |
| `From_Code`, `To_Code` | Codes of the two stops. |

`riyadh_bus_routes_by_code.rds` is an R object holding the same routes keyed by route code.

## The waits (computed by the authors from the departure times shown by Google Maps)

Every wait is that of a rider arriving at a random moment: over the gaps g between departures listed from an hour,
sum(g^2) / (2 sum(g)) minutes. An hour whose first departure is 60 minutes or more away has no service. Lines: the metro by line
(`Line1` to `Line6`, both directions together), the rapid bus (`brt`) and the bus by route direction (`route_direction`, for example
`11_1`). The departure times themselves are Google's content and are not shared; the scripts that computed these files from them are
in `Code/not_runnable/`, `Code/sensitivity/not_runnable/` and `Code/hour_of_week/not_runnable/`.

### `waits_by_line.csv` (118 lines; the main analysis)

| Column | Description |
|---|---|
| `mode`, `key` | `metro`, `brt` or `bus`; the line. |
| `rides` | The line's rides (links between consecutive stops or stations) in the transit network. |
| `hours`, `days` | The hours (5 am to 11 pm, seven days) and the days with service. |
| `wait_week` | The mean wait over every hour with service (minutes). |
| `gap_week` | The mean gap between departures over the same hours (minutes). |
| `source` | `own timetable`, or for route 984, which has none: the mean of the bus route directions with their own timetable. |

### `waits_sensitivity_rows.csv` (118 lines; Supplementary Appendix Figure 21)

`mode`, `key`, `source` and `wait_week` as above, and:

| Column | Description |
|---|---|
| `wait_best`, `wait_worst` | The least and the most of the line's hourly waits (one day, one hour), leaving out each day's first and last hour with service. |
| `best_at`, `worst_at` | The day and hour of those waits. |
| `rush_gap` | Metro and rapid bus: the mean gap between departures on weekdays (Sunday to Thursday) from 4 pm to 7 pm. |
| `wait_missed3` | Metro and rapid bus: `wait_week` plus 3 times `rush_gap` (three departures missed because of crowding); bus: `wait_week`. |
| `wait_worst_missed3` | Metro and rapid bus: `wait_worst` plus 3 times `rush_gap`; bus: `wait_worst`. |

### `waits_by_line_and_hour.csv` (14,042 rows: 118 lines by 119 hours; Supplementary Appendix Figure 23)

| Column | Description |
|---|---|
| `mode`, `key`, `source` | As above. |
| `day`, `hour_start_24h` | The day (`Sunday` to `Saturday`) and the hour (6 to 22: the hour from 6:00 to 6:59 is 6). |
| `service` | `yes` when the line runs in that hour. |
| `wait_min` | The wait in that hour (minutes). |
| `crowd_min` | Metro and rapid bus: the crowding delay in that hour, the number of departures missed because of crowding times the hour's mean gap. The number missed follows the mode's mean station busyness in Google Maps' popular times (0 to 100): 0 when it is 50 or less, rising in step to 2 in the mode's busiest hour. Standard buses: 0. |
| `wait_crowd_min` | `wait_min` plus `crowd_min`. |
| `hour_wait` | Where the hour's wait comes from: `timetable`; `mean of the bus routes` (route 984); `week wait (one departure listed in the hour)` or `week wait (route not listed at the stop)` (the line's `wait_week`); `no departure`. |

### `waits_by_mode_and_hour.csv` (357 rows: 3 modes by 119 hours)

| Column | Description |
|---|---|
| `mode` | `Metro`, `BRT` or `Bus`. |
| `day`, `hour_start_24h` | As above. |
| `mean_wait_min` | The mean wait over the mode's lines running in that hour (minutes). |
| `lines_running` | The number of those lines. |

## Walking lengths from Google Maps (the uniform sample)

Ten homes of the two samples cannot reach the walking network (9 of the uniform sample, shared here; 1 of the population-weighted
sample, not shared). For them the model takes the shortest walking route Google Maps offered. Lengths in metres; `home` is the
home's `id` in the data record's `points/homes_uniform_s1.csv`.

| File | Rows | Columns |
|---|---|---|
| `google_walks_s1.csv` | 91 | `home`; `kind` (`stop`, `metro entrance`, or `public clinic nearest by the drive`); `code` (the stop code, the entrance's OpenStreetMap node, or the facility `id`); `google_shortest_m` |
| `google_walks_table_clinics_s1.csv` | 18 | the same columns, for the nearest private and public facility in the walking table (`kind` names which) |
| `google_walks_trips_s1.csv` | 203 | `home`; `clinic` (facility `id`); `google_min_m`, the walk to that facility, for the trips of the travel-time analysis |

## `validation/`

The journeys asked of Google Maps for the comparison of Supplementary Appendix Table 1 (Google's answers are not shared): drives and
walks from 1,000 homes of the uniform sample (125 for each pairing of the nearest, median, farthest or a random facility with private
or public), the walks and drives between every facility and its nearest stop and metro entrance, and the transfer walks. Each row
gives the model's own end points and the model's length; `Code/records/validation/README.md` describes the columns and the steps.

| File | Rows |
|---|---|
| `google_check_requests.csv` | 8,168 journeys asked, with their end points and the model's distance |
| `google_check_walks_final.csv` | The same 8,168, with the walks measured again on the final walking network (`model_m_first`, `model_m_final`) |
| `google_check_clinic_drives.csv` | 3,064 drives to and from each facility's nearest bus stop and metro entrance (4 for each of the 766) |
