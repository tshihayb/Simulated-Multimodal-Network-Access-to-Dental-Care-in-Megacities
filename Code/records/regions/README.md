# Regions of the facilities and homes on the official district map

The analyses report results by region (Center, East, North, South, West). A facility's region is taken from the facility file
(`Data/all facilities.xlsx`, column `new_region`, the official region as determined by the Riyadh Municipality); a home's region is the
region of the district of the official district map that contains it. These two scripts are the record of how each was set beside the
official district map.

**They need the official district map of the Riyadh Region Municipality, which is not redistributed.** The reader supplies it as
`Data/official_district_map.geojson`, or names it with the environment variable `CDOE_DISTRICT_MAP`: the 190 districts of the study
(the 189 districts of the municipality's district layer and the Diplomatic Quarter, Assafarat, from its base map), in degrees, each
with the properties `district` (English name) and `region`. The district map is published on the Riyadh Region Spatial Portal.

| Script | What it does | Inputs | Output |
|---|---|---|---|
| `01_facility_regions.py` | Puts each of the 766 facilities with dental services on the official map at its census point and at the centre of its building, and sets the district and region found beside the facility file's own (all 766 agree, at both points). | `Data/all facilities.xlsx`; `data_record/points/facility_centres.csv`; the official district map | `regions/facility_regions.csv` in the output folder |
| `02_home_regions_s1.py` | Puts each of the 10,000 homes of the uniform sample on the official map: every home lies inside exactly one district; gives each home its region and counts the homes by region (Center 764, East 2,825, North 1,953, South 3,145, West 1,313). Where the home-drawing program's list of the district drawn for each home is supplied (`sampling/drawn_uniform_official.csv` in the output folder, from `Code/records/sampling/`), it also counts the homes inside their drawn district. | `data_record/points/homes_uniform_s1.csv`; the official district map | `regions/home_regions_s1.csv` in the output folder (shared as `Data/regions_homes_s1.csv`) |

Run from the repository's top folder, for example `python Code/records/regions/01_facility_regions.py` (a few seconds each). Both use
`lib/geo_utm.py` (in this folder) for the projection to UTM zone 38N (EPSG:32638).

The region of each facility is already in the deposited `data_record/points/facility_centres.csv` (`region_census`, `region_centre`);
the district outlines are not deposited.
