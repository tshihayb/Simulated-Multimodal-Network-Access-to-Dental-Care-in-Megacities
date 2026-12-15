# How the homes of the uniform sample were drawn

The uniform sample's 10,000 homes (origins) are deposited in `data_record/points/homes_uniform_s1.csv` (id, x, y in UTM zone 38N,
EPSG:32638). These scripts are the record of how they were drawn. **They cannot be run from the deposited files alone**: they need the
official district map of the Riyadh Region Municipality (not redistributed) and, for the list of populated districts, the GASTAT district
table of the 2022 census, which is restricted. Neither is deposited, and no figure from the GASTAT table appears in these scripts.

## Steps

| Script | What it does | Inputs | Output (output folder, `sampling/`) |
|---|---|---|---|
| `01_district_areas.py` | The land area of each of the 190 districts (m2, UTM zone 38N), in name order. | the official district map | `official_district_areas.csv` |
| `02_draw_districts.R` | The district of each home: 10,000 draws with replacement among the populated districts (population above zero in the GASTAT table), each in proportion to its land area, with `set.seed(1234)`. This is the same as a uniform point over the populated area. | `official_district_areas.csv`; the GASTAT district table | `populated_districts_official.txt`, `drawn_uniform_official.csv` |
| `03_homes_in_buildings.py` | Each home placed in a homes' building of its district, chosen in proportion to footprint area (numpy generator seeded 1234), at the building's centre (the centroid, or an interior point where the centroid falls outside the outline). Homes' buildings: Microsoft Global ML Building Footprints of 30 to 5,000 m2, not on land OpenStreetMap maps as a non-home use and not holding an OpenStreetMap building marked as a non-home. | the official district map; OpenStreetMap's mapped areas and building points (from the deposited extract, `data_record/osm/`); the Microsoft footprint tiles; the model's box; `drawn_uniform_official.csv` | `homes_uniform_buildings.csv` (before the check below) |

The official district map: `Data/official_district_map.geojson`, or the file named by the environment variable `CDOE_DISTRICT_MAP`
(190 districts in degrees, with the properties `district` and `region`; published on the Riyadh Region Spatial Portal). The GASTAT table:
`Data/2025_06_22_List_of_Riyadh_dsitricts.xlsx` (sheet `Sheet2`, with the columns District name in English and Population).
The inputs of step 3 are given as arguments (`--areas`, `--osm-buildings`, `--tiles`, `--box`); its header lists them.

## The check of every home's building on satellite imagery

The footprints are in places older than the newest photographs, so every home's footprint was then checked on satellite imagery, as
described in Supplementary Appendix Box 2 (section 2.7): each footprint was outlined on the newest Esri World Imagery photograph and read
as a building, no roofed structure, a building under construction, or cannot tell, by a first reader, a second reader for every footprint
not clearly a building, every footprint more than 400 m from the street its home joins and a random 1 in 10 of the rest, and a third
reader where the two differed or either could not tell.

In the uniform sample, 1,682 homes (1,231 whose footprint held no building and 451 that could not be judged) were drawn again by the same
rule as step 3: a building of the home's own district, in proportion to footprint area, from the same list of homes' buildings, placed
at its centre. Candidates were drawn three at a time in the first round, ten in the second and thirty in the third, each read the same
way, and the first that held a building was taken (taking the first that passes is the same as drawing one at a time). The generator
for the candidates of round r was numpy's `default_rng(2026120400 + 10 r + 1)`. 1,554 homes were placed in the first round, 123 in the
second and 5 in the third. Homes whose building was seen stayed exactly where they were. The deposited homes are those after this check.

The scripts of the check (the photographs, the reading sheets, the readers' records and the rounds of candidates) are not in this folder:
they need the satellite photographs, which cannot be redistributed.
