# Data license

The **code** in this repository (`Code/`) is licensed under the MIT License
(see [`LICENSE`](LICENSE)). The **data** in `Data/` is licensed as described
below.

## Author-created data (CC BY 4.0)

The following datasets were compiled or derived by the author and are released
under the **Creative Commons Attribution 4.0 International (CC BY 4.0)** license
(<https://creativecommons.org/licenses/by/4.0/>):

- `all facilities.xlsx`: the **34 public** facility records (compiled from the Saudi
  Ministry of Health) plus this file's compilation and coding. The **876 private**
  records are reused from a source study — see "Reused data" below.
- `2025_06_22_List_of_Riyadh_dsitricts_stripped_of_population.xlsx`: district
  name / region reference list (stripped of population).
- `riyadh_bus_routes_by_code.rds` and `Final_Routes_Processed.csv`: bus-route
  tables derived from the transit stop data.

**Attribution:** Talal Alshihayb, *Simulated Multimodal Network Access to Dental
Care in Megacities* (2026), <https://github.com/tshihayb/Simulated-Multimodal-Network-Access-to-Dental-Care-in-Megacities>.

## Reused data — private dental-facility census (CC BY 4.0)

The **876 private** dental-facility records in `all facilities.xlsx` (of which 732
provide dental services) are the field-validated census from a **separate source
study**, reused here under its CC BY 4.0 license. Attribution is required; if you use
the facility data, please cite the source rather than this repository:

> Alshihayb TS, Aldossri M. *Spatial Sampling Framework for Dental Facilities —
> Riyadh* [data and code]. Zenodo; 2026. <https://doi.org/10.5281/zenodo.21658240>
> (CC BY 4.0). Companion article: *Validating Dental Sampling Frames in Rapidly
> Expanding Cities: The Riyadh Case*, JDR Clinical & Translational Research, 2026.

(Confirm the exact author list, DOI, and article details against that repository's
own `CITATION.cff`.)

## Third-party data (original terms apply)

These layers are redistributed here for reproducibility and remain under the
license of their original providers. Consult the source before reuse:

- `districts.geojson`, `metro-stations-in-riyadh-...geojson`,
  `bus-stops-in-riyadh-...geojson`, and the `_official_district_*.geojson`
  overlays originate from Riyadh open-data sources (Royal Commission for Riyadh
  City / Riyadh municipality open data). They are provided under those open-data
  terms.
- The road network is built from **OpenStreetMap** data (© OpenStreetMap
  contributors, licensed under the **Open Database License, ODbL**). The OSM
  extract itself is **not** included in this repository (see the README for the
  download link).

## Restricted data (not distributed)

Per-district population figures for Riyadh (GASTAT) are legally restricted and
are **not** included in this repository in any form. See the README section
"Data availability and reproducibility limits."
