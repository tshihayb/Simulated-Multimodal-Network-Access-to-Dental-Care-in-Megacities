# The land area of each district of the official district map, for the district draw (02_draw_districts.R).
# Input: the official district map of the Riyadh Region Municipality, which is not redistributed: the reader supplies it as
#   Data/official_district_map.geojson, or the file named by the environment variable CDOE_DISTRICT_MAP (190 districts, in degrees, with
#   the properties "district" and "region").
# Output (output folder, sampling/): official_district_areas.csv, the 190 districts in name order with their region and land area (m2, in
#   UTM zone 38N, EPSG:32638, by the same formula as the home-drawing program).
# Run from the repository's top folder:  python Code/records/sampling/01_district_areas.py   (a few seconds)
import csv, json, math, os, sys
import numpy as np, shapely
from shapely.geometry import shape
sys.path.insert(0, "Code"); from paths import dat, outp, need
F_DIST = need(os.environ.get("CDOE_DISTRICT_MAP", dat("official_district_map.geojson")))
_a = 6378137.0; _f = 1 / 298.257223563; _k0 = 0.9996; _n = _f / (2 - _f)
_A = _a / (1 + _n) * (1 + _n**2 / 4 + _n**4 / 64)
_al = (_n / 2 - 2 * _n**2 / 3 + 5 * _n**3 / 16, 13 * _n**2 / 48 - 3 * _n**3 / 5, 61 * _n**3 / 240)
_lon0 = math.radians(45.0)
def fwd(lon, lat):
    lon = np.radians(np.asarray(lon, float)); lat = np.radians(np.asarray(lat, float))
    t = np.sinh(np.arctanh(np.sin(lat)) - 2 * math.sqrt(_n) / (1 + _n) * np.arctanh(2 * math.sqrt(_n) / (1 + _n) * np.sin(lat)))
    xi = np.arctan2(t, np.cos(lon - _lon0)); eta = np.arctanh(np.sin(lon - _lon0) / np.sqrt(1 + t * t))
    E = eta + sum(a * np.cos(2 * j * xi) * np.sinh(2 * j * eta) for j, a in enumerate(_al, 1))
    N = xi + sum(a * np.sin(2 * j * xi) * np.cosh(2 * j * eta) for j, a in enumerate(_al, 1))
    return 500000 + _k0 * _A * E, _k0 * _A * N
F = json.load(open(F_DIST, encoding="utf-8"))["features"]
rows = []
for f in F:
    g = shapely.transform(shape(f["geometry"]), lambda c: np.column_stack(fwd(c[:, 0], c[:, 1]))); g = g if g.is_valid else g.buffer(0)
    rows.append((f["properties"]["district"], f["properties"]["region"], g.area))
rows.sort(key=lambda r: r[0])
assert len({r[0] for r in rows}) == len(rows) == 190
with open(outp("sampling", "official_district_areas.csv"), "w", newline="", encoding="utf-8") as fh:
    w = csv.writer(fh); w.writerow(["district", "region", "area_m2"]); [w.writerow([a, b, repr(float(c))]) for a, b, c in rows]
print("official_district_areas.csv:", len(rows), "districts; total area", round(sum(r[2] for r in rows) / 1e6, 1), "km2")
