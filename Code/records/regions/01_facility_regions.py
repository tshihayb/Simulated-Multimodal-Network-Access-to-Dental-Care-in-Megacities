# The district and region of each dental facility on the official district map, set beside the facility file's own district and region.
# The analyses take each facility's region from the facility file (column new_region, the facility's official region as determined by the
# Riyadh Municipality); the district map gives the regions of the homes. This record puts every facility with dental services (766) on
# the official district map, at its census point and at the centre of its building, and compares the district and region found with the
# facility file's.
# Inputs: Data/all facilities.xlsx; data_record/points/facility_centres.csv (each facility's census point and building centre);
#   the official district map of the Riyadh Region Municipality, which is not redistributed: the reader supplies it as
#   Data/official_district_map.geojson, or the file named by the environment variable CDOE_DISTRICT_MAP (190 districts, in degrees, with
#   the properties "district" and "region").
# Output (output folder, regions/): facility_regions.csv (one row per facility).
# Run from the repository's top folder:  python Code/records/regions/01_facility_regions.py   (a few seconds)
import collections, csv, hashlib, json, os, re, sys
import numpy as np, openpyxl, shapely
from shapely.geometry import shape
from shapely.strtree import STRtree

sys.path.insert(0, "Code"); sys.path.insert(0, os.path.join("Code", "records", "regions", "lib"))
from paths import dat, drec, outp, need
from geo_utm import fwd   # UTM 38N, as the map work used
F_FAC = need(dat("all facilities.xlsx"))
F_OFF = need(os.environ.get("CDOE_DISTRICT_MAP", dat("official_district_map.geojson")))
F_CEN = need(drec("points", "facility_centres.csv"), "cf5353ce")
OUT = []
def P(*a):
    s = " ".join(str(x) for x in a); print(s); OUT.append(s)
md5 = lambda p: hashlib.md5(open(p, "rb").read()).hexdigest()
P("Inputs: " + "; ".join(f"{os.path.basename(f)} MD5 {md5(f)[:8]}" for f in [F_FAC, F_OFF, F_CEN]))

# ---- the official map, in UTM 38N
def load(f):
    J = json.load(open(f, encoding="utf-8"))["features"]
    N = [x["properties"]["district"] for x in J]; R = [x["properties"]["region"] for x in J]
    G = [shapely.transform(shape(x["geometry"]), lambda c: np.column_stack(fwd(c[:, 0], c[:, 1]))) for x in J]
    G = [g if g.is_valid else shapely.make_valid(g) for g in G]
    return N, R, G, STRtree(G)
NN, NR, NG, NT = load(F_OFF)
assert len(NN) == 190
P(f"map: {len(NN)} districts")

# ---- the facilities with dental services, from the facility file (as the model reads it: type_with_dental not empty)
wb = openpyxl.load_workbook(F_FAC, read_only=True, data_only=True); rows = wb["Sheet1"].iter_rows(values_only=True)
h = [re.sub(r"[^0-9a-z]+", "_", str(x).lower()).strip("_") for x in next(rows)]
FAC = [dict(zip(h, r)) for r in rows if any(v is not None for v in r)]
FAC = [r for r in FAC if r["type_with_dental"] is not None and str(r["type_with_dental"]).strip() != ""]
CEN = {r["id"]: r for r in csv.DictReader(open(F_CEN, encoding="utf-8"))}
P(f"facilities with dental services in the facility file: {len(FAC)}; with a building centre: {sum(str(r['id']) in CEN for r in FAC)}")
def num(v): return float(re.sub(r"[^0-9.\-]", "", str(v)))
def where(T, N, R, G, x, y):
    p = shapely.Point(x, y); hit = T.query(p, predicate="within")
    if len(hit) == 0: return "(none)", "(none)", 0.0
    i = int(hit[0]); return N[i], R[i], G[i].boundary.distance(p)
res = []
for r in FAC:
    i = str(r["id"]); c = CEN[i]
    lon, lat = num(r["longitudes"]), num(r["latitudes"])
    assert abs(lon - float(c["census_lon"])) < 1e-6 and abs(lat - float(c["census_lat"])) < 1e-6, f"census point of {i} differs from the facility centres file"
    (x0,), (y0,) = fwd([lon], [lat]); (x1,), (y1,) = fwd([float(c["centre_lon"])], [float(c["centre_lat"])])
    n0 = where(NT, NN, NR, NG, x0, y0); n1 = where(NT, NN, NR, NG, x1, y1)
    rec_r = str(r["new_region"]).strip(); rec_d = str(r["district_in_english"]).strip()
    res.append(dict(id=i, sector=r["private_or_public"], type=r["type_with_dental"], file_district=rec_d, file_region=rec_r,
                    official_district_census=n0[0], official_region_census=n0[1],
                    official_edge_m_census=round(n0[2], 1),
                    official_district_centre=n1[0], official_region_centre=n1[1], official_edge_m_centre=round(n1[2], 1)))
# the districts and regions the facility centres file gives (official map, census point and centre), those the file has
KC = [k for k in ("district_census", "region_census", "district_centre", "region_centre") if k in next(iter(CEN.values()))]
if KC:
    for x in res:
        c = CEN[x["id"]]
        assert all(c[k] == x["official_" + k] for k in KC), x["id"]
    P(f"the official map's {', '.join(KC)} here equal the facility centres file's for all facilities: True")

def cnt(f): return sum(1 for x in res if f(x))
P("")
P("RESULT 1, the region in the facility file (what the figures and tables use) against the map, at the building centre (census point in brackets):")
a = cnt(lambda x: x["official_region_centre"] != x["file_region"]); b = cnt(lambda x: x["official_region_census"] != x["file_region"])
P(f"   official map: the map's region differs from the file's for {a} facilities ({b})")
P("RESULT 2, facilities whose map region (centre or census point) differs from the file's region:")
for x in res:
    if x["official_region_centre"] != x["file_region"] or x["official_region_census"] != x["file_region"]:
        P(f"   facility {x['id']} ({x['sector']}, {x['type']}): file {x['file_district']} / {x['file_region']}; official map {x['official_district_centre']} / {x['official_region_centre']} at the centre "
          f"({x['official_edge_m_centre']} m from the district's edge), {x['official_district_census']} / {x['official_region_census']} at the census point ({x['official_edge_m_census']} m)")
# the file's district names against the map's (spelling check, for the record)
fd = {x["file_district"] for x in res}
P(f"RESULT 3, the facility file's district names: {len(fd)}; found among the map's 190 names: {len(fd & set(NN))}; facilities whose file district equals the official map's "
  f"(centre): {cnt(lambda x: x['file_district'] == x['official_district_centre'])} of {len(res)}")
P("   counts by region, file / official map at the centre: " + "; ".join(
  f"{r} {cnt(lambda x: x['file_region'] == r)} / {cnt(lambda x: x['official_region_centre'] == r)}" for r in ["Center", "East", "North", "South", "West"]))
FO = outp("regions", "facility_regions.csv")
with open(FO, "w", newline="", encoding="utf-8") as f:
    w = csv.DictWriter(f, fieldnames=list(res[0])); w.writeheader(); w.writerows(res)
P(f"written {FO} ({len(res)} rows)")
