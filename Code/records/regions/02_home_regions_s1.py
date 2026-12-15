# The district and region of each home of the uniform sample on the official district map.
# The homes file holds only id, x, y (UTM zone 38N); the model gives each home its region when it runs, from the district of the official
# map that contains it. This record puts each of the 10,000 homes on the official map, checks that each lies inside exactly one district
# (and, where the home-drawing program's list is supplied, inside the district drawn for it), and counts the homes by region.
# Inputs: data_record/points/homes_uniform_s1.csv; the official district map of the Riyadh Region Municipality, which is not redistributed:
#   the reader supplies it as Data/official_district_map.geojson, or the file named by the environment variable CDOE_DISTRICT_MAP (190
#   districts, in degrees, with the properties "district" and "region"); optional: the district drawn for each home
#   (output folder, sampling/drawn_uniform_official.csv, from Code/records/sampling/02_draw_districts.R).
# Output (output folder, regions/): home_regions_s1.csv (id, region: one row per home; shared as Data/regions_homes_s1.csv), and the
#   printed counts.
# Run from the repository's top folder:  python Code/records/regions/02_home_regions_s1.py   (a few seconds)
import collections, csv, hashlib, json, os, sys
import numpy as np, shapely
from shapely.geometry import shape
from shapely.strtree import STRtree
sys.path.insert(0, "Code"); sys.path.insert(0, os.path.join("Code", "records", "regions", "lib"))
from paths import dat, drec, outp, need
from geo_utm import fwd   # UTM 38N
F_H = need(drec("points", "homes_uniform_s1.csv"), "2609d250")
F_OFF = need(os.environ.get("CDOE_DISTRICT_MAP", dat("official_district_map.geojson")))
F_D = outp("sampling", "drawn_uniform_official.csv")   # optional
md5 = lambda p: hashlib.md5(open(p, "rb").read()).hexdigest()
OUT = []
def P(*a):
    s = " ".join(str(x) for x in a); print(s); OUT.append(s)
P("Inputs: " + "; ".join(f"{os.path.basename(f)} MD5 {md5(f)[:8]}" for f in [F_H, F_OFF]))
def load(f):
    J = json.load(open(f, encoding="utf-8"))["features"]
    G = [shapely.transform(shape(x["geometry"]), lambda c: np.column_stack(fwd(c[:, 0], c[:, 1]))) for x in J]
    G = [g if g.is_valid else shapely.make_valid(g) for g in G]
    return [x["properties"]["district"] for x in J], [x["properties"]["region"] for x in J], G, STRtree(G)
MN = load(F_OFF)
H = list(csv.DictReader(open(F_H, encoding="utf-8")))
D = {r["id"]: r["district"] for r in csv.DictReader(open(F_D, encoding="utf-8"))} if os.path.exists(F_D) else None
assert len(H) == 10000 and (D is None or set(D) == {h["id"] for h in H})
pts = shapely.points(np.array([[float(h["x"]), float(h["y"])] for h in H]))
def classify(M):
    N, R, G, T = M; idx = T.query(pts, predicate="within"); d = ["(none)"] * len(H); r = ["(none)"] * len(H); n = collections.Counter(idx[0])
    for p, g in zip(*idx): d[p] = N[g]; r[p] = R[g]
    return d, r, sum(1 for v in n.values() if v > 1)
dn, rn, mn = classify(MN)
reg_of = dict(zip(MN[0], MN[1]))
P(f"uniform sample, {len(H):,} homes")
P(f"official map: homes inside no district {dn.count('(none)')}; inside two {mn}")
if D is not None: P(f"homes whose official district is the district drawn for them: {sum(dn[i] == D[h['id']] for i, h in enumerate(H)):,}")
P("homes by region: " + "; ".join(f"{r} {rn.count(r):,}" for r in ["Center", "East", "North", "South", "West"]))
assert "(none)" not in rn and mn == 0   # every home inside exactly one district
F_OUT = outp("regions", "home_regions_s1.csv")
with open(F_OUT, "w", encoding="utf-8", newline="") as f:
    w = csv.writer(f, lineterminator="\n"); w.writerow(["id", "region"]); w.writerows([h["id"], rn[i]] for i, h in enumerate(H))
P(f"wrote {os.path.basename(F_OUT)}: {len(H):,} homes, MD5 {md5(F_OUT)[:8]}")
