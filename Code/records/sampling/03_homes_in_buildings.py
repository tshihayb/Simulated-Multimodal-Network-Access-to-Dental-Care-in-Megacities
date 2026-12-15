# Each home of the uniform sample placed in a homes' building of the district drawn for it (02_draw_districts.R), at the building's centre.
#
# What it does, with numpy's generator seeded 1234:
#   1. Each home keeps the district the draw gave it (districts in proportion to land area, among the populated districts).
#   2. Inside that district the home goes into a homes' building, chosen in proportion to its footprint area. The home sits at the
#      outline's centroid, or at an interior point (shapely's point_on_surface) where the centroid falls outside the outline (L- and
#      U-shaped buildings). The random spot inside the outline is still drawn first, so the draws, and the building each home picks, are
#      those of the program that first placed homes at random spots.
#   A building belongs to the district holding the point where its home sits, so every home lies in its own district; the districts are
#   taken in name order, whatever the map file's row order. The program stops if a home's centre lies outside its building's district.
# Homes' buildings: Microsoft Global ML Building Footprints, outlines whose inner point lies in the model's box, 30 to 5,000 m2, not on land
#   OpenStreetMap maps as airport, water, cemetery, construction, industry, commerce, parks and sport, or schools and hospitals (military
#   land, farmland and open ground are kept: houses stand there too), and not holding an OpenStreetMap building marked as a non-home.
# Homes whose building showed no building in a later blind check of satellite imagery were drawn again by the same rule (see README.md);
#   the deposited homes (data_record/points/homes_uniform_s1.csv) are those after that check.
#
# Inputs (arguments): --districts  the official district map (GeoJSON, lon/lat; names and regions); not redistributed: by default
#                                  Data/official_district_map.geojson, or the file named by the environment variable CDOE_DISTRICT_MAP
#                     --areas      OpenStreetMap mapped areas (GeoJSON, from the deposited OpenStreetMap extract)
#                     --osm-buildings  OpenStreetMap building inner points with their building tag (CSV: building, lon, lat; from the extract)
#                     --tiles      the folder of Microsoft Global ML Building Footprints tiles (*.csv.gz, one GeoJSON feature per line)
#                     --box        the model's box (CSV xmin,ymin,xmax,ymax in lon/lat)
#                     --drawn-uniform  the district drawn for each home (id,district; default: output folder, sampling/drawn_uniform_official.csv)
#                     --out        output folder (default: output folder, sampling/): homes_uniform_buildings.csv (id,x,y, EPSG:32638), run_log.txt
# Run from the repository's top folder:  python Code/records/sampling/03_homes_in_buildings.py --areas ... --osm-buildings ... --tiles ... --box ...
#   (about 10 minutes)
import argparse, csv, glob, gzip, json, math, os, re, sys, time, pathlib, hashlib
import numpy as np, shapely
from shapely.geometry import shape
from shapely.strtree import STRtree
sys.path.insert(0, "Code"); from paths import dat, outp
ap = argparse.ArgumentParser()
for a in ("areas", "osm-buildings", "tiles", "box"): ap.add_argument("--" + a, required=True)
ap.add_argument("--districts", default=os.environ.get("CDOE_DISTRICT_MAP", dat("official_district_map.geojson")))
ap.add_argument("--drawn-uniform", default=outp("sampling", "drawn_uniform_official.csv"))
ap.add_argument("--out", default=os.path.dirname(outp("sampling", "run_log.txt")))
A = ap.parse_args(); OUT = pathlib.Path(A.out); OUT.mkdir(parents=True, exist_ok=True)
LOG = open(OUT / "run_log.txt", "w", encoding="utf-8"); T0 = time.time()
def P(*a):
    s = " ".join(str(x) for x in a); print(s, flush=True); LOG.write(s + "\n"); LOG.flush()
P("homes_in_buildings run at", time.strftime("%Y-%m-%d %H:%M:%S"), "; the home at its building's centre; a building's district from the home's point")

# ---- UTM zone 38N (EPSG:32638), Kruger series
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
def to_utm(g): return shapely.transform(g, lambda c: np.column_stack(fwd(c[:, 0], c[:, 1])))
def md5(p): return hashlib.md5(open(p, "rb").read()).hexdigest()

# ---- districts and the drawn homes
DJ = json.load(open(A.districts, encoding="utf-8"))
DJ["features"] = sorted(DJ["features"], key=lambda f: f["properties"]["district"])   # the districts in name order: the draws
#   follow the districts' order, so taking them in name order makes the homes independent of the map file's row order
DN = [f["properties"]["district"] for f in DJ["features"]]
DG = [to_utm(shape(f["geometry"])) for f in DJ["features"]]; DG = [g if g.is_valid else g.buffer(0) for g in DG]
for g in DG: shapely.prepare(g)
TD = STRtree(DG); P(f"districts: {len(DG)} (MD5 {md5(A.districts)})")
H = {}
BYN = {n: i for i, n in enumerate(DN)}
for s, path in (("uniform", A.drawn_uniform),):
    rows = sorted(csv.DictReader(open(path, encoding="utf-8")), key=lambda r: int(re.sub(r"\D", "", r["id"])))
    bad = [r["id"] for r in rows if r["district"] not in BYN]
    if bad: sys.exit(f"STOP: {len(bad)} drawn districts are not on the map")
    H[s] = dict(ids=[r["id"] for r in rows], d=np.array([BYN[r["district"]] for r in rows]))
    P(f"{s} homes: {len(rows):,}, each in the district drawn for it on this map (MD5 {md5(path)})")

# ---- OpenStreetMap land use (the kinds of the land-use check) and non-home buildings
def kind(p):
    g = p.get; ot = p.get("other_tags") or ""
    if g("military") or g("landuse") == "military": return "military"
    if g("aeroway"): return "aerodrome and airfield"
    if g("natural") in ("water", "wetland") or '"water"=>' in ot or '"waterway"=>"riverbank"' in ot or g("landuse") in ("basin", "reservoir"): return "water"
    if g("landuse") == "cemetery" or g("amenity") == "grave_yard": return "cemetery"
    if g("landuse") == "construction": return "construction site"
    if g("landuse") in ("industrial", "quarry", "landfill", "railway", "depot", "port", "garages") or g("amenity") == "bus_station": return "industry, quarries, depots"
    if g("landuse") in ("commercial", "retail"): return "commerce and retail"
    if g("leisure") in ("park", "garden", "golf_course", "pitch", "stadium", "sports_centre", "playground", "track", "recreation_ground", "nature_reserve") or g("landuse") in ("recreation_ground", "village_green"): return "parks and sport"
    if g("amenity") in ("school", "university", "college", "hospital", "clinic", "place_of_worship", "parking", "prison", "kindergarten") or g("landuse") in ("education", "religious", "institutional"): return "institutions and car parks"
    if g("natural") in ("sand", "bare_rock", "scrub", "grassland", "heath", "scree", "desert", "shingle", "rock", "valley", "cliff") or g("landuse") in ("greenfield", "brownfield"): return "sand, bare and open ground"
    if g("landuse") in ("farmland", "farmyard", "orchard", "meadow", "greenhouse_horticulture", "grass", "forest", "agricultural", "plant_nursery", "allotments", "vineyard", "animal_keeping"): return "farmland, orchards, grass"
    if g("landuse") == "residential": return "residential"
    if g("landuse"): return "other land use"
    return "other mapped area"
EXCL_LAND = {"aerodrome and airfield", "water", "cemetery", "construction site", "industry, quarries, depots", "commerce and retail", "parks and sport", "institutions and car parks"}
AG = []; AK = []
for f in json.load(open(A.areas, encoding="utf-8"))["features"]:
    p = f["properties"]
    if p.get("boundary") or p.get("place") or p.get("admin_level") or not f.get("geometry"): continue
    g = to_utm(shape(f["geometry"])); g = g if g.is_valid else g.buffer(0)
    if g.is_empty: continue
    AG.append(g); AK.append(kind(p))
AG = np.array(AG, dtype=object); AK = np.array(AK); TA = STRtree(AG)
P(f"OpenStreetMap areas: {len(AG):,} (MD5 {md5(A.areas)})")
KEEP_B = {"house", "residential", "apartments", "detached", "semidetached_house", "terrace", "villa", "dormitory", "bungalow", "cabin", "farm", "hut", "static_caravan", "tent", "yes"}
BR = list(csv.DictReader(open(A.osm_buildings, encoding="utf-8")))
btag = np.array([r["building"] for r in BR]); bx, by = fwd([float(r["lon"]) for r in BR], [float(r["lat"]) for r in BR])
non = ~np.isin(btag, list(KEEP_B)); OP = shapely.points(bx[non], by[non])
P(f"OpenStreetMap buildings: {len(BR):,}, marked as non-homes {int(non.sum()):,} (MD5 {md5(A.osm_buildings)})")

# ---- Microsoft outlines
box = [float(v) for v in open(A.box).read().splitlines()[1].split(",")]
parts = []
for f in sorted(glob.glob(str(pathlib.Path(A.tiles) / "*.csv.gz"))):
    lines = [ln for ln in gzip.open(f, "rt", encoding="utf-8").read().splitlines() if ln.strip()]
    gs = shapely.from_geojson(lines, on_invalid="ignore")
    c = shapely.get_coordinates(shapely.point_on_surface(gs))
    m = (c[:, 0] > box[0]) & (c[:, 0] < box[2]) & (c[:, 1] > box[1]) & (c[:, 1] < box[3])
    parts.append(gs[m]); P(f"   {pathlib.Path(f).name}: {len(gs):,} outlines, {int(m.sum()):,} in the box (MD5 {md5(f)})")
MS = to_utm(np.concatenate(parts)); AR = shapely.area(MS); CEN = shapely.point_on_surface(MS)
size_ok = (AR >= 30) & (AR <= 5000)
pi, ai = TA.query(CEN, predicate="within"); bad_land = np.zeros(len(MS), bool); bad_land[pi[np.isin(AK[ai], list(EXCL_LAND))]] = True
oi, mi = STRtree(MS).query(OP, predicate="within"); bad_tag = np.zeros(len(MS), bool); bad_tag[mi] = True
HI = np.where(size_ok & ~bad_land & ~bad_tag)[0]
P(f"Microsoft outlines in the box: {len(MS):,}; under 30 m2 {int((AR < 30).sum()):,}; over 5,000 m2 {int((AR > 5000).sum()):,}; on non-home land {int(bad_land.sum()):,}; "
  f"holding an OSM non-home building {int(bad_tag.sum()):,}; homes' buildings {len(HI):,}")
# the district holding the home's point (centroid, or the inner point where the centroid falls outside)
CC = shapely.centroid(MS[HI]); SPT = np.where(shapely.contains(MS[HI], CC), CC, CEN[HI])
dpi, ddi = TD.query(SPT, predicate="within")
bd = np.full(len(HI), -1); bd[dpi] = ddi
per = {}
for k, d in zip(HI, bd):
    if d >= 0: per.setdefault(d, []).append(k)
per = {d: np.array(v) for d, v in per.items()}
P(f"homes' buildings inside the {len(DG)} districts: {sum(len(v) for v in per.values()):,}")

# ---- the building's centre (centroid, or an interior point where the centroid falls outside the outline)
INNER = {}
LEAK = {}
def centre(g, tag, d=None):
    c = g.centroid
    if not g.contains(c): INNER[tag] = INNER.get(tag, 0) + 1; c = g.point_on_surface()
    if d is not None and not DG[d].contains(c): LEAK[tag] = LEAK.get(tag, 0) + 1
    return c.x, c.y

# ---- the draw
for s in ("uniform",):
    rng = np.random.default_rng(1234); dd = H[s]["d"]; X = np.empty(len(dd)); Y = np.empty(len(dd)); cache = {}
    for i, d in enumerate(dd):
        ks = per.get(d)
        if ks is None or len(ks) == 0: sys.exit(f"STOP: district {DN[d]} has no homes' building (home {H[s]['ids'][i]})")
        if d not in cache: cache[d] = np.cumsum(AR[ks])
        k = ks[int(np.searchsorted(cache[d], rng.uniform(0, cache[d][-1])))]
        g = MS[k]; minx, miny, maxx, maxy = g.bounds; ok = False
        for _ in range(500):
            px = rng.uniform(minx, maxx); py = rng.uniform(miny, maxy)
            if shapely.contains_xy(g, px, py): X[i], Y[i] = px, py; ok = True; break
        if not ok: c = g.representative_point(); X[i], Y[i] = c.x, c.y; P(f"   {s} {H[s]['ids'][i]}: no random spot inside in 500 tries; the outline's inner point used")
        X[i], Y[i] = centre(g, s, d)   # the random draws above are kept, so the building is the same
    p = OUT / f"homes_{s}_buildings.csv"
    with open(p, "w", newline="", encoding="utf-8") as fh:
        w = csv.writer(fh); w.writerow(["id", "x", "y"]); [w.writerow([h, repr(float(x)), repr(float(y))]) for h, x, y in zip(H[s]["ids"], X, Y)]
    P(f"{s}: {len(dd):,} homes written to {p.name} (MD5 {md5(p)}); centroid outside the outline, interior point used: {INNER.get(s, 0):,}")

P("check: homes outside their building's district: " + ", ".join(f"{t} {LEAK.get(t, 0)}" for t in ("uniform",)))
if sum(LEAK.values()): sys.exit("STOP: a home's centre lies outside its building's district (see the check above)")
P(f"done in {(time.time() - T0) / 60:.1f} min")
