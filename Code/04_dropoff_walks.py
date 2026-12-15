# 04_dropoff_walks.py: the walk from where a car drops a rider to the rapid-bus (BRT) platform, for every rapid-bus stop's car end.
#
# The rule of the model: the walk from the drop-off point to the platform counts for a rapid-bus stop in the road's middle (the median),
# reached on foot across the road or by a footbridge's stairs; for standard bus stops, metro entrances and rapid-bus stops on the kerb,
# cars stop right next to them, so that walk is not counted. The route search adds the walks measured here.
# The car ends are those of networks/car/brt_car_ends.csv (the rows behind car_end_points.csv for the rapid-bus stops):
#   median stations (one car end per side) and Dirab Road's footbridge stations: the car stops beside the point where the drawn walk
#     from that side leaves the pavement (networks/walk/brt_station_walks.json), or beside the stair's foot. The walk is measured from
#     the first drawn station point on that drawn walk after the drop point (the station's own kerb point, or the stair's foot), along
#     the walking network, to the platform point where the walking network joins the stop (as every other walk to a rapid-bus stop).
#     The step from the drop point to that station point (along the drawn walk) is reported apart: it lies on the car's side of the
#     road, not a walk. Check: the walk against the drawn walk's own stretch between the same two points.
#   kerb-side stops (at their join) and stops inside bus terminals: the car end is next to the stop or at the terminal's road; for
#     information only, the walk from the car end, joined to the nearest open walking line (and to any point joined to that same
#     line directly), to the platform point.
# Inputs (data record): networks/walk/ (the walking network: manifest.json, the arrays it lists, stop_joins.csv),
#   networks/car/brt_car_ends.csv, networks/walk/brt_station_walks.json, brt_station_points.json and brt_stations.json
# Output (output folder): dropoff_walks.csv (one row per car end)
# Run from the repository's top folder:  python Code/04_dropoff_walks.py   (under a minute)
import csv, heapq, json, math, os, statistics, sys, time
from collections import defaultdict
import numpy as np
sys.path.insert(0, "Code")
from paths import drec, need, outp, md5_8
sys.stdout.reconfigure(encoding="utf-8")
OUT = []
def P(*a):
    s = " ".join(str(x) for x in a); print(s, flush=True); OUT.append(s)
XO = drec("networks", "walk")
FEP = need(drec("networks", "car", "brt_car_ends.csv"), "88186e0e")
FSP = need(drec("networks", "walk", "brt_station_walks.json"), "beab4792"); FPT = need(drec("networks", "walk", "brt_station_points.json"), "f6f06543")
FST = need(drec("networks", "walk", "brt_stations.json"), "53608e85")
K0, L0 = 46.7, 24.7; KX = 111320 * math.cos(math.radians(24.7)); KY = 110540.0   # the walking network's local metres (x east, y north)
def xy(la, lo): return ((lo - K0) * KX, (la - L0) * KY)
t0 = time.time()
MAN = json.load(open(need(os.path.join(XO, "manifest.json"), "4e7232e8"), encoding="utf-8"))
def rb(name, dt):
    m = MAN[name]; p = os.path.join(XO, name); a = np.fromfile(p, dtype=dt); assert len(a) == m["n"] and md5_8(p) == m["md5"][:8], name; return a
X = rb("node_x.f64", "<f8"); Y = rb("node_y.f64", "<f8"); AU = rb("adj_u.i32", "<i4"); AV = rb("adj_v.i32", "<i4"); AW = rb("adj_w.f64", "<f8"); AP = rb("adj_phase.u8", "u1")
SA = rb("seg_a.i32", "<i4"); SB = rb("seg_b.i32", "<i4"); SW = rb("seg_w.f64", "<f8"); NSO = MAN["n_seg_open"]
P(f"04_dropoff_walks.py run {time.strftime('%d %b %Y %H:%M')}; walking network manifest {md5_8(os.path.join(XO, 'manifest.json'))}; car ends {md5_8(FEP)}; "
  f"drawn walks {md5_8(FSP)}; station points {md5_8(FPT)}")
# the open network, forwards (u to v), as arrays
op = AP == 1; u, v, w = AU[op], AV[op], AW[op]
order = np.argsort(u, kind="stable"); FU = u[order]; FV = v[order]; FW = w[order]
start = np.searchsorted(FU, np.arange(len(X) + 1)); P(f"open arcs {int(op.sum()):,} of {len(AU):,}; points {len(X):,}")
def walk(seeds, targets, lim=3000.0):   # least walk from any seed (node: metres already walked) to any target node, along the open arcs
    D = {}; hq = []; pred = {}
    for n_, d0 in seeds.items():
        if d0 < D.get(n_, math.inf): D[n_] = d0; pred[n_] = None; heapq.heappush(hq, (d0, n_))
    while hq:
        d, x = heapq.heappop(hq)
        if d > D.get(x, math.inf): continue
        if x in targets:
            pts = []; z = x
            while z is not None: pts.append([round(Y[z] / KY + L0, 7), round(X[z] / KX + K0, 7)]); z = pred[z]
            walk.last = pts[::-1]; return d, x
        if d > lim: break
        for k in range(start[x], start[x + 1]):
            y = int(FV[k]); nd = d + float(FW[k])
            if nd < D.get(y, math.inf): D[y] = nd; pred[y] = x; heapq.heappush(hq, (nd, y))
    walk.last = []; return math.inf, None
# the platforms: the walking network's own stop joins (a rapid-bus stop joins at its platform point, 0 m); its points count from 1 (for R)
PLAT = defaultdict(list)
for r in csv.DictReader(open(need(os.path.join(XO, "stop_joins.csv"), MAN["stop_joins.csv"]["md5"]), encoding="utf-8")):
    if r["kind"] == "BRT": PLAT[r["code"]].append(int(r["node"]) - 1)
BRTPT = {(r[0], r[1]): {"at": (r[2], r[3]), "kind": r[4], "side": r[5]} for r in json.load(open(FPT, encoding="utf-8"))}   # each station's drawn points, in their order
STN = json.load(open(FST, encoding="utf-8"))
off = []
for c, nodes in PLAT.items():
    sid = next(s_ for s_, v_ in STN.items() if c in v_["codes"]); pts = [xy(*v_["at"]) for (sd, nm), v_ in BRTPT.items() if sd == sid and v_["kind"] == "platform" and v_["side"] == c]
    for n_ in nodes: off.append(min(math.hypot(X[n_] - a, Y[n_] - b) for a, b in pts))
assert max(off) < 0.2, max(off)
P(f"rapid-bus stops with a platform point in the walking network: {len(PLAT)} ({sum(len(v) for v in PLAT.values())} points); each is its stop's own drawn platform point (largest gap {max(off):.2f} m, rounding)")
# every drawn station point's point in the walking network (it keeps the drawing's points; matched by place, within 0.2 m)
B0 = min(min(v) for v in PLAT.values()) - 200; IDX = np.arange(B0, len(X))
SPT = {}
for (sd, nm), v_ in BRTPT.items():
    a, b = xy(*v_["at"]); d2 = (X[IDX] - a) ** 2 + (Y[IDX] - b) ** 2; j = int(np.argmin(d2))
    if d2[j] < 0.04: SPT[(sd, nm)] = (int(IDX[j]), v_["kind"], a, b)
P(f"drawn station points found in the walking network: {len(SPT)} of {len(BRTPT)} (by place, within 0.2 m)")
miss = [k for k in BRTPT if k not in SPT]
if miss: P("   not found:", miss[:20])
# the drawn walks, by stop and side
SP = json.load(open(FSP, encoding="utf-8"))["stations"]; DRAWN = {}
for sid, s_ in SP.items():
    for st in s_["stops"]:
        for side, w_ in (st.get("sides") or {}).items():
            if w_: DRAWN[(st["code"], side)] = (sid, w_)
# the open joinable lines, in a 50 m grid (for the car ends of kerb-side and terminal stops)
G = defaultdict(list); CELL = 50.0
for k in range(NSO):
    a, b = int(SA[k]), int(SB[k]); x1, y1, x2, y2 = X[a], Y[a], X[b], Y[b]
    for cx in range(int(math.floor(min(x1, x2) / CELL)), int(math.floor(max(x1, x2) / CELL)) + 1):
        for cy in range(int(math.floor(min(y1, y2) / CELL)), int(math.floor(max(y1, y2) / CELL)) + 1): G[(cx, cy)].append(k)
NB = defaultdict(dict)   # out-arcs by node, for the points joined to a line by its two ends
for a_, b_, w_ in zip(AU[op].tolist(), AV[op].tolist(), AW[op].tolist()):
    if b_ not in NB[a_] or w_ < NB[a_][b_]: NB[a_][b_] = w_
def seeds_from(px, py, r=30.0):   # as a home joins: the nearest open line; its two ends, and any point joined to that same line, reached along it
    cx, cy = int(math.floor(px / CELL)), int(math.floor(py / CELL)); best = None
    for i in range(cx - 1, cx + 2):
        for j in range(cy - 1, cy + 2):
            for k in G.get((i, j), ()):
                a, b = int(SA[k]), int(SB[k]); x1, y1, x2, y2 = X[a], Y[a], X[b], Y[b]
                dx, dy = x2 - x1, y2 - y1; L2 = dx * dx + dy * dy; t = 0.0 if L2 == 0 else max(0.0, min(1.0, ((px - x1) * dx + (py - y1) * dy) / L2))
                d = math.hypot(px - x1 - t * dx, py - y1 - t * dy)
                if d <= r and (best is None or d < best[0]): best = (d, k, t)
    if best is None: return None, None
    d, k, t = best; a, b, sw = int(SA[k]), int(SB[k]), float(SW[k]); S = {a: t * sw, b: (1 - t) * sw}
    for z in set(NB[a]) & set(NB[b]):
        wa, wb = NB[z].get(a), NB[z].get(b)
        if wa is None or wb is None: continue
        dz = (wa + wb - sw) / 2
        if dz < -0.01 or wa - dz > sw + 0.01: continue
        tz = (wa - dz) / sw; S[z] = min(S.get(z, math.inf), abs(t - tz) * sw + max(dz, 0.0))
    return d, S
def along(path):   # cumulative metres along a drawn path
    c = [0.0]
    for (a1, b1), (a2, b2) in zip(path[:-1], path[1:]):
        p1, p2 = xy(a1, b1), xy(a2, b2); c.append(c[-1] + math.hypot(p2[0] - p1[0], p2[1] - p1[1]))
    return c
ROWS = []; flag = []
for r in csv.DictReader(open(FEP, encoding="utf-8")):
    if r["kind"] != "brt": continue
    code = r["code"]; sid = r["sid"]; end = json.loads(r["end"]); drop = json.loads(r["drop"]) if r.get("drop") else None; cat, side = r["cat"], r["side"]
    row = dict(code=code, stop=r["stop"], station=r["station"], layout=r["layout"], side=side, car_end_lat=end[0], car_end_lon=end[1])
    if cat == "brt_median" or (cat == "brt_kerb" and drop):
        grp = ("median: from the station's kerb point" if cat == "brt_median" else "footbridge stairs: from the stair's foot" if side.startswith("foot of the footbridge")
               else "kerb, no stairs on this side: from the station's kerb point")
        bes = json.loads(r["beside"])   # each car end keeps its drawn walk by the walk's start ('beside'); the median ends also by their side name
        cands = [s_ for (c_, s_), (sid_, w_) in DRAWN.items() if c_ == code and math.hypot(*(np.subtract(xy(*w_["start"]), xy(*bes)))) < 0.5]
        sd = cands[0] if len(cands) == 1 else None
        if cat == "brt_median" and sd != side: sd = None
        if sd is None:
            flag.append(f"{code} {r['stop']} ({side}): its drawn walk not found by its start ({len(cands)} found)"); continue
        sid_, w_ = DRAWN[(code, sd)]; path = w_["path"]; cum = along(path)
        px, py = xy(*drop); best = None   # the drop point's own place along the drawn walk (it lies on the walk): its nearest point on the walk's lines
        for i in range(len(path) - 1):
            (x1, y1), (x2, y2) = xy(*path[i]), xy(*path[i + 1]); dx, dy = x2 - x1, y2 - y1; L2 = dx * dx + dy * dy
            t = 0.0 if L2 == 0 else max(0.0, min(1.0, ((px - x1) * dx + (py - y1) * dy) / L2)); d = math.hypot(px - x1 - t * dx, py - y1 - t * dy)
            if best is None or d < best[0] - 1e-6: best = (d, cum[i] + t * (cum[i + 1] - cum[i]))
        g0, at0 = best
        if g0 > 1.0: flag.append(f"{code} {r['stop']} ({side}): the drop point is {g0:.1f} m from its drawn walk")
        on = []   # the drawn station points on this drawn walk, in order
        for i, q in enumerate(path):
            qx, qy = xy(*q)
            for (s2, nm), (nd, kind, a, b) in SPT.items():
                if s2 == sid and math.hypot(qx - a, qy - b) < 0.5: on.append((i, nm, nd, kind))
        nxt = [z for z in on if cum[z[0]] >= at0 - 0.5]   # the first drawn station point at or after the drop point, along the walk
        if not nxt: flag.append(f"{code} {r['stop']} ({side}): no drawn station point on the drawn walk after the drop point"); continue
        i1, nm1, nd1, kind1 = nxt[0]; ent = [z for z in on if z[3] == "platform" and z[2] in PLAT[code]]
        wm, hit = walk({nd1: 0.0}, set(PLAT[code]))
        drawn_to_entry = round(cum[ent[-1][0]] - cum[i1], 1) if ent and ent[-1][0] >= i1 else ""
        row.update(group=grp, drawn_side=sd, start_point=f"{sid}:{nm1} ({kind1})", step_from_drop_m=round(max(cum[i1] - at0, 0.0) + g0, 1), walk_m=round(wm, 1) if wm < math.inf else "",
                   drawn_same_stretch_m=drawn_to_entry, drawn_along_platform_m=round(cum[-1] - cum[ent[-1][0]], 1) if ent else "", drawn_whole_m=w_["m"])
        if wm == math.inf: flag.append(f"{code} {r['stop']} ({side}): no walk from {nm1} to its platform")
    else:
        grp = "kerb-side: from the car end (not counted)" if cat == "brt_kerb" else "inside a bus terminal: from the car end"
        px, py = xy(*end); d0, S = seeds_from(px, py)
        if S is None: flag.append(f"{code} {r['stop']}: no open walking line within 30 m of the car end"); continue
        wm, hit = walk(S, set(PLAT[code]))
        row.update(group=grp, drawn_side="", start_point="car end", step_from_drop_m=round(d0, 1), walk_m=round(wm, 1) if wm < math.inf else "", drawn_same_stretch_m="", drawn_along_platform_m="", drawn_whole_m="")
        if wm == math.inf: flag.append(f"{code} {r['stop']}: no walk from the car end to its platform")
    ROWS.append(row)
P(f"car ends measured: {len(ROWS)}")
by = defaultdict(list)
for x in ROWS: by[x["group"]].append(x)
for g_ in sorted(by):
    L = by[g_]; ws = [x["walk_m"] for x in L if x["walk_m"] != ""]
    P(f"  {g_}: {len(L)} ends, {len({x['code'] for x in L})} stops; walk median {statistics.median(ws):.1f} m, from {min(ws):.1f} to {max(ws):.1f} m")
    dd = [x["walk_m"] - x["drawn_same_stretch_m"] for x in L if x["walk_m"] != "" and x["drawn_same_stretch_m"] != ""]
    if dd: P(f"     against the drawn walk between the same two points: within 1 m {sum(abs(z) <= 1 for z in dd)} of {len(dd)}; largest difference {max(dd, key=abs):+.1f} m")
    st = [x["step_from_drop_m"] for x in L]
    P(f"     the step from the drop point (or car end) to the start point: median {statistics.median(st):.1f} m, most {max(st):.1f} m")
    pl = [x["drawn_along_platform_m"] for x in L if x["drawn_along_platform_m"] != ""]
    if pl: P(f"     (the drawn walks went on along the platform to the stop's listed point: median {statistics.median(pl):.1f} m more)")
P(f"flags: {len(flag)}"); [P("   " + f) for f in flag]
F_OUT = outp("dropoff_walks.csv")
with open(F_OUT, "w", newline="", encoding="utf-8") as f:
    wr = csv.DictWriter(f, fieldnames=list(ROWS[0].keys())); wr.writeheader(); wr.writerows(ROWS)
P(f"written dropoff_walks.csv (MD5 {md5_8(F_OUT)}); {time.time() - t0:.0f} s")
