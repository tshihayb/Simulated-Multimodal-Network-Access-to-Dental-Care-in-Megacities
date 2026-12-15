# 02_fill_waits.py: the waits the hour-of-the-week step reads (Code/hour_of_week/01_hour_of_week.R, Supplementary Appendix Figure 23).
#   It is 01_waits_by_line_and_hour.py's file with one change: each standard-bus hour that has no usable timetable reading takes the
#   route's usual wait, its week wait in Data/waits_by_line.csv, because those readings were cut short or missed the route, not because no
#   bus ran (each checked in Google Maps' answers):
#     26 hours: the answer for that hour listed only one bus of the route (its five or six options were taken by other routes, or the
#        answer the hour was filled from ended inside the hour), so no gap between departures could be read;
#     60 hours: the answer for that hour did not list the route from the trip's own stop ('not seen'). 42 are route 912's, from 6 pm on
#        Sunday to Thursday, from noon on Friday and from 5 pm on Saturday: Google Maps lists 912 every 30 minutes then, boarded at a stop
#        a 5-minute walk away (Manfouha 402 instead of Manfouha 303), so the route runs but not through the stop read. The other 18: the
#        route is listed in the hours around them, and the answer offered other options instead, or, for route 952, whose trip is 300 m
#        long, only the walk.
#   Kept without service: route 937 after 5:35 pm on Sunday to Thursday (read as closed Sunday to Wednesday; Thursday not listed) and all
#   day on Friday and Saturday (not listed at any hour; the route most likely does not run then), and the metro's early Friday hours.
#   Route 984 has no timetable: as in 01, each hour's value is the mean over the bus routes with their own timetable and a bus in that
#   hour, which now includes the filled hours. Every other row is 01's. A last column, hour_wait, says where each row's wait comes from.
# NOT RUNNABLE FROM THIS REPOSITORY: it reads the output of 01_waits_by_line_and_hour.py and the bus timetable rows (Google's content,
#   not shared). Its output is shared as Data/waits_by_line_and_hour.csv: the columns mode, key, source, day, hour_start_24h, service,
#   wait_min, crowd_min, wait_crowd_min and hour_wait (01's gap_min, busyness_pct and missed are left out: the busyness is Google's).
# It needs: the bus timetable rows, bus_gaps_long.csv (see 01), in the folder given as the first argument; 01's output; Data/waits_by_line.csv.
# CHECKS (the script stops unless each holds): the counts above (26 + 60 filled; 937 59 (20 + 39) and metro 24 kept, rapid bus none);
#   each filled route's week wait equals the mean over all its timetable rows (01's own check); route 984's recomputed value equals 01's at
#   every hour with no filled route; every row that is not filled and not route 984 is 01's unchanged.
# Writes outputs/hour_of_week/waits_by_line_and_hour.csv (the same as Data/waits_by_line_and_hour.csv).
# Usage, from the repository's top folder: python Code/hour_of_week/not_runnable/02_fill_waits.py <timetables folder>
import csv, os, sys

sys.path.insert(0, "Code")
from paths import dat, md5_8 as md5, need, outp  # noqa: E402

F02 = need(outp("hour_of_week", "waits_by_line_and_hour_timetables.csv"))
F_BUS = os.path.join(sys.argv[1], "bus_gaps_long.csv")
F_MAIN = need(dat("waits_by_line.csv"), "7c102b09")
OUT = outp("hour_of_week", "waits_by_line_and_hour.csv")
DAYS = ["Sunday", "Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday"]
SHORT = {d[:3]: d for d in DAYS}
HOURS = range(6, 23)


def rows(p):
    with open(p, encoding="utf-8", newline="") as f:
        return list(csv.DictReader(f))


print(f"waits by line and hour (timetables) {md5(F02)}, bus timetables {md5(F_BUS)}, main waits {md5(F_MAIN)}")
H02 = rows(F02)
COLS = list(H02[0].keys())
assert COLS == ["mode", "key", "source", "day", "hour_start_24h", "service", "wait_min", "gap_min", "busyness_pct", "missed", "crowd_min", "wait_crowd_min"], COLS
assert len(H02) == 118 * 119
MAIN = {r["key"]: r for r in rows(F_MAIN)}
assert len(MAIN) == 118

# the bus timetable rows: 01's own filter and formula, and the reason a row gives no wait
cell, allrows, why = {}, {}, {}
for r in rows(F_BUS):
    key = r["line"] if r["direction"] in ("-", "") else r["line"] + "_" + r["direction"]
    d, h = SHORT[r["day"][:3]], int(r["hour"].split(":")[0])
    try:
        fw = float(r["first_wait"])
    except ValueError:
        fw = None
    g = [float(x) for x in r["gaps"].split(" ") if x != ""]
    if r["seen"] == "not seen":
        reason = "not listed"
    elif fw is None:
        reason = "no first wait"
    elif not fw < 60:
        reason = "closed"
    elif not g:
        reason = "one bus"
    else:
        wh = sum(x * x for x in g) / (2 * sum(g))
        cell.setdefault((key, d, h), []).append((wh, sum(g) / len(g)))
        allrows.setdefault(key, []).append(wh)
        continue
    why.setdefault((key, d, h), []).append(reason)

# the rows to fill, and the ones kept without service
fill, kept = {}, {}
for r in H02:
    if r["service"] != "no":
        continue
    k = (r["key"], r["day"], int(r["hour_start_24h"]))
    if r["mode"] == "bus" and r["key"] != "937":
        assert r["source"] == "own timetable" and k not in cell and k in why, k
        rs = why[k]
        assert set(rs) <= {"one bus", "not listed"}, (k, rs)
        fill[k] = "one bus" if "one bus" in rs else "not listed"
    else:
        kept[k] = r["mode"] if r["mode"] != "bus" else ("937 " + ("closed" if why.get(k) and set(why[k]) == {"closed"} else "not listed" if why.get(k) and set(why[k]) == {"not listed"} else "?"))
cf = {v: sum(1 for x in fill.values() if x == v) for v in ("one bus", "not listed")}
ck = {v: sum(1 for x in kept.values() if x == v) for v in ("metro", "brt", "937 closed", "937 not listed", "?")}
print(f"filled with the route's week wait: {len(fill)} bus hours (one bus listed {cf['one bus']}, route not listed from the trip's stop {cf['not listed']})")
print(f"kept without service: {len(kept)} (route 937: read as closed {ck['937 closed']}, not listed {ck['937 not listed']}; metro {ck['metro']}; rapid bus {ck['brt']})")
assert (cf["one bus"], cf["not listed"]) == (26, 60) and (ck["937 closed"], ck["937 not listed"], ck["metro"], ck["brt"], ck["?"]) == (20, 39, 24, 0, 0) and len(kept) == 83

# the week wait: 01's own check, for the filled routes
for key in sorted({k[0] for k in fill}):
    a = allrows[key]
    assert abs(round(sum(a) / len(a), 3) - float(MAIN[key]["wait_week"])) < 1e-9, key
    assert MAIN[key]["mode"] == "bus" and MAIN[key]["source"] == "own timetable"
WEEK = {key: sum(allrows[key]) / len(allrows[key]) for key in {k[0] for k in fill}}


def bus_hour(key, d, h):   # (wait, gap) of an own-timetable bus route in an hour, after the fill; None if it has no bus then
    if (key, d, h) in cell:
        v = cell[(key, d, h)]
        return sum(x[0] for x in v) / len(v), sum(x[1] for x in v) / len(v)
    if (key, d, h) in fill:
        return WEEK[key], float(MAIN[key]["gap_week"])
    return None


BUSKEYS = sorted(k for k, r in MAIN.items() if r["mode"] == "bus" and r["source"] == "own timetable")
assert len(BUSKEYS) == 105

# write: 01's rows, the filled ones and route 984 recomputed
out, n984_same, n984_moved, d984 = [], 0, 0, 0.0
for r in H02:
    k = (r["key"], r["day"], int(r["hour_start_24h"]))
    row = [r[c] for c in COLS]
    if k in fill:
        w, gp = WEEK[k[0]], float(MAIN[k[0]]["gap_week"])
        row = [r["mode"], r["key"], r["source"], r["day"], r["hour_start_24h"], "yes", f"{w:.3f}", f"{gp:.3f}", "", f"{0.0:.4f}", f"{0.0:.3f}", f"{w:.3f}"]
        out.append(row + ["week wait (one departure listed in the hour)" if fill[k] == "one bus" else "week wait (route not listed at the stop)"])
        continue
    if r["source"] != "own timetable":   # route 984: the mean over the bus routes with a bus in that hour, as 01
        assert r["key"] == "984" and r["service"] == "yes"
        vs = [x for x in (bus_hour(b, k[1], k[2]) for b in BUSKEYS) if x is not None]
        w, gp = sum(x[0] for x in vs) / len(vs), sum(x[1] for x in vs) / len(vs)
        new = [r["mode"], r["key"], r["source"], r["day"], r["hour_start_24h"], "yes", f"{w:.3f}", f"{gp:.3f}", "", f"{0.0:.4f}", f"{0.0:.3f}", f"{w:.3f}"]
        if any(f[1] == k[1] and f[2] == k[2] for f in fill):
            n984_moved += 1
            d984 = max(d984, abs(w - float(r["wait_min"])))
        else:
            assert new == row, ("route 984 does not reproduce 01", k, new, row)
            n984_same += 1
        out.append(new + ["mean of the bus routes"])
        continue
    out.append(row + ["timetable" if r["service"] == "yes" else "no departure"])
assert len(out) == len(H02)
print(f"route 984 (no timetable): equal to 01 at the {n984_same} hours with no filled route; at the {n984_moved} hours with one, its wait moves by at most {d984:.3f} min")
KEEP = ["mode", "key", "source", "day", "hour_start_24h", "service", "wait_min", "crowd_min", "wait_crowd_min"]   # without gap_min, busyness_pct and missed
ix = [COLS.index(c) for c in KEEP]
with open(OUT, "w", encoding="utf-8", newline="") as f:
    wr = csv.writer(f, lineterminator="\n")
    wr.writerow(KEEP + ["hour_wait"])
    wr.writerows([[x[i] for i in ix] + [x[-1]] for x in out])

# what was filled, route by route
byk = {}
for (key, d, h), v in sorted(fill.items(), key=lambda kv: (kv[0][0], DAYS.index(kv[0][1]), kv[0][2])):
    byk.setdefault(key, []).append(f"{d[:3]} {h}:00 ({'one bus' if v == 'one bus' else 'not listed'})")
for key, L in byk.items():
    print(f"  {key}: week wait {WEEK[key]:.3f} min: {len(L)} hours: " + ", ".join(L))
print(f"written {os.path.basename(OUT)}: {len(out)} rows; with service {sum(1 for x in out if x[5] == 'yes')}, without {sum(1 for x in out if x[5] == 'no')}; MD5 {md5(OUT)}")
