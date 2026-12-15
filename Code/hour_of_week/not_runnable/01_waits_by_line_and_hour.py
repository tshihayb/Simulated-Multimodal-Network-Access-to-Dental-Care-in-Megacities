# 01_waits_by_line_and_hour.py: each line's wait in each of the week's 119 hours (6 am to 10:59 pm, 7 days), for every key of
#   Data/waits_by_line.csv (the metro by line, both directions together; the rapid bus and the bus by route direction): the first step of
#   the waits of Supplementary Appendix Figure 23.
# NOT RUNNABLE FROM THIS REPOSITORY: it reads Google's content, which is not shared: (1) the departure times of every line by day and hour,
#   read from Google Maps' transit timetables (the operator's schedule as Google Maps publishes it, one week); (2) the usual busyness of
#   the metro stations and of the rapid-bus stations by hour and weekday (Google Maps' Popular times, the mean over the stations). The
#   waits made from them (02_fill_waits.py) are shared as Data/waits_by_line_and_hour.csv, without the busyness; this script shows how.
# It needs: a folder (first argument) holding metro_brt_gaps_long.csv and bus_gaps_long.csv (one row per line, direction, day and hour:
#   mode, line, direction, day, hour (hh:mm), gaps (the minutes between that hour's departures, separated by spaces), first_wait (minutes
#   from the hour's start to its first departure), seen ('not seen' when the line was not listed)); the metro's and the rapid bus's
#   busyness by hour (second and third arguments: files with day, hour, after_midnight and mean_usual_busyness_pct); and
#   Data/waits_by_line.csv (its keys and a check).
#   wait_min       the key's wait in that hour: the mean over its rows then of sum(g^2) / (2 sum(g)) (the formula of the main waits)
#   gap_min        the key's mean gap between departures in that hour
#   missed         metro and rapid bus only, in step with busyness: 2 x max(0, b - 50) / (b_max - 50), b the mode's network-average
#                  busyness then, b_max the mode's busiest of the hours with service; standard buses 0
#   crowd_min      missed x gap_min;  wait_crowd_min = wait_min + crowd_min
# A key with no service in an hour has service = no and empty minutes (its routes are dropped in that hour). Route 984 has no timetable:
# as in the main file, each hour's value is the mean over the bus keys with their own timetable and service then.
# CHECK: each own-timetable key's week wait (the mean over all its rows) equals the main file's wait_week at its 3 decimals.
# Writes outputs/hour_of_week/waits_by_line_and_hour_timetables.csv (it holds the busyness: not shared).
# Usage, from the repository's top folder:
#   python Code/hour_of_week/not_runnable/01_waits_by_line_and_hour.py <timetables folder> <metro busyness file> <rapid-bus busyness file>
import csv, os, sys

sys.path.insert(0, "Code")
from paths import dat, md5_8 as md5, need, outp  # noqa: E402

TT = sys.argv[1]
F_MB = os.path.join(TT, "metro_brt_gaps_long.csv")
F_BUS = os.path.join(TT, "bus_gaps_long.csv")
F_PM = sys.argv[2]
F_PB = sys.argv[3]
F_MAIN = need(dat("waits_by_line.csv"), "7c102b09")
OUT = outp("hour_of_week", "waits_by_line_and_hour_timetables.csv")
DAYS = ["Sunday", "Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday"]
SHORT = {d[:3]: d for d in DAYS}
HOURS = range(6, 23)


def rows(p):
    with open(p, encoding="utf-8", newline="") as f:
        return list(csv.DictReader(f))


MAIN = rows(F_MAIN)
assert len(MAIN) == 118 and len({(r["mode"], r["key"]) for r in MAIN}) == 118

# the timetables, row by row (service filter and formula as the main file)
allrows = {}   # (mode, key) -> list of waits over all rows with service (for the week check)
cell = {}      # (mode, key, day, hour) -> list of (wait, mean gap)
for p in (F_MB, F_BUS):
    for r in rows(p):
        try:
            fw = float(r["first_wait"])
        except ValueError:
            continue
        if r["seen"] == "not seen" or not fw < 60:
            continue
        g = [float(x) for x in r["gaps"].split(" ") if x != ""]
        if not g:
            continue
        wh = sum(x * x for x in g) / (2 * sum(g))
        key = ("Line" + r["line"]) if r["mode"] == "metro" else (r["line"] if r["direction"] in ("-", "") else r["line"] + "_" + r["direction"])
        hr = int(r["hour"].split(":")[0])
        allrows.setdefault((r["mode"], key), []).append(wh)
        cell.setdefault((r["mode"], key, SHORT[r["day"][:3]], hr), []).append((wh, sum(g) / len(g)))

# check the week's wait against the main file
own = [r for r in MAIN if r["source"] == "own timetable"]
assert len(own) == 117
dmax = max(abs(round(sum(allrows[(r["mode"], r["key"])]) / len(allrows[(r["mode"], r["key"])]), 3) - float(r["wait_week"])) for r in own)
print(f"main waits file MD5 {md5(F_MAIN)}; timetables {md5(F_MB)}, {md5(F_BUS)}; busyness {md5(F_PM)}, {md5(F_PB)}")
print(f"CHECK: week wait against the main file, {len(own)} own-timetable keys: largest difference {dmax:.4f} min (expect 0 at 3 decimals)")
assert dmax < 1e-9

# busyness and the crowding rule
BUSY = {}
for mode, p in (("metro", F_PM), ("brt", F_PB)):
    for r in rows(p):
        if r["after_midnight"] == "no":
            BUSY[(mode, r["day"], int(r["hour"]))] = float(r["mean_usual_busyness_pct"])
BMAX = {}
for mode in ("metro", "brt"):
    served = {(d, h) for (m, k, d, h) in cell if m == mode and h in HOURS}
    BMAX[mode] = max(BUSY[(mode, d, h)] for d, h in served)


def missed(mode, d, h):
    if mode not in ("metro", "brt"):
        return 0.0
    return 2 * max(0.0, BUSY[(mode, d, h)] - 50) / (BMAX[mode] - 50)


print(f"busiest hour with service: metro {BMAX['metro']:.1f}, rapid bus {BMAX['brt']:.1f}")

# write: every key x 119 hours
out, n_srv, n_none = [], 0, 0
k984 = [r for r in MAIN if r["source"] != "own timetable"]
assert len(k984) == 1 and k984[0]["mode"] == "bus"
for r in MAIN:
    mode, key = r["mode"], r["key"]
    for d in DAYS:
        for h in HOURS:
            if r["source"] == "own timetable":
                v = cell.get((mode, key, d, h))
                if v:
                    w, gp = sum(x[0] for x in v) / len(v), sum(x[1] for x in v) / len(v)
                else:
                    w = gp = None
            else:  # route 984: the mean over the bus keys with their own timetable and service in that hour
                vs = [cell[(m, k, dd, hh)] for (m, k, dd, hh) in cell if m == "bus" and dd == d and hh == h]
                ws = [sum(x[0] for x in v) / len(v) for v in vs]
                gs = [sum(x[1] for x in v) / len(v) for v in vs]
                w, gp = (sum(ws) / len(ws), sum(gs) / len(gs)) if ws else (None, None)
            if w is None:
                n_none += 1
                out.append([mode, key, r["source"], d, h, "no", "", "", "", "", "", ""])
                continue
            n_srv += 1
            m = missed(mode, d, h)
            b = BUSY.get((mode, d, h), "")
            out.append([mode, key, r["source"], d, h, "yes", f"{w:.3f}", f"{gp:.3f}", "" if b == "" else f"{b:.1f}", f"{m:.4f}", f"{m * gp:.3f}", f"{w + m * gp:.3f}"])
with open(OUT, "w", encoding="utf-8", newline="") as f:
    wr = csv.writer(f)
    wr.writerow(["mode", "key", "source", "day", "hour_start_24h", "service", "wait_min", "gap_min", "busyness_pct", "missed", "crowd_min", "wait_crowd_min"])
    wr.writerows(out)
print(f"written {os.path.basename(OUT)}: {len(out)} rows ({len(MAIN)} keys x 119 hours); with service {n_srv}, without {n_none}; MD5 {md5(OUT)}")

# summaries by mode (means over keys and hours with service)
for mode in ("metro", "brt", "bus"):
    sel = [x for x in out if x[0] == mode and x[5] == "yes"]
    mw = sum(float(x[6]) for x in sel) / len(sel)
    mc = sum(float(x[10]) for x in sel) / len(sel)
    none = sum(1 for x in out if x[0] == mode and x[5] == "no")
    print(f"  {mode}: key-hours with service {len(sel)}, without {none}; mean wait {mw:.2f} min, mean crowding {mc:.2f} min, mean wait with crowding {mw + mc:.2f} min")
nosvc = {}
for x in out:
    if x[5] == "no":
        nosvc.setdefault(x[0], {}).setdefault((x[3], x[4]), 0)
        nosvc[x[0]][(x[3], x[4])] += 1
for mode, dd in nosvc.items():
    top = sorted(dd.items(), key=lambda kv: -kv[1])[:4]
    print(f"  {mode}: hours with keys not running (most keys first): " + "; ".join(f"{d[:3]} {h}:00 {n}" for (d, h), n in top))
