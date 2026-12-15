# 02_figure.py: the drawing of Supplementary Appendix Figure 23, the share of trips faster by transit than by car in each hour of the
#   week, for sample 1 (the uniform sample), as an SVG; 03_figure_tiff.py renders it at print size.
#   Part a: the week's conditions, 6 am to 11 pm: the traffic speed (TomTom 2024, city), each mode's mean wait (the operator's peak
#   hours boxed), the busyness of the metro and rapid-bus stations (only when supplied, see below) and the clinics' opening hours.
#   Part b: the share of trips to a random facility faster by transit than by car, each hour (that hour's traffic, timetable and
#   crowding). Part c: what each layer adds (traffic alone, + that hour's timetable, + crowding), Sunday to Thursday.
#   The article's figure also shows the population-weighted sample (a second pair of rows in parts b and c), whose results are not
#   shared; this copy draws the uniform sample only: its rows are drawn as in the article's figure, the hour labels sit under its last
#   row of each part, and the parts below move up.
# Text sizes are set in printed points at the appendix's box width (the appendix prints each figure, white border trimmed, fitted to
#   a box 7.9 in wide and 9.75 in tall).
# Inputs: outputs/hour_of_week/hours_s1.csv and part_b_s1.csv (01_hour_of_week.R); Data/waits_by_mode_and_hour.csv (each mode's mean
#   wait in each hour, the mean over its lines running then, from the timetables); TomTom's table of the city speed by hour and weekday
#   (as for 01_hour_of_week.R: Data/tomtom_hourly_speeds.csv, --tomtom <file> or the environment variable CDOE_TOMTOM_HOURLY; not
#   shared). Optional: --busyness <metro file> <rapid-bus file>, the stations' mean usual busyness by hour and weekday (Google Maps'
#   Popular times; not shared; columns day, hour, after_midnight, stations, mean_usual_busyness_pct): without it the two busyness
#   panels say that the data are not shared.
# Checks before the drawing is written: the runs hold every hour, target, mode and start (and, when they carry the hour's speed, it is
#   TomTom's); part b's counts equal those 01_hour_of_week.R wrote; every share is within its colour scale; no two texts overlap and
#   no text runs into a panel or off the drawing (from Arial's metrics: the fonts folder in CDOE_FONT_DIR, else Windows' own).
# Writes outputs/figures/Supplementary Appendix Figure 23 (drawing).svg (or the file given with --svg).
# Usage, from the repository's top folder: python Code/hour_of_week/02_figure.py [--tomtom <file>] [--busyness <metro file> <rapid-bus file>]
#   (a few seconds)
import csv, math, os, sys
from html import escape
from matplotlib import colormaps
from PIL import ImageFont

sys.path.insert(0, "Code")
from paths import chk, dat, md5_8, need, outp  # noqa: E402

ARGS = sys.argv[1:]


def opt(k, d):
    return ARGS[ARGS.index(k) + 1] if k in ARGS else d


DAYS = ["Sunday", "Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday"]
HOURS = list(range(6, 23))  # 6 am .. 10 pm (the hour starting then)
WORKDAYS = DAYS[:5]


def h12(h):
    h %= 24
    return "12 am" if h == 0 else f"{h} am" if h < 12 else "12 pm" if h == 12 else f"{h - 12} pm"


def rows(p):
    with open(p, encoding="utf-8", newline="") as f:
        return list(csv.DictReader(f))


# ---- traffic speed: TomTom's 2024 city speed in each hour (the reader's copy of TomTom's table; not shared)
F_TT = opt("--tomtom", os.environ.get("CDOE_TOMTOM_HOURLY", dat("tomtom_hourly_speeds.csv")))
if not os.path.exists(F_TT):
    sys.exit("TomTom's table of the city speed by hour and weekday is needed (it is not shared with this code): put it at "
             "Data/tomtom_hourly_speeds.csv or give its place with --tomtom")
SP = {}
for r in rows(F_TT):
    if ("year" in r and r["year"] != "2024") or ("area" in r and r["area"] != "City"):
        continue
    if int(r["hour"]) in HOURS:
        assert (r["day"], int(r["hour"])) not in SP, ("the TomTom table holds an hour twice", r["day"], r["hour"])
        SP[(r["day"], int(r["hour"]))] = float(r["speed_kmh"])
assert len(SP) == 119 and all((d, h) in SP for d in DAYS for h in HOURS), "the TomTom table needs day, hour (0 to 23) and speed_kmh for every hour"

# ---- each mode's mean wait in each hour (the mean over its lines running then; empty: no line running)
WAIT, NKEY = {}, {}
for r in rows(need(dat("waits_by_mode_and_hour.csv"), "4b4279bd")):
    if r["mean_wait_min"] != "":
        WAIT[(r["mode"], r["day"], int(r["hour_start_24h"]))] = float(r["mean_wait_min"])
        NKEY[(r["mode"], r["day"], int(r["hour_start_24h"]))] = int(r["lines_running"])

# ---- busyness (optional; the network average over the stations with a usable chart; stations without one follow it)
BUSY, NST = {}, {}
if "--busyness" in ARGS:
    _i = ARGS.index("--busyness")
    for mode, p in (("Metro", ARGS[_i + 1]), ("BRT", ARGS[_i + 2])):
        for r in rows(p):
            if r["after_midnight"] != "no":
                continue
            BUSY[(mode, r["day"], int(r["hour"]))] = float(r["mean_usual_busyness_pct"])
            NST[(mode, r["day"], int(r["hour"]))] = int(r["stations"])


# ---- clinic opening hours (the hours starting then)
#   public  Sunday to Thursday 8 am to 4 pm (morning shift); an evening shift 4 pm to 10 pm is an assumption, shown apart
#   private Sunday to Thursday 8 am to 10 pm; Friday 4 pm to 10 pm; Saturday 10 am to 10 pm
def clinic_state(sector, d, h):
    if sector == "Public":
        if d in WORKDAYS and 8 <= h < 16:
            return "open"
        if d in WORKDAYS and 16 <= h < 22:
            return "evening"
        return "closed"
    if d in WORKDAYS:
        return "open" if 8 <= h < 22 else "closed"
    if d == "Friday":
        return "open" if 16 <= h < 22 else "closed"
    return "open" if 10 <= h < 22 else "closed"  # Saturday


cells = [(d, h) for d in DAYS for h in HOURS]
OPENH = {s: sum(1 for d, h in cells if clinic_state(s, d, h) == "open") for s in ("Private", "Public")}
EVEH = sum(1 for d, h in cells if clinic_state("Public", d, h) == "evening")
PB_TOP, PC_TOP = 5.0, 15.0   # the top of part b's colour scale and of part c's line charts, in %

# ---- the runs (01_hour_of_week.R), sample 1
F_H = ckpt(os.path.join("hour_of_week", "hours_s1.csv"))
F_PB = ckpt(os.path.join("hour_of_week", "part_b_s1.csv"))
SMP = {1: "Uniform sample"}
SPR = SP
RES, NEAR, NEARF = {1: {}}, {}, {}
for smp in SMP:
    near = []
    for r in rows(F_H):
        if r["Mode"] not in ("Metro-only", "Multimodal") or r["anchor"].split("_")[0] not in ("nearest", "random"):
            continue
        k = (r["layer"], r["anchor"], r["Mode"], r["Init"], r["day"], int(r["hour"]))
        if "speed" in r:
            assert abs(float(r["speed"]) - SPR[(k[4], k[5])]) < 1e-9, ("the runs' hour speeds differ from the TomTom table's", smp, k)
        pct = None if r["pct"] in ("", "NA") else float(r["pct"])
        if k[1].startswith("nearest_"):
            near.append((0.0 if pct is None else pct, k))
            continue
        assert k not in RES[smp], k
        RES[smp][k] = dict(pct=pct, trips=float(r["trips"]), nos=float(r["trips_no_service"]))
    for layer, days in (("full", DAYS), ("timetable", WORKDAYS), ("traffic", WORKDAYS)):
        n = sum(1 for k in RES[smp] if k[0] == layer)
        assert n == 2 * 2 * 2 * len(days) * len(HOURS), (smp, layer, n)
        assert all((layer, a, m, i, d, h) in RES[smp] for a in ("random_priv", "random_pub") for m in ("Metro-only", "Multimodal") for i in ("car", "walk") for d in days for h in HOURS)
    assert len(near) == 2 * 2 * 2 * (len(DAYS) + 2 * len(WORKDAYS)) * len(HOURS), (smp, len(near))
    NEAR[smp], NEARF[smp] = max(near), max(x for x in near if x[1][0] == "full")
assert RES[1], "the runs are needed"


def part_b(p):   # the table 01_hour_of_week.R writes (and prints under "(H6) PART b"): city-wide counts of hours
    out = {}
    for r in rows(p):
        out[(r["target"], r["mode"], r["start"])] = dict(open_h=int(r["open_hours"]), win_open=int(r["faster_open"]), eve_h=int(r["evening_hours"]),
                                                         win_eve=int(r["faster_evening"]), win_all=int(r["faster_any_hour"]), max_pct=float(r["highest_pct"]), at=r["at"])
    assert len(out) == 16, len(out)
    return out


LOG1 = part_b(F_PB)
print("runs:", os.path.basename(F_H), md5_8(F_H), "| part b", os.path.basename(F_PB), md5_8(F_PB), "| speeds", os.path.basename(F_TT), md5_8(F_TT),
      "| busyness", "supplied" if BUSY else "not supplied")

# ---- sizes: printed points at the box's width (7.9 in = 568.8 pt for the drawing's ink, x = 10 to 1165)
INK_W = 1155.0
PT = 7.9 * 72 / INK_W   # printed points per drawing unit, when the width is what limits the fit


def F(pt):
    return round(pt / PT, 2)


FS = dict(day=F(7.3), hour=F(7.3), num=F(7.3), key=F(7.3), leg=F(7.5), note=F(7.8), title=F(8.0), mode=F(8.0), col=F(8.0), smp=F(8.2),
          head=F(8.6), letter=F(9.6))
FONT_DIR = os.environ.get("CDOE_FONT_DIR", os.path.join(os.environ.get("WINDIR", r"C:\Windows"), "Fonts"))   # Arial (arial.ttf, arialbd.ttf, ariali.ttf)
_FONT = {k: ImageFont.truetype(os.path.join(FONT_DIR, v), 1000)
         for k, v in (("normal", "arial.ttf"), ("bold", "arialbd.ttf"), ("italic", "ariali.ttf"))}
TXT = []   # every text's box (x0, y0, x1, y1, string, inside-panel flag), from Arial's metrics, for the overlap checks
BOXES = []   # panels, colour bars and key swatches that no text may run into (x0, y0, x1, y1, name)


def tw(s, size, style="normal"):
    return _FONT[style].getlength(s) * size / 1000


# ---- drawing
CM = colormaps["plasma"]


def col(t):
    t = min(max(t, 0.0), 1.0)
    r, g, b, _ = CM(0.9 * t)  # the paper's scale: plasma, end = 0.9 (#0D0887 .. #BF3984 .. #FCCE25)
    return "#{:02X}{:02X}{:02X}".format(round(r * 255), round(g * 255), round(b * 255))


SPD = (60.0, 20.0)  # traffic speed, reversed: dark = fast, yellow = slow
WMAX = 5 * math.ceil(max(WAIT[k] for k in WAIT if k[2] in HOURS) / 5)
WD = (0.0, float(WMAX))
BD = (0.0, 100.0)

W = 1180
X0, PW, GAP = 60, 255, 28
CW = PW / 17
RH = 12.3   # a day's row height
DGAP = 5  # gap between Thursday and Friday
PH = 7 * RH + DGAP
NO_DATA = "#D9D9D9"
EMPTY = "#EDEDED"
OPEN = "#5A5A5A"     # opening-hours panels: open
CLOSED = "#BDBDBD"   # result panels: clinics closed
out = []
y = 0


def px(c):
    return X0 + c * (PW + GAP)


def row_y(i):
    return i * RH + (DGAP if i >= 5 else 0)


def text(x, yy, s, size=12, anchor="start", weight="normal", fill="#222", extra="", inside=False):
    style = "bold" if weight == "bold" else "italic" if "italic" in extra else "normal"
    w = tw(s, size, style)
    x0 = x if anchor == "start" else x - w / 2 if anchor == "middle" else x - w
    l, t, r, b = _FONT[style].getbbox(s, anchor="ls")
    TXT.append((x0, yy + t * size / 1000, x0 + w, yy + b * size / 1000, s, inside))
    out.append(f'<text x="{x:.1f}" y="{yy:.1f}" font-size="{size}" text-anchor="{anchor}" font-weight="{weight}" fill="{fill}" {extra}>{escape(s)}</text>')


def day_labels(yy, xr=None):
    for i, d in enumerate(DAYS):
        text(X0 - 6 if xr is None else xr, yy + row_y(i) + RH / 2 + 0.36 * FS["day"], d[:3], FS["day"], "end", fill="#444")


def x_ticks(c, yy):
    for h in (6, 9, 12, 15, 18, 21):
        text(px(c) + (h - 6 + 0.5) * CW, yy, h12(h), FS["hour"], "middle", fill="#444")


TICK_DY = 3.5 + 0.72 * F(7.3)   # the hour labels' baseline below a panel


def heat(c, yy, getv, dom, fmt, label):
    x = px(c)
    out.append(f'<rect x="{x - 1}" y="{yy - 1}" width="{PW + 2}" height="{PH + 2}" fill="#FFFFFF" stroke="#BBBBBB" stroke-width="0.6"/>')
    BOXES.append((x - 1, yy - 1, x + PW + 1, yy + PH + 1, label))
    for i, d in enumerate(DAYS):
        for j, h in enumerate(HOURS):
            v = getv(d, h)
            fill = NO_DATA if v is None else col((v - dom[0]) / (dom[1] - dom[0]))
            out.append(f'<rect class="c" x="{x + j * CW + 0.5:.1f}" y="{yy + row_y(i) + 0.5:.1f}" width="{CW - 1:.1f}" height="{RH - 1}" fill="{fill}"></rect>')


def schedule_heat(c, yy, sector):
    x = px(c)
    out.append(f'<rect x="{x - 1}" y="{yy - 1}" width="{PW + 2}" height="{PH + 2}" fill="#FFFFFF" stroke="#BBBBBB" stroke-width="0.6"/>')
    BOXES.append((x - 1, yy - 1, x + PW + 1, yy + PH + 1, sector + " opening hours"))
    for i, d in enumerate(DAYS):
        for j, h in enumerate(HOURS):
            st = clinic_state(sector, d, h)
            fill = {"open": OPEN, "evening": "url(#hatch-dark)", "closed": EMPTY}[st]
            out.append(f'<rect class="c" x="{x + j * CW + 0.5:.1f}" y="{yy + row_y(i) + 0.5:.1f}" width="{CW - 1:.1f}" height="{RH - 1}" fill="{fill}"></rect>')


PEAKS = {"Metro": [((0, 4), (7, 8)), ((0, 4), (16, 17))], "BRT": [((0, 6), (17, 18))], "Bus": [((0, 6), (17, 18))]}


def peak_boxes(c, yy, mode):
    x = px(c)
    for (r0, r1), (h0, h1) in PEAKS[mode]:
        x1, x2 = x + (h0 - 6) * CW, x + (h1 - 6 + 1) * CW
        y1, y2 = yy + row_y(r0), yy + row_y(r1) + RH
        box = f'x="{x1:.1f}" y="{y1:.1f}" width="{x2 - x1:.1f}" height="{y2 - y1:.1f}" fill="none"'
        out.append(f'<rect {box} stroke="#FFFFFF" stroke-width="3" pointer-events="none"/>')
        out.append(f'<rect {box} stroke="#000000" stroke-width="1.5" stroke-dasharray="3 2" pointer-events="none"/>')


BAR_H = 11   # a colour bar's height


def colourbar(x, yy, title, dom, ticks, unit_fmt, wbar=210, inline=False, bar_top=None):   # bar_top: the bar beside its title (set apart)
    if title:
        text(x, yy, title, FS["leg"], fill="#333")
    n = 60
    by = yy + 0.21 * FS["leg"] + 3 if bar_top is None else bar_top
    if inline:  # end labels beside the bar
        bx, bw = x + 28, wbar - 60   # the three bars aligned; the widest left label, 0%, fits
        for k in range(n):
            out.append(f'<rect x="{bx + k * bw / n:.2f}" y="{by:.2f}" width="{bw / n + 0.3:.2f}" height="{BAR_H}" fill="{col(k / (n - 1))}"/>')
        out.append(f'<rect x="{bx:.2f}" y="{by:.2f}" width="{bw}" height="{BAR_H}" fill="none" stroke="#555" stroke-width="0.5"/>')
        BOXES.append((bx, by, bx + bw, by + BAR_H, "bar " + title))
        text(bx - 4, by + BAR_H / 2 + 0.36 * FS["num"], unit_fmt(dom[0]), FS["num"], "end", fill="#444")
        text(bx + bw + 4, by + BAR_H / 2 + 0.36 * FS["num"], unit_fmt(dom[1]), FS["num"], "start", fill="#444")
        return by + BAR_H
    for k in range(n):
        out.append(f'<rect x="{x + k * wbar / n:.2f}" y="{by:.2f}" width="{wbar / n + 0.3:.2f}" height="{BAR_H}" fill="{col(k / (n - 1))}"/>')
    out.append(f'<rect x="{x}" y="{by:.2f}" width="{wbar}" height="{BAR_H}" fill="none" stroke="#555" stroke-width="0.5"/>')
    BOXES.append((x, by, x + wbar, by + BAR_H, "bar " + title))
    for tv in ticks:
        tx = x + (tv - dom[0]) / (dom[1] - dom[0]) * wbar
        out.append(f'<line x1="{tx:.1f}" y1="{by + BAR_H:.2f}" x2="{tx:.1f}" y2="{by + BAR_H + 3:.2f}" stroke="#555" stroke-width="0.6"/>')
        text(tx, by + BAR_H + 4 + 0.72 * FS["num"], unit_fmt(tv), FS["num"], "middle", fill="#444")
    return by + BAR_H + 4 + 0.72 * FS["num"]


LINE = {k: round(1.2 * v, 1) for k, v in FS.items()}   # line advance for each text size


def head(letter, s, yy):   # a part's letter and heading; returns the space it takes
    text(10, yy + 0.72 * FS["letter"], letter, FS["letter"], weight="bold")
    text(10 + tw("b", FS["letter"], "bold") + 9, yy + 0.72 * FS["letter"], s, FS["head"], weight="bold")
    return 0.72 * FS["letter"] + 7


def title_rows(items, yy, size, weight="normal"):   # titles above a row of panels, each a list of lines, set bottom-aligned; returns the height
    n = max(len(t[1]) for t in items)
    for c, lines, fill in items:
        for k, s in enumerate(lines):
            text(px(c), yy + 0.72 * size + (n - len(lines) + k) * LINE["title"], s, size, weight=weight, fill=fill)
    return 0.72 * size + (n - 1) * LINE["title"] + 0.21 * size + 3


# part a
y += head("a", "The week's conditions, 6 am to 11 pm", y) + 5
y += title_rows([(0, ["Traffic speed, km/h", "(TomTom 2024, city)"], "#222"), (1, ["Metro: mean wait, min"], "#222"), (2, ["BRT: mean wait, min"], "#222"),
                 (3, ["Bus: mean wait, min"], "#222")], y, FS["title"])
day_labels(y)
heat(0, y, lambda d, h: SP[(d, h)], SPD, lambda v, d, h: f"{v:.1f} km/h", "Traffic speed")
for c, m in ((1, "Metro"), (2, "BRT"), (3, "Bus")):
    unit = "lines" if m == "Metro" else "route directions"
    heat(c, y, lambda d, h, m=m: WAIT.get((m, d, h)), WD,
         lambda v, d, h, m=m, unit=unit: f"{v:.1f} min ({NKEY[(m, d, h)]} {unit} running)", f"{m} wait")
    peak_boxes(c, y, m)
for c in range(4):
    x_ticks(c, y + PH + TICK_DY)
y += PH + TICK_DY + 0.21 * FS["hour"] + 4
y_row2 = y
y += title_rows([(1, ["Metro: busyness, % of station's peak"], "#222"), (2, ["BRT: busyness, % of stop's peak"], "#222"),
                 (3, ["Bus: no busyness data"], "#777")], y, FS["title"])
if BUSY:   # supplied with --busyness
    day_labels(y, px(1) - 4)   # day labels in the gap left of the metro busyness panel (the legends sit under the traffic panel)
    for c, m in ((1, "Metro"), (2, "BRT")):
        heat(c, y, lambda d, h, m=m: BUSY.get((m, d, h)), BD,
             lambda v, d, h, m=m: f"{v:.0f}% of the station's busiest hour (mean of {NST[(m, d, h)]} stations)", f"{m} busyness")
        peak_boxes(c, y, m)
        x_ticks(c, y + PH + TICK_DY)
else:   # the busyness is Google Maps' (not shared): the two panels say so
    for c in (1, 2):
        out.append(f'<rect x="{px(c) - 1}" y="{y - 1}" width="{PW + 2}" height="{PH + 2}" fill="none" stroke="#BBBBBB" stroke-width="0.6" stroke-dasharray="3 3"/>')
        text(px(c) + PW / 2, y + PH / 2 - 0.15 * FS["note"], "Google Maps' busyness", FS["note"], "middle", fill="#777", extra='font-style="italic"', inside=True)
        text(px(c) + PW / 2, y + PH / 2 + 1.05 * FS["note"], "(not shared)", FS["note"], "middle", fill="#777", extra='font-style="italic"', inside=True)
out.append(f'<rect x="{px(3) - 1}" y="{y - 1}" width="{PW + 2}" height="{PH + 2}" fill="none" stroke="#BBBBBB" stroke-width="0.6" stroke-dasharray="3 3"/>')
text(px(3) + PW / 2, y + PH / 2 - 0.15 * FS["note"], "Google shows no busyness", FS["note"], "middle", fill="#777", extra='font-style="italic"', inside=True)
text(px(3) + PW / 2, y + PH / 2 + 1.05 * FS["note"], "for bus stops", FS["note"], "middle", fill="#777", extra='font-style="italic"', inside=True)
# legends for part a, under the traffic panel (from the row's top: the titles' height is free there)
yb = y_row2 + 0.72 * FS["leg"]
for t_, dom, fmt in (("Traffic speed, km/h", SPD, lambda v: f"{v:.0f}"), ("Wait, min (the three wait panels)", WD, lambda v: f"{v:.0f}"),
                     ("Busyness, % of peak", BD, lambda v: f"{v:.0f}%")):
    if t_.startswith("Busyness") and not BUSY:   # no busyness drawn: no busyness scale
        continue
    yb = colourbar(px(0) + 10, yb, t_, dom, None, fmt, inline=True) + 0.72 * FS["leg"] + 9
y += PH + TICK_DY + 0.21 * FS["hour"] + 4
# third row: clinic opening hours, with the peak-hours key and the opening-hours key beside them
y += title_rows([(0, ["Private clinics: opening hours"], "#222"), (2, ["Public clinics: opening hours"], "#222")], y, FS["title"])
day_labels(y)
schedule_heat(0, y, "Private")
schedule_heat(2, y, "Public")
for c in (0, 2):
    x_ticks(c, y + PH + TICK_DY)
kx = px(1) + 8
out.append(f'<rect x="{kx}" y="{y + 2}" width="{2 * CW:.1f}" height="{2 * RH}" fill="{col(0.15)}"/>')
out.append(f'<rect x="{kx}" y="{y + 2}" width="{2 * CW:.1f}" height="{2 * RH}" fill="none" stroke="#FFFFFF" stroke-width="3"/>')
out.append(f'<rect x="{kx}" y="{y + 2}" width="{2 * CW:.1f}" height="{2 * RH}" fill="none" stroke="#000" stroke-width="1.5" stroke-dasharray="3 2"/>')
BOXES.append((kx - 1, y + 1, kx + 2 * CW + 1, y + 3 + 2 * RH, "peak-hours swatch"))
LL = round(1.15 * FS["leg"], 1)
yk = y + 2 + RH - LL / 2 + 0.36 * FS["leg"]
text(kx + 2 * CW + 8, yk, "Dashed box: the operator's peak", FS["leg"], fill="#333")
text(kx + 2 * CW + 8, yk + LL, "hours (Riyadh Public Transport)", FS["leg"], fill="#333")
yk += 2 * LL + 4
text(kx, yk, "Metro: Sunday to Thursday,", FS["leg"], fill="#333")
text(kx, yk + LL, "7 to 9 am and 4 to 6 pm", FS["leg"], fill="#333")
yk += 2 * LL + 4
text(kx, yk, "Bus (BRT taken as bus): every day,", FS["leg"], fill="#333")
text(kx, yk + LL, "5 to 7 pm", FS["leg"], fill="#333")
yk = y + 2
for fill, labs in ((OPEN, [f"open (private {OPENH['Private']} hours a week,", f"public {OPENH['Public']})"]),
                   ("url(#hatch-dark)", ["public evening shift, assumed", f"({EVEH} hours)"]), (EMPTY, ["closed"])):
    out.append(f'<rect x="{px(3) + 10}" y="{yk:.1f}" width="{CW - 1:.1f}" height="{RH - 1}" fill="{fill}" stroke="#999" stroke-width="0.4"/>')
    BOXES.append((px(3) + 10, yk, px(3) + 10 + CW - 1, yk + RH - 1, "opening-hours swatch"))
    for k, s in enumerate(labs):
        text(px(3) + 10 + CW + 6, yk + (RH - 1) / 2 + 0.36 * FS["leg"] + k * LL, s, FS["leg"], fill="#333")
    yk += len(labs) * LL + 2
text(px(3) + 10, yk + 0.72 * FS["leg"] + 2, "Closed hours are grey in part b.", FS["leg"], fill="#333")
y = max(y + PH + TICK_DY + 0.21 * FS["hour"], yk + 0.72 * FS["leg"] + 2 + 0.21 * FS["leg"], y + 2 + RH + 4 * LL + 8 + 2 * LL) + 8

PB_COLS = [("priv", "car"), ("priv", "walk"), ("pub", "car"), ("pub", "walk")]
COL_T = ["Private clinics, by car", "Private clinics, on foot", "Public clinics, by car", "Public clinics, on foot"]
SECT = {"priv": "Private", "pub": "Public"}
CNT = {}


def result_heat(c, yy, smp, mode, sec, ini):   # without hover tips (the print copy has none)
    x = px(c)
    sector, anchor = SECT[sec], f"random_{sec}"
    out.append(f'<rect x="{x - 1}" y="{yy - 1}" width="{PW + 2}" height="{PH + 2}" fill="#FFFFFF" stroke="#BBBBBB" stroke-width="0.6"/>')
    BOXES.append((x - 1, yy - 1, x + PW + 1, yy + PH + 1, f"b {smp} {mode} {sec} {ini}"))
    outl, wo, we, wa, mx = [], 0, 0, 0, (-1.0, None)
    for i, d in enumerate(DAYS):
        for j, h in enumerate(HOURS):
            st = clinic_state(sector, d, h)
            r = RES[smp][("full", anchor, mode, ini, d, h)]
            v = r["pct"]
            gone = v is None or (r["trips"] > 0 and r["nos"] >= r["trips"])
            assert gone or st == "closed" or v <= PB_TOP, f"part b: {v:.2f}% ({SMP[smp]}, {mode}, {sec}, {ini}, {d} {h}h) is above the scale's top, {PB_TOP:g}%"
            fill = CLOSED if st == "closed" else NO_DATA if gone else col(v / PB_TOP)
            cx, cy = x + j * CW + 0.5, yy + row_y(i) + 0.5
            out.append(f'<rect class="c" x="{cx:.1f}" y="{cy:.1f}" width="{CW - 1:.1f}" height="{RH - 1}" fill="{fill}"></rect>')
            if st == "evening" and not gone:
                out.append(f'<rect x="{cx:.1f}" y="{cy:.1f}" width="{CW - 1:.1f}" height="{RH - 1}" fill="url(#hatch-over)" pointer-events="none"/>')
            if not gone and v > mx[0]:
                mx = (v, (d, h))
            if not gone and v >= 50:
                wa += 1
                wo += st == "open"
                we += st == "evening"
                if st != "closed":
                    outl.append(f'<rect x="{cx:.1f}" y="{cy:.1f}" width="{CW - 1:.1f}" height="{RH - 1}" fill="none" stroke="#000" stroke-width="1.6" pointer-events="none"/>')
    out.extend(outl)
    CNT[(smp, mode, sec, ini)] = dict(win_open=wo, win_eve=we, win_all=wa, max_pct=mx[0], at=mx[1])


def row_label(yy, smp, mode, extra=0):   # the sample's name (bold, first row of its pair) and the mode, on one line above the row
    if mode == "Metro-only":
        text(10, yy + 0.72 * FS["smp"], SMP[smp], FS["smp"], weight="bold")
    text(X_MODE, yy + 0.72 * FS["smp"], mode, FS["mode"], fill="#333")
    return 0.72 * FS["smp"] + 0.21 * FS["mode"] + 4 + extra


X_MODE = 10 + tw("Population-weighted sample", FS["smp"], "bold") + 14   # where the mode's name starts (as in the article's figure, whose other sample's name is longer)
ROW_GAP = 5   # between a panel row and the next row's label line

# part b
y += head("b", "Share of trips to a random facility faster by transit than by car, each hour (that hour's traffic, timetable and crowding)", y) + 5
y += title_rows([(c, [t], "#222") for c, t in enumerate(COL_T)], y, FS["col"], weight="bold")
for smp in SMP:
    for mode in ("Metro-only", "Multimodal"):
        y += row_label(y, smp, mode)
        day_labels(y)
        last = (smp, mode) == (max(SMP), "Multimodal")
        for c, (sec, ini) in enumerate(PB_COLS):
            result_heat(c, y, smp, mode, sec, ini)
            if last:
                x_ticks(c, y + PH + TICK_DY)
        y += PH + (TICK_DY + 0.21 * FS["hour"] + 8 if last else ROW_GAP)
# legend for part b: the colour bar with its title beside it; then grey (row 1), hatched (row 1) and light grey (row 2, under hatched)
y += 0.72 * FS["leg"] + 2
_t = "Share of trips faster by transit"
text(px(0), y, _t, FS["leg"], fill="#333")
_bx = px(0) + tw(_t, FS["leg"]) + 15
yl = colourbar(_bx, y, "", (0, PB_TOP), list(range(0, int(PB_TOP) + 1)), lambda v: f"{v:.0f}%", wbar=230, bar_top=y - 0.36 * FS["leg"] - BAR_H / 2)
OUTLINED = any(c["win_open"] + c["win_eve"] > 0 for c in CNT.values())   # an hour outlined in some panel (none in the article's runs)
SW_W, SW_H = CW - 1, RH - 1
ys = [y - 0.36 * FS["leg"] - SW_H / 2, y - 0.36 * FS["leg"] - SW_H / 2 + LINE["leg"] + 3]   # the two rows of keys, swatch tops


def swatch_text(xx, yt, fill, s, stroke=None):
    out.append(f'<rect x="{xx:.1f}" y="{yt:.1f}" width="{SW_W:.1f}" height="{SW_H}" fill="{fill}"' + (f' stroke="{stroke}" stroke-width="1.6"' if stroke else "") + "/>")
    BOXES.append((xx, yt, xx + SW_W, yt + SW_H, "legend swatch " + s))
    text(xx + CW + 6, yt + SW_H / 2 + 0.36 * FS["leg"], s, FS["leg"], fill="#333")


lx = _bx + 230 + 30
if OUTLINED:
    swatch_text(lx, ys[0], col(0.7), "outlined: faster for most trips (50% or more)", "#000")
swatch_text(lx, ys[1] if OUTLINED else ys[0], CLOSED, "grey: clinics closed")
lx2 = lx + CW + 6 + tw("grey: clinics closed", FS["leg"]) + 24
out.append(f'<rect x="{lx2:.1f}" y="{ys[0]:.1f}" width="{SW_W:.1f}" height="{SW_H}" fill="{col(0.55)}"/>')
swatch_text(lx2, ys[0], "url(#hatch-over)", "hatched: public evening shift (assumed)")
swatch_text(lx2, ys[1], NO_DATA, "light grey: no transit service in that hour")
y = max(yl, ys[1] + SW_H) + 11

# part c
y += head("c", "What each layer adds: random facility, Sunday to Thursday (the mean of the five days)", y) + 5
y += title_rows([(c, [t], "#222") for c, t in enumerate(COL_T)], y, FS["col"], weight="bold")
LH = 56   # part c's panel height
PAL3 = ("#0D0887", "#BF3984", "#FCCE25")   # the paper's palette, plasma(3, end = 0.9)
assert PAL3 == (col(0.0), col(0.5), col(1.0)), "part c's colours are not the paper's plasma(3, end = 0.9)"
EDGE = "#404040"   # the yellow line's dark edge (yellow has 1.5:1 contrast on white)
LAYERS = [("traffic", PAL3[2], "", 2.2, "traffic alone"), ("timetable", PAL3[1], "5 3", 2.0, "+ that hour's timetable"), ("full", PAL3[0], "", 2.2, "+ crowding")]
PTS = {}
MEANS = {}


def layer_lines(c, yy, smp, mode, sec, ini):   # without hover tips
    x = px(c)
    sector, anchor = SECT[sec], f"random_{sec}"
    out.append(f'<rect x="{x}" y="{yy}" width="{PW}" height="{LH}" fill="#FFFFFF" stroke="#BBBBBB" stroke-width="0.6"/>')
    BOXES.append((x, yy, x + PW, yy + LH, f"c {smp} {mode} {sec} {ini}"))
    for j, h in enumerate(HOURS):
        st = clinic_state(sector, "Sunday", h)
        if st != "open":
            out.append(f'<rect x="{x + j * CW:.1f}" y="{yy}" width="{CW:.1f}" height="{LH}" fill="{EMPTY if st == "closed" else "url(#hatch-light)"}"/>')
    out.extend(f'<line x1="{x}" y1="{yy + (1 - gv / PC_TOP) * LH:.1f}" x2="{x + PW}" y2="{yy + (1 - gv / PC_TOP) * LH:.1f}" stroke="#DDDDDD" stroke-width="0.7"/>' for gv in range(5, int(PC_TOP), 5))
    for layer, colr, dash, sw, lab in LAYERS:
        pts = []
        for j, h in enumerate(HOURS):
            vals = [RES[smp][(layer, anchor, mode, ini, d, h)]["pct"] for d in WORKDAYS]
            vals = [v for v in vals if v is not None]
            m = sum(vals) / len(vals)
            MEANS[(smp, layer, mode, sec, ini, h)] = m
            assert m <= PC_TOP, f"part c: {m:.2f}% ({SMP[smp]}, {layer}, {mode}, {sec}, {ini}, {h}h) is above the line charts' top, {PC_TOP:g}%"
            pts.append(f"{x + (j + 0.5) * CW:.1f},{yy + (1 - m / PC_TOP) * LH:.1f}")
        PTS[(smp, mode, sec, ini, layer)] = [tuple(float(v) for v in q.split(",")) for q in pts]
        da = f' stroke-dasharray="{dash}"' if dash else ""
        if colr == PAL3[2]:
            out.append(f'<polyline points="{" ".join(pts)}" fill="none" stroke="{EDGE}" stroke-width="{sw + 1.4:.1f}" stroke-linejoin="round" stroke-linecap="round"/>')
        out.append(f'<polyline points="{" ".join(pts)}" fill="none" stroke="{colr}" stroke-width="{sw}"{da} stroke-linejoin="round" stroke-linecap="round"/>')


def swatch(x1, yy, layer_style, length=16):   # a short sample of a part c line (the key and the legend)
    colr, dash, sw = layer_style
    if colr == PAL3[2]:
        out.append(f'<line x1="{x1}" y1="{yy:.1f}" x2="{x1 + length}" y2="{yy:.1f}" stroke="{EDGE}" stroke-width="{sw + 1.4:.1f}" stroke-linecap="round"/>')
    da = f' stroke-dasharray="{dash}"' if dash else ""
    out.append(f'<line x1="{x1}" y1="{yy:.1f}" x2="{x1 + length}" y2="{yy:.1f}" stroke="{colr}" stroke-width="{sw}"{da} stroke-linecap="round"/>')




for smp in SMP:
    for mode in ("Metro-only", "Multimodal"):
        y += row_label(y, smp, mode, 4)   # room for the top y-axis label
        last = (smp, mode) == (max(SMP), "Multimodal")
        for c, (sec, ini) in enumerate(PB_COLS):
            if c == 0:
                for v, yy in ((gv, y + (1 - gv / PC_TOP) * LH) for gv in range(0, int(PC_TOP) + 1, 5)):
                    text(px(0) - 5, yy + 0.36 * FS["num"], f"{v}%", FS["num"], "end", fill="#444")
            layer_lines(c, y, smp, mode, sec, ini)
            if last:
                x_ticks(c, y + LH + TICK_DY + 4.5)   # 4.5 lower: clear of the 0% label
        y += LH + (TICK_DY + 4.5 + 0.21 * FS["hour"] + 8 if last else ROW_GAP + 2.5)   # 2.5 more: the 0% label
# part c's legend: the three lines, then the shading (one row if it fits, else two)
items = [("line", (colr, dash, sw), {"traffic alone": "Traffic alone (the main analysis's waits)", "+ that hour's timetable": "+ that hour's timetable",
                                     "+ crowding": "+ crowding (part b)"}[lab]) for _, colr, dash, sw, lab in LAYERS]
items += [("rect", EMPTY, "clinics closed"), ("rect", "url(#hatch-light)", "public evening shift (assumed)")]
SWL, SEP = 22, 18


def item_w(it):
    return (SWL + 6 if it[0] == "line" else CW + 6) + tw(it[2], FS["leg"])


x_left = 10
one_row = x_left + sum(item_w(it) for it in items) + SEP * (len(items) - 1) <= W - 15
rows_ = [items] if one_row else [items[:3], items[3:]]
y += 0.36 * FS["leg"] + 4
for k, row in enumerate(rows_):
    lx = x_left
    yc = y + k * (LINE["leg"] + 4)   # the row's middle
    for it in row:
        if it[0] == "line":
            swatch(lx, yc, it[1], SWL)
            text(lx + SWL + 6, yc + 0.36 * FS["leg"], it[2], FS["leg"], fill="#333")
        else:
            out.append(f'<rect x="{lx}" y="{yc - 6:.1f}" width="{CW:.1f}" height="12" fill="{it[1]}" stroke="#ccc" stroke-width="0.4"/>')
            text(lx + CW + 6, yc + 0.36 * FS["leg"], it[2], FS["leg"], fill="#333")
        lx += item_w(it) + SEP
y += (len(rows_) - 1) * (LINE["leg"] + 4) + 0.36 * FS["leg"] + 0.21 * FS["leg"]
H = int(y + 6)

DEFS = ('<defs>'
        f'<pattern id="hatch-dark" width="4" height="4" patternUnits="userSpaceOnUse" patternTransform="rotate(45)"><rect width="4" height="4" fill="{EMPTY}"/>'
        f'<line x1="0" y1="0" x2="0" y2="4" stroke="{OPEN}" stroke-width="2.2"/></pattern>'
        f'<pattern id="hatch-light" width="4" height="4" patternUnits="userSpaceOnUse" patternTransform="rotate(45)"><rect width="4" height="4" fill="{EMPTY}"/>'
        '<line x1="0" y1="0" x2="0" y2="4" stroke="#A8A8A8" stroke-width="1.2"/></pattern>'
        '<pattern id="hatch-over" width="4" height="4" patternUnits="userSpaceOnUse" patternTransform="rotate(45)">'
        '<line x1="0" y1="0" x2="0" y2="4" stroke="#FFFFFF" stroke-width="1.3" stroke-opacity="0.8"/></pattern></defs>')

# ---- part b's counts against the ones 01_hour_of_week.R wrote (random facility), and the nearest facility's highest share (full)
CHK = []
for smp, LG in ((1, LOG1),):
    for (s_, mode, sec, ini), v in CNT.items():
        if s_ != smp:
            continue
        g = LG[(f"random_{sec}", mode, ini)]
        assert (g["win_open"], g["win_eve"], g["win_all"]) == (v["win_open"], v["win_eve"], v["win_all"]), (smp, mode, sec, ini, g, v)
        assert g["open_h"] == (OPENH["Private"] if sec == "priv" else OPENH["Public"]) and g["eve_h"] == (0 if sec == "priv" else EVEH)
        assert abs(g["max_pct"] - round(v["max_pct"], 1)) < 0.051, (smp, g, v)
    nf = max(g["max_pct"] for (a, m, i), g in LG.items() if a.startswith("nearest_"))
    assert abs(nf - round(NEARF[smp][0], 1)) < 0.051, ("the nearest facility's highest share differs from part b's table", smp, nf, NEARF[smp])
    CHK.append(f"sample {smp}: 4 panels and the nearest facility's highest share")
print("part b's counts equal those 01_hour_of_week.R wrote (" + "; ".join(CHK) + ")")

# ---- the layout checks: no two texts overlap; no text runs into a panel, a colour bar or a swatch (the key's and the bus box's
#      texts sit inside their panel by design); every text inside the drawing
PAD = 1.0
bad = []
for i in range(len(TXT)):
    a = TXT[i]
    assert a[0] >= 2 and a[2] <= W - 2 and a[1] >= 0 and a[3] <= H, ("a text runs off the drawing", a)
    for b in TXT[i + 1:]:
        if a[0] < b[2] + PAD and b[0] < a[2] + PAD and a[1] < b[3] + PAD and b[1] < a[3] + PAD:
            bad.append(("text on text", a[4], b[4]))
    if not a[5]:
        for bx in BOXES:
            if a[0] < bx[2] + PAD and bx[0] < a[2] + PAD and a[1] < bx[3] + PAD and bx[1] < a[3] + PAD:
                bad.append(("text on " + bx[4], a[4]))
assert not bad, bad[:20]
print(f"layout checks passed: {len(TXT)} texts, {len(BOXES)} panels, bars and swatches; no overlaps")

# ---- the drawing: in Arial, on white, without hover tips
body = "".join(out)
assert "<title>" not in body and 'class="h"' not in body
psvg = (f'<svg xmlns="http://www.w3.org/2000/svg" width="{W}" height="{H}" viewBox="0 0 {W} {H}" font-family="Arial, Helvetica, sans-serif">'
        f'<rect width="{W}" height="{H}" fill="#FFFFFF"/>' + DEFS + body + "</svg>")
SVG = opt("--svg", None) or outp("figures", "Supplementary Appendix Figure 23 (drawing).svg")
with open(SVG, "w", encoding="utf-8", newline="\n") as f:
    f.write(psvg)
sizes = sorted(set(FS.values()))
print("wrote the drawing:", SVG, md5_8(SVG), f"| {W} x {H}, height/width {H / W:.3f}; text sizes (units) {sizes};",
      f"at {PT:.4f} pt a unit (the width limiting) the smallest prints at {min(sizes) * PT:.2f} pt; the box limits the height at {9.75 * 72 / PT:.0f} units")
