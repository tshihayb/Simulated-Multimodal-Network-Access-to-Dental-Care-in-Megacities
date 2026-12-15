# Figure 1 of the article (the study workflow): draws the diagram as two SVG files, one in colour and one in grey.
#
# The figure is a drawing; it reads no data. Every box lists a step of the Methods in the article's words.
# Step 2 (02_render_tiff.R) turns the SVG files into TIFF files, and step 3 (03_article_file.py) writes the article's file.
#
# Inputs:  none (the Arial font files of Windows are read only to report how much room each label has in its box)
# Outputs: figure1/figure1_workflow.svg and figure1/figure1_workflow_grey.svg in the output folder
# Run from the repository's top folder:  python Code/records/figure1/01_draw_workflow.py   (under a second)
import html
import os
import sys

from PIL import ImageFont

sys.path.insert(0, "Code")
from paths import outp  # noqa: E402

# ---------------------------------------------------------------- text widths (Arial)
_FONTS = {}


def text_width(text, size, bold=False):
    if bold not in _FONTS:
        _FONTS[bold] = ImageFont.truetype(
            "C:/Windows/Fonts/arialbd.ttf" if bold else "C:/Windows/Fonts/arial.ttf", 1000)
    return _FONTS[bold].getlength(text) * size / 1000.0


# ---------------------------------------------------------------- palettes
# per stage: circle, box fill, box stroke, title text, sub text, number text
PAL = {
    "colour": [
        ("#2A1B32", "#EAE8EA", "#24172A", "#150E19", "#201526", "#FFFFFF"),
        ("#3D3165", "#ECEAF0", "#342A56", "#1E1832", "#2E254D", "#FFFFFF"),
        ("#3E4F94", "#ECEDF4", "#35437E", "#1F284A", "#2F3C70", "#FFFFFF"),
        ("#3572A1", "#EBF1F6", "#2D6189", "#1A3950", "#28577A", "#FFFFFF"),
        ("#3492A8", "#EBF4F6", "#2C7C8F", "#1A4954", "#286F80", "#FFFFFF"),
        ("#3EB4AD", "#ECF8F7", "#359993", "#1F5A56", "#2F8983", "#FFFFFF"),
        ("#6DD3AD", "#F0FBF7", "#5DB393", "#366A56", "#53A083", "#20303A"),
    ],
    "grey": [
        ("#353533", "#EBEBEB", "#2D2D2B", "#1A1A1A", "#282827", "#FFFFFF"),
        ("#454542", "#ECECEC", "#3B3B38", "#222221", "#343432", "#FFFFFF"),
        ("#555550", "#EEEEEE", "#484844", "#2A2A28", "#41413D", "#FFFFFF"),
        ("#65655F", "#F0F0EF", "#565651", "#323230", "#4D4D48", "#FFFFFF"),
        ("#75756E", "#F1F1F0", "#63635E", "#3A3A37", "#595954", "#FFFFFF"),
        ("#84847C", "#F3F3F2", "#707069", "#42423E", "#64645E", "#FFFFFF"),
        ("#93938A", "#F4F4F3", "#7D7D75", "#4A4A45", "#707069", "#FFFFFF"),
    ],
}
HEADER_FILL = "#2C2C2A"
ARROW_FILL = "#7C8A8E"

# ---------------------------------------------------------------- geometry (drawing units; the canvas is 740 wide)
X0, X1 = 15.0, 725.0          # the boxes span 15 to 725
GAP = {1: 0.0, 2: 20.0, 3: 16.0, 4: 16.0, 5: 11.0}   # gap between boxes in a row of n
TOP0 = 44.0                   # top of the first box
TRANS = 52.0                  # last box bottom to the next stage's first box top
ROWGAP = 8.0                  # between rows of one stage
BOTTOM_MARGIN = 22.0          # below the last box
ARROW_X = 370.0


def box_height(nsub):
    # title baseline +23, first sub-line +40, then +14 per line;
    # 56 high with one sub-line, 68 with two, 82 with three
    return 56.0 if nsub <= 1 else 54.0 + 14.0 * (nsub - 1)


# ---------------------------------------------------------------- content
# (stage title, [rows]); a row is a list of boxes (title, [sub-lines])
STAGES = [
    ("Data inputs", [
        [("Dental facilities", ["732 private", "34 public"]),
         ("Metro", ["83 stations", "6 lines"]),
         ("Bus", ["2,624 stops, 85 routes", "112 route directions"]),
         ("Timetables", ["departure times,", "Google Maps"]),
         ("Traffic speeds", ["hourly, citywide,", "TomTom Traffic Index"])],
        [("OpenStreetMap", ["roads and paths,", "metro tracks"]),
         ("Building footprints", ["Microsoft,", "2026 release"]),
         ("District map", ["Riyadh Region", "Municipality"]),
         ("Population", ["2022 census,", "by district"]),
         ("Satellite imagery", ["Esri and Google,", "for checks"])],
    ]),
    ("Network construction", [
        [("Directed road network", ["one-way rules; full network, no simplification"]),
         ("Walking network", ["pavements and crossings built from the street map"])],
        [("Metro network", ["rides along the mapped tracks;", "platforms, passages, entrances"]),
         ("Bus network", ["road distances between stops;", "standard bus stops on the kerb"]),
         ("Unified multimodal graph", ["metro, BRT and standard bus", "linked by measured transfer walks"])],
    ]),
    ("Origin sampling", [
        [("Random origins", ["10,000 uniform + 10,000 population-weighted",
                             "in building footprints, checked on satellite imagery"]),
         ("Facility targets", ["nearest, median and farthest (by directed drive)",
                               "and random (10 draws per origin), per sector"])],
    ]),
    ("Path finding", [
        [("Car", ["route preferred by road type"]),
         ("Metro-only", ["car- or walk-initiated"]),
         ("Multimodal", ["car- or walk-initiated"])],
        [("Least preference-weighted travel time",
          ["at each traffic speed, across the four start and end",
           # the pairs are joined by the printed figure's dash, written here as its character code
           "combinations: metro\u2013metro, metro\u2013bus, bus\u2013metro, bus\u2013bus"]),
         ("Route selection", ["paths within 10% of the least weighted time,",
                              "ranked by mode-mix priority; best mode by the same rule"])],
    ]),
    ("Travel-time model", [
        [("Walk", ["4 km/h: first and last mile,", "inside stations and transfers"]),
         ("Timetable wait", ["random arrival; each route direction's", "average over one week"]),
         ("In-vehicle time", ["kinematic metro and bus;", "BRT 100 km/h in its own lane;",
                              "0.5-minute dwell at each stop passed"])],
    ]),
    ("Sensitivity analyses and validation", [
        [("Traffic-speed sweep", ["5 to 80 km/h in steps of 0.25 km/h",
                                  "(main analysis); reference speeds",
                                  "24.8 and 37.8 km/h"]),
         ("Travel times through the week", ["every trip timed in each of the 17 hours",
                                            "from 6 am to 11 pm, every day, with that",
                                            "hour's road speed, waits and crowding"]),
         ("Restrictions and shortest drives", ["trips within a short walk, or",
                                               "quicker on foot, set aside in turn;",
                                               "every drive on its shortest route"])],
        [("Modelling assumption sweeps, varied in turn and jointly",
          ["six travel-time assumptions: walking speed, waits by hour, crowding, stop time, "
           "cars in the red-painted bus lanes, parking search",
           "five route-choice settings: walking weight, change penalty, preference weights, "
           "selection tolerance, priority ranking"])],
        [("Google Maps validation",
          ["distances by car and on foot for 1,000 random homes per sample, and between every facility "
           "and its nearest stop and station;",
           "all transfer walks, bus segments and metro segments"])],
    ]),
    ("Outputs", [
        [("Spatial accessibility", ["distances, route availability, path composition, best mode"]),
         ("Travel time and competitiveness", ["% faster, break-even, time saved"])],
    ]),
]


# ---------------------------------------------------------------- layout
def f1(v):
    return f"{v:.1f}"


def layout():
    stages = []
    top = TOP0
    for si, (stitle, rows) in enumerate(STAGES):
        st = {"index": si + 1, "title": stitle, "top": top, "cy": top - 14.0, "rows": []}
        y = top
        for row in rows:
            n = len(row)
            gap = GAP[n]
            w = (X1 - X0 - gap * (n - 1)) / n
            h = max(box_height(len(subs)) for _, subs in row)
            boxes = []
            for bi, (btitle, subs) in enumerate(row):
                x = X0 + bi * (w + gap)
                boxes.append({"x": x, "y": y, "w": w, "h": h, "title": btitle, "subs": subs, "gap": gap})
            st["rows"].append(boxes)
            y += h + ROWGAP
        st["bottom"] = y - ROWGAP
        stages.append(st)
        top = st["bottom"] + TRANS
    height = stages[-1]["bottom"] + BOTTOM_MARGIN
    return stages, height


def svg(stages, height, pal):
    out = []
    out.append(f'<svg xmlns="http://www.w3.org/2000/svg" width="740" viewBox="0 0 740 {height:g}" role="img" '
               f'font-family="Arial, Helvetica, sans-serif">')
    out.append('<title>Simulation workflow</title><desc>Seven-stage pipeline from data inputs to outputs, '
               'with sensitivity analyses and Google Maps validation.</desc>')
    out.append('<defs><marker id="arr" markerWidth="12" markerHeight="12" refX="7.5" refY="4" orient="auto" '
               f'markerUnits="userSpaceOnUse"><path d="M0,0 L8,4 L0,8 Z" fill="{ARROW_FILL}"/></marker></defs>')
    out.append(f'<rect x="0" y="0" width="740" height="{height:g}" fill="#ffffff"/>')
    for k, st in enumerate(stages):
        circ, fill, stroke, tcol, scol, ncol = pal[k]
        hcol = HEADER_FILL
        cy = st["cy"]
        if k > 0:
            prev = stages[k - 1]
            out.append(f'<line x1="{f1(ARROW_X)}" y1="{prev["bottom"] + 5:g}" x2="{f1(ARROW_X)}" y2="{cy + 8:g}" '
                       f'stroke="{ARROW_FILL}" stroke-width="2.2" marker-end="url(#arr)"/>')
        out.append(f'<circle cx="29" cy="{cy:g}" r="13" fill="{circ}"/>')
        out.append(f'<text x="29" y="{cy + 5:g}" text-anchor="middle" font-size="14" font-weight="700" '
                   f'fill="{ncol}">{st["index"]}</text>')
        out.append(f'<text x="51" y="{cy + 5.5:g}" font-size="16" font-weight="700" fill="{hcol}">'
                   f'{html.escape(st["title"], quote=False)}</text>')
        for row in st["rows"]:
            for b in row:
                cx = b["x"] + b["w"] / 2
                out.append(f'<rect x="{f1(b["x"])}" y="{b["y"]:g}" width="{f1(b["w"])}" height="{b["h"]:g}" rx="8" '
                           f'fill="{fill}" stroke="{stroke}" stroke-width="1.4"/>')
                out.append(f'<text x="{f1(cx)}" y="{b["y"] + 23:g}" text-anchor="middle" font-size="13.5" '
                           f'font-weight="700" fill="{tcol}">{html.escape(b["title"], quote=False)}</text>')
                for i, s in enumerate(b["subs"]):
                    out.append(f'<text x="{f1(cx)}" y="{b["y"] + 40 + 14 * i:g}" text-anchor="middle" font-size="12" '
                               f'fill="{scol}">{html.escape(s, quote=False)}</text>')
    out.append('</svg>')
    return "\n".join(out) + "\n"


def report(stages, height):
    # how much room each label leaves in its box (Arial metrics, no kerning); a check that every label fits
    worst = []
    for st in stages:
        hw = text_width(st["title"], 16, True)
        hend = 51 + hw
        flag = "" if hend <= ARROW_X - 8 else "  <-- reaches the arrow"
        print(f'Stage {st["index"]} "{st["title"]}": header ends at x = {hend:.1f}{flag}')
        for row in st["rows"]:
            for b in row:
                lines = [(b["title"], 13.5, True)] + [(s, 12, False) for s in b["subs"]]
                for text, size, bold in lines:
                    m = (b["w"] - text_width(text, size, bold)) / 2
                    worst.append((m, text))
                    if m < 8:
                        print(f'   margin {m:5.1f} px  box w {b["w"]:.1f}  "{text}"')
    worst.sort()
    print("Smallest side margins (Arial metrics, no kerning):")
    for m, t in worst[:8]:
        print(f"   {m:5.1f}  {t}")
    print(f"viewBox height: {height:g}")


if __name__ == "__main__":
    stages, height = layout()
    report(stages, height)
    for name, key in (("figure1_workflow.svg", "colour"), ("figure1_workflow_grey.svg", "grey")):
        with open(outp("figure1", name), "w", encoding="utf-8", newline="\n") as fh:
            fh.write(svg(stages, height, PAL[key]))
        print("written:", os.path.join("figure1", name))
