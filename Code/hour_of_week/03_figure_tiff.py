# 03_figure_tiff.py: Supplementary Appendix Figure 23 at print size, from the drawing 02_figure.py writes.
#   Renders the SVG with Chrome, headless, at 4 pixels a drawing unit; trims the white border; and scales the figure (LANCZOS) to the
#   size the appendix prints it: the largest that fits a box 7.9 in wide and 9.75 in tall, at 300 dpi. Reports the printed size and the
#   text sizes as printed, from the SVG's font sizes.
# Inputs: outputs/figures/Supplementary Appendix Figure 23 (drawing).svg (or --svg <file>); Google Chrome (the environment variable
#   CDOE_CHROME, else its usual place on Windows, else chrome or google-chrome on the PATH).
# Writes outputs/figures/Supplementary Appendix Figure 23.tiff (RGB, LZW, 300 dpi: its size in inches is the printed size) and
#   outputs/figures/Supplementary Appendix Figure 23 (preview).png (the same at 127 pixels an inch, about the page at 100% zoom), or the
#   two files given with --tiff and --preview. The full-size PNG and the HTML wrapper are temporary (deleted at the end).
# Usage, from the repository's top folder: python Code/hour_of_week/03_figure_tiff.py [--svg <file>] [--tiff <file> --preview <file>]
#   (under a minute)
import os, re, shutil, subprocess, sys, tempfile
from PIL import Image, ImageChops

sys.path.insert(0, "Code")
from paths import md5_8 as md5, need, outp  # noqa: E402

ARGS = sys.argv[1:]


def opt(k, d):
    return ARGS[ARGS.index(k) + 1] if k in ARGS else d


SVG = need(opt("--svg", None) or outp("figures", "Supplementary Appendix Figure 23 (drawing).svg"))
TIFF = opt("--tiff", None) or outp("figures", "Supplementary Appendix Figure 23.tiff")
PREVIEW = opt("--preview", None) or outp("figures", "Supplementary Appendix Figure 23 (preview).png")
CHROME = os.environ.get("CDOE_CHROME") or next((c for c in (r"C:\Program Files\Google\Chrome\Application\chrome.exe", shutil.which("chrome"),
                                                             shutil.which("google-chrome")) if c and os.path.exists(c)), None)
assert CHROME, "Google Chrome is needed to render the drawing: set CDOE_CHROME to its program"
SC = 4                          # render: px per drawing unit
BOX_W, BOX_H, DPI = 7.9, 9.75, 300
Image.MAX_IMAGE_PIXELS = None

s = open(SVG, encoding="utf-8").read()
m = re.match(r'<svg xmlns="http://www.w3.org/2000/svg" width="(\d+)" height="(\d+)" viewBox="0 0 (\d+) (\d+)"', s)
assert m and m.group(1) == m.group(3) and m.group(2) == m.group(4), "not the drawing 02_figure.py writes"
W, H = int(m.group(1)), int(m.group(2))
WPX, HPX = W * SC, H * SC
s = s.replace(f'width="{W}" height="{H}"', f'width="{WPX}" height="{HPX}"', 1)
tmp = tempfile.mkdtemp(prefix="figure23_")
page = os.path.join(tmp, "figure23_page.html")
with open(page, "w", encoding="utf-8") as f:
    f.write('<!DOCTYPE html><html><head><meta charset="utf-8"><style>html,body{margin:0;padding:0;background:#fff;overflow:hidden}'
            'svg{display:block}</style></head><body>' + s + "</body></html>")
png = os.path.join(tmp, "figure23_full.png")
cmd = [CHROME, "--headless=new", "--disable-gpu", "--hide-scrollbars", "--no-first-run", "--no-default-browser-check",
       f"--user-data-dir={os.path.join(tmp, 'profile')}", "--force-device-scale-factor=1", f"--window-size={WPX},{HPX}",
       f"--screenshot={png}", "file:///" + page.replace(os.sep, "/")]
r = subprocess.run(cmd, capture_output=True, text=True, timeout=240)
assert os.path.exists(png), "Chrome wrote no screenshot: " + (r.stderr or "")[-400:]
im = Image.open(png).convert("RGB")
assert im.size == (WPX, HPX), f"the screenshot is {im.size}, not {WPX} x {HPX}"
bb = ImageChops.difference(im, Image.new("RGB", im.size, (255, 255, 255))).getbbox()   # the ink: the white border trimmed
fig = im.crop(bb)
k = min(BOX_W * DPI / fig.size[0], BOX_H * DPI / fig.size[1])   # fitted to the box, same shape
OW, OH = round(fig.size[0] * k), round(fig.size[1] * k)
out = fig.resize((OW, OH), Image.LANCZOS)
out.save(TIFF, compression="tiff_lzw", dpi=(DPI, DPI))
out.resize((round(OW * 127 / DPI), round(OH * 127 / DPI)), Image.LANCZOS).save(PREVIEW)
shutil.rmtree(tmp, ignore_errors=True)   # the HTML wrapper, the full-size PNG and Chrome's throwaway profile
t = Image.open(TIFF)
pt_unit = SC * k / DPI * 72   # printed points per drawing unit
sizes = sorted({float(v) for v in re.findall(r'<text [^>]*font-size="([\d.]+)"', s)})
print(f"{os.path.basename(SVG)} {md5(SVG)} ({W} x {H} units; ink {bb[0] / SC:.1f} to {bb[2] / SC:.1f} across, {bb[1] / SC:.1f} to {bb[3] / SC:.1f} down)")
print(f"  -> {os.path.basename(TIFF)}: {t.size[0]} x {t.size[1]} px, {t.info.get('dpi')} dpi, {t.mode}, {t.info.get('compression')}, "
      f"{t.size[0] / DPI:.2f} x {t.size[1] / DPI:.2f} in (the box {BOX_W} x {BOX_H} in; {'width' if OW >= BOX_W * DPI - 1 else 'height'} limits), MD5 {md5(TIFF)}")
print(f"  -> {os.path.basename(PREVIEW)}: {Image.open(PREVIEW).size}, MD5 {md5(PREVIEW)}")
print(f"  printed scale {pt_unit:.4f} pt a unit; text sizes as printed (pt): " + ", ".join(f"{v:g} -> {v * pt_unit:.2f}" for v in sizes))
