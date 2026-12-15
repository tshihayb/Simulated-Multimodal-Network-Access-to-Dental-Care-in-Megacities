# Figure 1 of the article (the study workflow), step 3: writes the article's file from the colour TIFF of step 2.
#
# The article's file was made from step 2's colour TIFF with Pillow: the same pixels without the transparency layer (which is
# fully opaque, so the picture does not change), written with LZW compression at 300 dpi. This step does the same, so with
# Pillow 12.2.0 its output is the article's file byte for byte: 1,702,400 bytes, MD5 7ddd6fe1be3ea09dea6ef48247c36931.
#
# Inputs:  figure1/Figure 1 (drawing).tiff in the output folder (step 2)
# Outputs: figure1/Figure 1.tiff in the output folder
# Run from the repository's top folder:  python Code/records/figure1/03_article_file.py   (a few seconds)
import hashlib
import os
import sys

from PIL import Image, ImageChops

sys.path.insert(0, "Code")
from paths import outp  # noqa: E402

src = outp("figure1", "Figure 1 (drawing).tiff")
dst = outp("figure1", "Figure 1.tiff")
im = Image.open(src)
assert im.mode == "RGBA" and im.getchannel("A").getextrema() == (255, 255), "step 2's colour TIFF should be RGBA and fully opaque"
rgb = im.convert("RGB")
rgb.save(dst, compression="tiff_lzw", dpi=(300, 300))
chk = Image.open(dst)
assert chk.mode == "RGB" and chk.size == im.size and tuple(round(v) for v in chk.info["dpi"]) == (300, 300)
assert ImageChops.difference(chk.convert("RGB"), rgb).getbbox() is None, "the pixels changed"
with open(dst, "rb") as fh:
    b = fh.read()
print("written:", os.path.join("figure1", "Figure 1.tiff"), f"({len(b):,} bytes, MD5 {hashlib.md5(b).hexdigest()[:8]}; the article's file: 1,702,400 bytes, 7ddd6fe1)")
