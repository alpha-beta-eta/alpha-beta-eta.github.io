"""Set the NewCM fonts' x-height to Latin Modern Math's (buggy) value.

LatinModernMath.otf declares sxHeight 431 with unitsPerEm 2048, so 1ex was
0.21em, half the real x-height. All ex-based spacing on the site (SMathML's
&space/&split, rowspacing "6ex", ...) was tuned against that value. NewCM
declares the true 0.431em, which doubled every such space. This script sets
sxHeight to 0.2104em so ex keeps its old size. It is idempotent.

Run from source/:  python patch_fonts.py
Requires: pip install fonttools brotli
"""
import pathlib
from fontTools.ttLib import TTFont

FONTS = pathlib.Path(__file__).resolve().parent.parent / "fonts"
TARGETS = ["NewCM10-Book.woff2", "NewCM10-Bold.woff2",
           "NewCMMath-Book.woff2", "NewCMMath-Bold.woff2"]
EX_IN_EM = 431 / 2048


def main():
    for name in TARGETS:
        path = FONTS / name
        font = TTFont(path)
        upm = font["head"].unitsPerEm
        old = font["OS/2"].sxHeight
        new = round(EX_IN_EM * upm)
        if old != new:
            font["OS/2"].sxHeight = new
            font.save(path)
        print(f"{name}: sxHeight {old} -> {new} (upm {upm})")


if __name__ == "__main__":
    main()
