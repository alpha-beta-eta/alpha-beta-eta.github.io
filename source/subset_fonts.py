"""Subset Source Han Serif (variable) to the characters the site uses.

Run from source/ after generating pages:  python subset_fonts.py
Keeps every character found in ../*.html and *.rkt, plus GB2312 level-1
hanzi and common punctuation, so most new writing needs no re-run.
Requires: pip install fonttools brotli
"""
import html
import pathlib
from fontTools import subset
from fontTools.ttLib import TTFont

HERE = pathlib.Path(__file__).resolve().parent
ROOT = HERE.parent
SRC = ROOT / "fonts" / "SourceHanSerifCN-VF.otf.woff2"
DST = ROOT / "fonts" / "SourceHanSerifCN-VF-subset.woff2"


def site_chars():
    chars = set()
    files = list(ROOT.glob("*.html")) + list(HERE.glob("*.rkt"))
    for p in files:
        chars.update(html.unescape(p.read_text(encoding="utf-8", errors="ignore")))
    return chars


def gb2312_level1():
    chars = set()
    for hi in range(0xB0, 0xD8):
        for lo in range(0xA1, 0xFF):
            try:
                chars.add(bytes([hi, lo]).decode("gb2312"))
            except UnicodeDecodeError:
                pass
    return chars


def extra_ranges():
    ranges = [(0x20, 0x7E), (0xA0, 0xFF), (0x2000, 0x206F),
              (0x3000, 0x303F), (0xFF00, 0xFFEF)]
    return {chr(c) for lo, hi in ranges for c in range(lo, hi + 1)}


def main():
    font = TTFont(SRC)
    covered = set(font.getBestCmap())
    wanted = {ord(c) for c in site_chars() | gb2312_level1() | extra_ranges()}
    unicodes = sorted(wanted & covered)

    options = subset.Options()
    options.flavor = "woff2"
    options.layout_features = ["*"]
    options.name_IDs = ["*"]
    options.notdef_outline = True
    subsetter = subset.Subsetter(options)
    subsetter.populate(unicodes=unicodes)
    subsetter.subset(font)
    font.flavor = "woff2"
    font.save(DST)
    print(f"{len(unicodes)} code points, "
          f"{SRC.stat().st_size // 1024} KiB -> {DST.stat().st_size // 1024} KiB")


if __name__ == "__main__":
    main()
