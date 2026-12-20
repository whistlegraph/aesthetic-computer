# /// script
# requires-python = ">=3.10"
# dependencies = ["fonttools==4.65.0", "brotli"]
# ///
# 🔤 Writes GNU Unifont's printable ASCII as a web font into the shared
# sign-in sheet (system/public/auth0/card.css), from the same rows a Rax
# screen draws its sign-in code with (unifont-font.mjs), so the phone and
# the screen show one set of pixels. Each run of lit pixels is one square
# outline, so it is exact at 16px and every whole multiple.
#   uv run rax/bin/unifont-webfont.py          (--check: is the sheet current?)
import base64, io, re, sys
from pathlib import Path
from fontTools.fontBuilder import FontBuilder
from fontTools.misc.timeTools import timestampFromString
from fontTools.pens.ttGlyphPen import TTGlyphPen

root = Path(__file__).resolve().parents[2]
source = (root / "roblox/shared/Unifont.luau").read_text()
sheet = root / "system/public/auth0/card.css"
FAMILY = "AC Unifont Code"
PX, WIDE, TALL, BASELINE = 64, 8, 16, 14  # (font units a pixel; the baseline's row from the top)


def rows_of(code):
    found = re.search(rf"^{code:04X}:([0-9A-F]{{32}})$", source, re.M)
    if not found:
        raise SystemExit(f"no 8x16 glyph for {code}")
    return [int(found[1][r * 2 : r * 2 + 2], 16) for r in range(TALL)]


# Runs of lit pixels in a row, joined down the rows while they stay the same.
def boxes(rows):
    done, open_ = [], {}
    for r, bits in enumerate(rows + [0]):
        runs, c = set(), 0
        while c < WIDE:
            if bits & (0x80 >> c):
                start = c
                while c < WIDE and bits & (0x80 >> c):
                    c += 1
                runs.add((start, c))
            else:
                c += 1
        for run in [k for k in open_ if k not in runs]:
            done.append((*run, open_.pop(run), r))
        for run in runs:
            open_.setdefault(run, r)
    return sorted(done, key=lambda b: (b[2], b[0]))


def glyph(rects):
    pen = TTGlyphPen(None)
    for x0, x1, top, bottom in rects:
        y1, y0 = (BASELINE - top) * PX, (BASELINE - bottom) * PX
        pen.moveTo((x0 * PX, y0))  # (clockwise, as TrueType fills)
        pen.lineTo((x0 * PX, y1))
        pen.lineTo((x1 * PX, y1))
        pen.lineTo((x1 * PX, y0))
        pen.closePath()
    return pen.glyph()


codes = range(0x20, 0x7F)
names = {code: f"u{code:04X}" for code in codes}
order = [".notdef", *names.values()]
box = [(1, 7, 4, 5), (1, 7, 13, 14), (1, 2, 5, 13), (6, 7, 5, 13)]  # (a hollow box for anything else)
glyphs = {".notdef": glyph(box), **{names[c]: glyph(boxes(rows_of(c))) for c in codes}}

fb = FontBuilder(WIDE * 2 * PX, isTTF=True)
fb.setupGlyphOrder(order)
fb.setupCharacterMap(names)
fb.setupGlyf(glyphs)
fb.setupHorizontalMetrics({name: (WIDE * PX, fb.font["glyf"][name].xMin if fb.font["glyf"][name].numberOfContours else 0) for name in order})
up, down = BASELINE * PX, (TALL - BASELINE) * PX
fb.setupHorizontalHeader(ascent=up, descent=-down, lineGap=0)
fb.setupNameTable({
    "familyName": FAMILY, "styleName": "Regular", "uniqueFontIdentifier": FAMILY + " 17.0.05",
    "fullName": FAMILY, "psName": "ACUnifontCode-Regular", "version": "Version 17.0.05",
    "copyright": "Copyright Unifont contributors. Printable ASCII of GNU Unifont 17.0.05, set as square outlines by Aesthetic Computer.",
    "licenseDescription": "SIL Open Font License 1.1", "licenseInfoURL": "https://openfontlicense.org",
})
fb.setupOS2(sTypoAscender=up, sTypoDescender=-down, sTypoLineGap=0, usWinAscent=up, usWinDescent=down,
            xAvgCharWidth=WIDE * PX, sxHeight=8 * PX, sCapHeight=10 * PX, achVendID="AC  ", fsSelection=0x40)
fb.setupPost(isFixedPitch=1)
fb.font["head"].created = fb.font["head"].modified = timestampFromString("Sat Dec 19 00:00:00 2026")  # (the same bytes every run)
fb.font.recalcTimestamp = False
fb.font.flavor = "woff2"
out = io.BytesIO()
fb.save(out)
data = base64.b64encode(out.getvalue()).decode()

face = f'@font-face {{ font-family: "{FAMILY}"; src: url(data:font/woff2;base64,{data}) format("woff2"); }}'
css = sheet.read_text()
made = re.sub(r'@font-face \{ font-family: "AC Unifont Code";[^\n]*', lambda _: face, css)
if face not in made:
    raise SystemExit("card.css has no AC Unifont Code @font-face line to fill")
if "--check" in sys.argv:
    sys.exit(0 if made == css else "card.css is stale: uv run rax/bin/unifont-webfont.py")
sheet.write_text(made)
print(len(order) - 1, "glyphs,", len(out.getvalue()), "bytes of woff2")
