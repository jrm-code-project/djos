"""Host tool: makes the console's font and the smaller one of Win32 windows (DRIVERS.md 6, DECISIONS.md D188, D225).

Usage: python tools/mkfont.py 10x20.bdf unifont.hex Inconsolata.ttf
Writes font.lisp, the glyphs of codes 32..126 that every kernel carries in both sizes and a lambda, and
fonts/console.font (10x20) and fonts/window.font (8x16), the Basic Multilingual Plane, which the listener
disk's boot volume carries.  Needs Pillow and fontTools.  fonts/README.md says where the source fonts come
from and gives their licences.

The console's glyphs are those of 10x20.bdf, X.org's misc-fixed font, drawn by hand for this cell; a character
it lacks is GNU Unifont's, 8x16 or 16x16, in the middle of one cell or two and on the same baseline.  The
lambda is drawn here: misc-fixed's is easily taken for a partial differential.

The windows' glyphs are Inconsolata's: 16 px, one bit a pixel (threshold 100), baseline under row 12.  A glyph that
the cell would cut is moved by one row if it then fits.  One that still does not fit, one that is not
8 pixels wide (the combining marks) and any other character are GNU Unifont's.

A font file, little endian: "DJOSFNT2", or "DJOSFNT1" for the 8x16 one; u32 length of the file; u32 CRC-32 of
what follows; 256 u16, for each high byte of a code the number of its page, from 1, or 0; the pages, 256 u32
each: 0 for no glyph, else twice the glyph's offset in the file, plus 1 if it is two cells wide; the glyphs, a cell's
rows from the top, bit 7 of a byte leftmost, the left cell of a wide one before the right.  A row is one byte
in the 8x16 font and two in the 10x20 one, whose last six bits are 0.  The 10x20 font has Unifont's glyphs as they
are, 16 bytes a cell, bit 31 of their entries set; whoever draws one puts it in the middle: two rows down, and one
pixel to the right in a single cell, two in a pair, the right cell's part from that cell's edge.
"""
import os
import struct
import sys
import zlib
from fontTools.ttLib import TTFont
from PIL import Image, ImageDraw, ImageFont

ROOT = os.path.join(os.path.dirname(os.path.abspath(__file__)), "..")
SIZE, THRESHOLD, BASELINE, FIRST, LAST = 16, 100, 13, 32, 126
BOXES = range(0x2500, 0x25A0)              # drawn past the cell on purpose, to join their neighbours

CONSOLE_WIDTH, CONSOLE_HEIGHT, CONSOLE_ASCENT = 10, 20, 16
SMALL = 1 << 31                            # in an entry: the glyph has 16 bytes a cell in a font of larger ones
LAMBDA = 0x3BB
LAMBDA_ROWS = """
..........
..........
..........
.##.......
..##......
...##.....
...##.....
....##....
....##....
...####...
..##.##...
..##..##..
.##...##..
.##....##.
##.....##.
##.....##.
..........
..........
..........
..........
""".split()

def rows_bytes(rows):
    """The bytes of a 10x20 cell whose ROWS are integers, bit 9 leftmost."""
    assert len(rows) == CONSOLE_HEIGHT and all(0 <= row < 1 << CONSOLE_WIDTH for row in rows)
    return b"".join(struct.pack(">H", row << 6) for row in rows)

def bdf_glyphs(path):
    """Code -> 40 bytes, for each glyph of the 10x20 BDF font PATH."""
    glyphs, code, box, bitmap = {}, None, None, None
    with open(path, encoding="latin-1") as lines:
        for line in lines:
            word, *rest = line.split() or [""]
            if word == "ENCODING":
                code = int(rest[0])
            elif word == "BBX":
                box = tuple(map(int, rest))
            elif word == "BITMAP":
                bitmap = []
            elif word == "ENDCHAR":
                width, height, left, bottom = box
                top = CONSOLE_ASCENT - bottom - height
                assert left >= 0 and left + width <= CONSOLE_WIDTH and len(bitmap) == height
                rows = [0] * CONSOLE_HEIGHT
                for y, digits in enumerate(bitmap):
                    rows[top + y] = int(digits, 16) >> (4 * len(digits) - width) << (CONSOLE_WIDTH - left - width)
                glyphs[code], bitmap = rows_bytes(rows), None
            elif bitmap is not None:
                bitmap.append(word)
    return glyphs

def inconsolata_glyph(font, code):
    """The 16 bytes of CODE, or None if it does not fit the cell."""
    if abs(font.getlength(chr(code)) - 8) > 0.1:
        return None
    image = Image.new("L", (24, 48), 0)    # the cell is at 8, 16, with room around it
    ImageDraw.Draw(image).text((8, 16 + BASELINE), chr(code), font=font, fill=255, anchor="ls")
    lit = {(x - 8, y - 16) for x in range(24) for y in range(48) if image.getpixel((x, y)) >= THRESHOLD}
    if not all(0 <= x < 8 for x, _ in lit) and code not in BOXES:
        return None
    for shift in (0, 1, -1):
        if code in BOXES or all(0 <= y + shift < 16 for _, y in lit):
            return bytes(sum(0x80 >> x for x in range(8) if (x, y - shift) in lit) for y in range(16))
    return None

def unifont_glyphs(path):
    """Code -> 16 or 32 bytes, a wide glyph's left cell first."""
    glyphs = {}
    with open(path, encoding="ascii") as lines:
        for line in lines:
            code, bits = line.strip().split(":")
            data = bytes.fromhex(bits)
            glyphs[int(code, 16)] = data if len(data) == 16 else data[0::2] + data[1::2]
    return glyphs

def drawable(code):
    return FIRST <= code <= LAST or 0xA0 <= code < 0xD800 or 0xE000 <= code < 0xFFFE

def font_file(magic, glyphs, small):
    """The octets of a font file: MAGIC, then GLYPHS, code -> bytes, and SMALL, 16 bytes a cell, for the codes it lacks."""
    own, glyphs = glyphs, small | glyphs
    pages = sorted({code >> 8 for code in glyphs})
    index = [0] * 256
    for number, page in enumerate(pages):
        index[page] = number + 1
    start = 16 + 512 + 1024 * len(pages)
    entries, data, seen = [0] * (256 * len(pages)), bytearray(), {}
    for code in sorted(glyphs):
        glyph = glyphs[code]
        if glyph not in seen:
            seen[glyph] = start + len(data)
            data += glyph
        entries[256 * (index[code >> 8] - 1) + (code & 255)] = (2 * seen[glyph] + (code not in own and len(glyph) == 32)
                                                              + (SMALL if code not in own and magic != b"DJOSFNT1" else 0))
    body = struct.pack("<256H", *index) + struct.pack(f"<{len(entries)}I", *entries) + bytes(data)
    return magic + struct.pack("<2I", 16 + len(body), zlib.crc32(body)) + body

def lisp_bytes(data):
    return " ".join(f"#x{b:02X}" for b in data)

def lisp_glyphs(glyphs):
    """The lines of codes FIRST to LAST."""
    return "\n     ".join(f"{lisp_bytes(glyphs[code])} ; " + (chr(code) if chr(code) not in '\\|;"' else f"code {code}")
                          for code in range(FIRST, LAST + 1))

def lisp_font(console, window):
    return f''';;; -*- mode: lisp; -*-
;;; Generated by tools/mkfont.py from X.org's misc-fixed 10x20 (public domain) and Inconsolata (SIL Open Font
;;; License 1.1), see fonts/README.md; do not edit.
;;; The fonts every kernel carries (DRIVERS.md 6): the console's, 10x20, two bytes a row, and that of Win32
;;; windows, 8x16, a byte a row.  Top row first, bit 7 of a byte = leftmost pixel.

(defpackage "DJOS-FONT"
  (:use "COMMON-LISP")
  (:export "+FIRST-GLYPH+" "+LAST-GLYPH+" "*GLYPHS*" "*LAMBDA-GLYPH*" "*WINDOW-GLYPHS*"))

(in-package "DJOS-FONT")

(defconstant +first-glyph+ {FIRST})
(defconstant +last-glyph+ {LAST})

(defparameter *glyphs*
  (coerce
   '({lisp_glyphs(console)}
     )
   '(simple-array (unsigned-byte 8) (*)))
  "The console's glyphs +FIRST-GLYPH+ .. +LAST-GLYPH+, 40 bytes each.")

(defparameter *lambda-glyph*
  '({lisp_bytes(console[LAMBDA])})
  "The console's lower case lambda, which the runlight shows.")

(defparameter *window-glyphs*
  (coerce
   '({lisp_glyphs(window)}
     )
   '(simple-array (unsigned-byte 8) (*)))
  "The glyphs +FIRST-GLYPH+ .. +LAST-GLYPH+ of Win32 windows, 16 bytes each.")
'''

def write_font(name, magic, glyphs, small):
    data = font_file(magic, glyphs, small)
    with open(os.path.join(ROOT, "fonts", name), "wb") as out:
        out.write(data)
    print(f"{name}: {len(small | glyphs)} glyphs, {len(glyphs)} not Unifont's, {len(data)} bytes")

def main():
    bdf, hexfile, truetype = sys.argv[1:]
    unifont = {code: data for code, data in unifont_glyphs(hexfile).items() if drawable(code)}

    fixed = {code: data for code, data in bdf_glyphs(bdf).items() if drawable(code)}
    fixed[LAMBDA] = rows_bytes([int(row.replace(".", "0").replace("#", "1"), 2) for row in LAMBDA_ROWS])

    font = ImageFont.truetype(truetype, SIZE)
    covered = [code for code in TTFont(truetype).getBestCmap() if drawable(code)]
    drawn = {code: glyph for code in covered if (glyph := inconsolata_glyph(font, code))}

    for glyphs in fixed, drawn:
        assert all(code in glyphs for code in range(FIRST, LAST + 1)) and 0xFFFD in glyphs
    with open(os.path.join(ROOT, "font.lisp"), "w", encoding="ascii", newline="\n") as out:
        out.write(lisp_font(fixed, drawn))
    write_font("console.font", b"DJOSFNT2", fixed, unifont)
    write_font("window.font", b"DJOSFNT1", drawn, unifont)

if __name__ == "__main__":
    main()
