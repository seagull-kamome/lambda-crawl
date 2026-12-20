"""screen2png.py OUT.png A.ans [B.ans ...]: draw whole 80x24 captures, one
under the other, to look at the colours and layout of the panels and
messages as well as the view.  A cell is 8 x 16 pixels: its background,
the two halves of a half block, or a blot of the text colour where a
character stands (no font, so no glyphs).  Pure Python (zlib + struct)."""
import re, struct, sys, unicodedata, zlib

COLS, ROWS, CW, CH = 80, 24, 8, 16
LEVELS = [0, 95, 135, 175, 215, 255]
P256 = [(0, 0, 0), (128, 0, 0), (0, 128, 0), (128, 128, 0), (0, 0, 128), (128, 0, 128), (0, 128, 128), (192, 192, 192),
        (128, 128, 128), (255, 0, 0), (0, 255, 0), (255, 255, 0), (0, 0, 255), (255, 0, 255), (0, 255, 255), (255, 255, 255)]
P256 += [(LEVELS[r], LEVELS[g], LEVELS[b]) for r in range(6) for g in range(6) for b in range(6)]
P256 += [(8 + 10 * i,) * 3 for i in range(24)]
FG, BG = (200, 200, 200), (0, 0, 0)


def parse(path):
    """Rows of cells (char, fg, bg, bold, dim); a wide character fills two."""
    rows = []
    for line in open(path, encoding='utf-8', errors='replace').read().split('\n')[:ROWS]:
        fg, bg, bold, dim = FG, BG, False, False
        row = []
        for m in re.finditer(r'\x1b\[([0-9;]*)m|(.)', line):
            if m.group(1) is not None:
                ps = [int(p) if p else 0 for p in m.group(1).split(';')] or [0]
                i = 0
                while i < len(ps):
                    p = ps[i]
                    if p in (38, 48) and i + 1 < len(ps) and ps[i + 1] == 2:
                        c = tuple(ps[i + 2:i + 5]); i += 5
                    elif p in (38, 48) and i + 1 < len(ps) and ps[i + 1] == 5:
                        c = P256[ps[i + 2]]; i += 3
                    else:
                        if p == 0:
                            fg, bg, bold, dim = FG, BG, False, False
                        elif p == 1:
                            bold = True
                        elif p == 2:
                            dim = True
                        elif p == 39:
                            fg = FG
                        elif p == 49:
                            bg = BG
                        i += 1
                        continue
                    if p == 38:
                        fg = c
                    else:
                        bg = c
                continue
            ch = m.group(2)
            cell = (ch, fg, bg, bold, dim)
            row.append(cell)
            if unicodedata.east_asian_width(ch) in ('W', 'F'):
                row.append((' ', fg, bg, False, False))
        rows.append((row + [(' ', FG, BG, False, False)] * COLS)[:COLS])
    while len(rows) < ROWS:
        rows.append([(' ', FG, BG, False, False)] * COLS)
    return rows


def pixels(rows):
    out = []
    for row in rows:
        lines = [[] for _ in range(CH)]
        for ch, fg, bg, bold, dim in row:
            if dim:
                fg = tuple(v * 6 // 10 for v in fg)
            if bold:
                fg = tuple(min(255, v + 30) for v in fg)
            for py in range(CH):
                for px in range(CW):
                    if ch == '▀':
                        c = fg if py < CH // 2 else bg
                    elif ch not in ' ' and 2 <= px < CW - 1 and 4 <= py < CH - 3:
                        c = fg
                    else:
                        c = bg
                    lines[py].append(c)
        out.extend(lines)
    return out


def png(path, img):
    h, w = len(img), len(img[0])
    raw = b''.join(b'\x00' + bytes(v for c in r for v in c) for r in img)

    def chunk(t, d):
        return struct.pack('>I', len(d)) + t + d + struct.pack('>I', zlib.crc32(t + d) & 0xffffffff)
    open(path, 'wb').write(b'\x89PNG\r\n\x1a\n' + chunk(b'IHDR', struct.pack('>IIBBBBB', w, h, 8, 2, 0, 0, 0))
                           + chunk(b'IDAT', zlib.compress(raw, 9)) + chunk(b'IEND', b''))


def main():
    img = []
    for i, p in enumerate(sys.argv[2:]):
        if i:
            img.extend([[(60, 60, 60)] * (COLS * CW)] * 4)
        img.extend(pixels(parse(p)))
    png(sys.argv[1], img)


main()
