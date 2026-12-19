"""ans2png.py OUT.png A.ans [B.ans ...]: draw the first-person view (the
first 48 columns and 20 rows of half blocks) of each capture side by side,
scaled up, so pictures can be looked at.  Pure Python (zlib + struct)."""
import re, struct, sys, zlib

COLS, ROWS, SCALE = 48, 20, 6
LEVELS = [0, 95, 135, 175, 215, 255]
P256 = [(0, 0, 0), (128, 0, 0), (0, 128, 0), (128, 128, 0), (0, 0, 128), (128, 0, 128), (0, 128, 128), (192, 192, 192),
        (128, 128, 128), (255, 0, 0), (0, 255, 0), (255, 255, 0), (0, 0, 255), (255, 0, 255), (0, 255, 255), (255, 255, 255)]
P256 += [(LEVELS[r], LEVELS[g], LEVELS[b]) for r in range(6) for g in range(6) for b in range(6)]
P256 += [(8 + 10 * i,) * 3 for i in range(24)]


def parse(path):
    """The view as rows of (top, bottom) colours."""
    grid = []
    for line in open(path, encoding='utf-8').read().split('\n')[:ROWS]:
        fg, bg = (0, 0, 0), (0, 0, 0)
        row = []
        for m in re.finditer(r'\x1b\[([0-9;]*)m|(.)', line):
            if m.group(1) is not None:
                ps = [int(p) if p else 0 for p in m.group(1).split(';')]
                i = 0
                while i < len(ps):
                    p = ps[i]
                    if p in (38, 48) and ps[i + 1] == 2:
                        c = tuple(ps[i + 2:i + 5]); i += 5
                    elif p in (38, 48) and ps[i + 1] == 5:
                        c = P256[ps[i + 2]]; i += 3
                    else:
                        if p == 0:
                            fg, bg = (0, 0, 0), (0, 0, 0)
                        i += 1
                        continue
                    if p == 38:
                        fg = c
                    else:
                        bg = c
            else:
                row.append((fg, bg) if m.group(2) == '▀' else (bg, bg))
                if len(row) == COLS:
                    break
        while len(row) < COLS:
            row.append(((0, 0, 0), (0, 0, 0)))
        grid.append(row)
    return grid


grids = [parse(p) for p in sys.argv[2:]]
magenta = [p for p, g in zip(sys.argv[2:], grids) if any((255, 0, 255) in cell for row in g for cell in row)]
if magenta:
    print('magenta (a palette character without a colour) in:', ' '.join(magenta))
gap = 4
W = len(grids) * (COLS * SCALE + gap)
H = ROWS * 2 * SCALE
raw = bytearray()
for py in range(H):
    raw.append(0)
    y = py // SCALE
    for g in grids:
        for px in range(COLS * SCALE):
            top, bot = g[y // 2][px // SCALE]
            raw += bytes(top if y % 2 == 0 else bot)
        raw += bytes((40, 40, 40)) * gap


def chunk(t, d):
    return struct.pack('>I', len(d)) + t + d + struct.pack('>I', zlib.crc32(t + d) & 0xffffffff)


open(sys.argv[1], 'wb').write(b'\x89PNG\r\n\x1a\n' + chunk(b'IHDR', struct.pack('>IIBBBBB', W, H, 8, 2, 0, 0, 0))
                              + chunk(b'IDAT', zlib.compress(bytes(raw), 9)) + chunk(b'IEND', b''))
