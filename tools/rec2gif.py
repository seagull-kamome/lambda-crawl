"""rec2gif.py DIR OUT FONT [START [END]] : turn the screen grabs of tools/rec.sh
(DIR/<nanoseconds>.ans, tmux `capture-pane -e` output) into an animated GIF.
Identical grabs in a row become one frame that stays as long as they lasted.
FONT is a monospaced CJK font (e.g. NotoSansMonoCJK-VF.otf.ttc); block
elements (half blocks, HP bars) are drawn as rectangles, not glyphs.
START and END (seconds from the first grab) cut the recording.
Needs Pillow."""
import os, re, sys, unicodedata
from PIL import Image, ImageDraw, ImageFont

COLS, ROWS = 80, 24
CW, CH = 10, 20                 # cell size in pixels
FG, BG = (204, 204, 204), (12, 12, 16)
HOLD_LAST = 3000                # ms to keep the last frame
BASIC = [(0, 0, 0), (205, 49, 49), (13, 188, 121), (229, 229, 16),
         (36, 114, 200), (188, 63, 188), (17, 168, 205), (229, 229, 229),
         (102, 102, 102), (241, 76, 76), (35, 209, 139), (245, 245, 67),
         (59, 142, 234), (214, 112, 214), (41, 184, 219), (255, 255, 255)]


def xterm(n):
    if n < 16:
        return BASIC[n]
    if n < 232:
        n -= 16
        steps = [0, 95, 135, 175, 215, 255]
        return (steps[n // 36], steps[n // 6 % 6], steps[n % 6])
    v = 8 + (n - 232) * 10
    return (v, v, v)


def parse(text):
    """The screen as rows of (char, fg, bg) cells; a wide char takes two."""
    grid = []
    fg, bg, rev = FG, BG, False
    for line in text.split('\n')[:ROWS]:
        row = []
        i = 0
        while i < len(line):
            if line[i] == '\x1b':
                m = re.match(r'\x1b\[([0-9;]*)m', line[i:])
                if m:
                    ps = [int(x) if x else 0 for x in m.group(1).split(';')]
                    j = 0
                    while j < len(ps):
                        p = ps[j]
                        if p in (38, 48) and j + 1 < len(ps):
                            if ps[j + 1] == 2:
                                c = tuple(ps[j + 2:j + 5]); j += 5
                            else:
                                c = xterm(ps[j + 2]); j += 3
                            if p == 38: fg = c
                            else: bg = c
                            continue
                        if p == 0: fg, bg, rev = FG, BG, False
                        elif p == 7: rev = True
                        elif p == 27: rev = False
                        elif p == 39: fg = FG
                        elif p == 49: bg = BG
                        elif 30 <= p <= 37: fg = BASIC[p - 30]
                        elif 90 <= p <= 97: fg = BASIC[p - 82]
                        elif 40 <= p <= 47: bg = BASIC[p - 40]
                        elif 100 <= p <= 107: bg = BASIC[p - 92]
                        j += 1
                    i += len(m.group(0))
                else:
                    i += 1
                continue
            ch = line[i]
            f, b = (bg, fg) if rev else (fg, bg)
            row.append((ch, f, b))
            if unicodedata.east_asian_width(ch) in 'WF':
                row.append(('', f, b))
            i += 1
        grid.append(row)
    return grid


# Block elements: the part of the cell painted with the foreground, as
# fractions (x0, y0, x1, y1).
BLOCKS = {'▀': (0, 0, 1, .5), '▄': (0, .5, 1, 1), '█': (0, 0, 1, 1),
          '▌': (0, 0, .5, 1), '▐': (.5, 0, 1, 1)}
for k, ch in enumerate('▁▂▃▄▅▆▇'):
    BLOCKS[ch] = (0, 1 - (k + 1) / 8, 1, 1)


def render(grid, font):
    img = Image.new('RGB', (COLS * CW, ROWS * CH), BG)
    d = ImageDraw.Draw(img)
    # All backgrounds first: a wide character's glyph runs into the next
    # cell, whose background would otherwise paint over its right half.
    for y, row in enumerate(grid):
        for x, (ch, f, b) in enumerate(row[:COLS]):
            if b != BG:
                d.rectangle([x * CW, y * CH, x * CW + CW - 1, y * CH + CH - 1], fill=b)
    for y, row in enumerate(grid):
        for x, (ch, f, b) in enumerate(row[:COLS]):
            x0, y0 = x * CW, y * CH
            if ch in BLOCKS:
                a, t, c, u = BLOCKS[ch]
                d.rectangle([x0 + round(a * CW), y0 + round(t * CH),
                             x0 + round(c * CW) - 1, y0 + round(u * CH) - 1], fill=f)
            elif ch.strip():
                d.text((x0, y0 + CH // 2), ch, font=font, fill=f, anchor='lm')
    return img


def main():
    src, out, fontpath = sys.argv[1:4]
    start = float(sys.argv[4]) if len(sys.argv) > 4 else 0
    end = float(sys.argv[5]) if len(sys.argv) > 5 else 1e9
    font = ImageFont.truetype(fontpath, 17, index=0)
    names = sorted(f for f in os.listdir(src) if f.endswith('.ans'))
    t0 = int(names[0][:-4])
    shots = []                  # (ms since start, text), distinct in a row
    for f in names:
        t = (int(f[:-4]) - t0) / 1e6
        if not start * 1000 <= t <= end * 1000:
            continue
        text = open(os.path.join(src, f), encoding='utf-8').read()
        if not shots or shots[-1][1] != text:
            shots.append((t, text))
    frames, durations = [], []
    for k, (t, text) in enumerate(shots):
        nxt = shots[k + 1][0] if k + 1 < len(shots) else t + HOLD_LAST
        frames.append(render(parse(text), font))
        durations.append(max(20, round((nxt - t) / 10) * 10))
    frames[0].save(out, save_all=True, append_images=frames[1:],
                   duration=durations, loop=0, optimize=True, disposal=1)
    print('%d frames, %.1f s' % (len(frames), sum(durations) / 1000))


main()
