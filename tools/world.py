"""Build the 74x50 world: the old 20x14 world's inside at (+18, +12),
fifteen new regions around it, roads between the towns.  Prints the rows
and checks that every walkable cell can be reached from Linden."""
import random, sys
from collections import deque

W, H = 74, 50
R = random.Random(1414)
g = [['M'] * W for _ in range(H)]

OLD = [
    "MMMMMMMMMMMMMMMMMMMM",
    "MTTTTTTTTTT~~~~~~~~M",
    "MT,,,T,,1TT~=====~~M",
    "MT,T,T,TTTT~=~~~=~~M",
    "MT,T,,,T,,T~=~~~===M",
    "MT,TTT,,,T,~=~~~~~=M",
    "MT,,,,,T,,,~=====~=M",
    "MTTTTT,TTT.~=~~~~~=M",
    "Mh.....,.....=.....M",
    "Mh..H.....hh.......M",
    "M::::::..:::::::A::M",
    "M:AA:::A:::AA::2:A:M",
    "M::A:::::A:::::::::M",
    "MMMMMMMMMMMMMMMMMMMM",
]


def bounds(bx, by):
    return 1 + 18 * bx, 1 + 12 * by, 18 + 18 * bx, 12 + 12 * by


THEMES = {
    'snowpeak': ('w', [('P', .16), ('M', .14)]),
    'snow': ('w', [('P', .20), ('M', .03)]),
    'forest': (',', [('T', .32)]),
    'meadow': ('.', [('T', .07), ('h', .05)]),
    'lake': ('.', [('T', .06)]),
    'marsh': ('m', [('r', .18), ('~', .07)]),
    'desert': (':', [('A', .12)]),
    'dunes': (':', [('A', .22)]),
    'hills': ('.', [('M', .22), ('T', .05)]),
    'peaks': ('.', [('M', .38)]),
}
LAYOUT = [
    ['snowpeak', 'snow', 'snow', 'snowpeak'],
    ['forest', None, 'lake', 'meadow'],
    ['marsh', 'desert', 'desert', 'hills'],
    ['marsh', 'dunes', 'peaks', 'hills'],
]

for by in range(4):
    for bx in range(4):
        t = LAYOUT[by][bx]
        x0, y0, x1, y1 = bounds(bx, by)
        if t is None:
            for y in range(12):
                for x in range(18):
                    g[y0 + y][x0 + x] = OLD[y + 1][x + 1]
            continue
        ground, obs = THEMES[t]
        for y in range(y0, y1 + 1):
            for x in range(x0, x1 + 1):
                c = ground
                r = R.random()
                acc = 0
                for o, p in obs:
                    acc += p
                    if r < acc:
                        c = o
                        break
                g[y][x] = c


def put(x, y, c):
    g[y][x] = c


def ellipse(cx, cy, rx, ry, c, keep=()):
    for y in range(cy - ry, cy + ry + 1):
        for x in range(cx - rx, cx + rx + 1):
            if 0 < x < W - 1 and 0 < y < H - 1 and ((x - cx) / rx) ** 2 + ((y - cy) / ry) ** 2 <= 1:
                if g[y][x] not in keep:
                    g[y][x] = c


OLDBOX = bounds(1, 1)


def in_old(x, y):
    return OLDBOX[0] <= x <= OLDBOX[2] and OLDBOX[1] <= y <= OLDBOX[3]


# The old forest opens to the north: old (6,1) -> new (24,13).
put(24, 13, ',')

# The great lake to the east of the old lake, with Mare on its west shore.
ellipse(52, 18, 7, 4, '~')
ellipse(65, 15, 4, 3, '~')
# A river from the snow down into the lake.
for y in range(8, 15):
    put(57, y, '~')
# Sahal's oasis.
ellipse(48, 31, 2, 1, '~')
# A ridge between the snow and the middle lands, with passes cut by roads.
for x in range(1, W - 1):
    if not in_old(x, 12) and R.random() < .7:
        put(x, 12, 'M')
# The marsh's black pools.
ellipse(8, 36, 3, 2, '~')
# Karst's valley: peaks all around, a clear floor inside.
ellipse(64, 42, 5, 3, '.')

TOWNS = {'H': (22, 21), 'Q': (43, 18), 'R': (46, 30), 'U': (30, 5), 'V': (64, 42)}
# Gates of the old world stay; the new towns are placed now.
for c, (x, y) in TOWNS.items():
    if c != 'H':
        put(x, y, c)


def road(path):
    """Walk the corners of `path`, laying road; water gets a boardwalk.
    The old world's cells are left alone."""
    for (ax, ay), (bx_, by_) in zip(path, path[1:]):
        x, y = ax, ay
        while (x, y) != (bx_, by_):
            if x != bx_:
                x += 1 if bx_ > x else -1
            else:
                y += 1 if by_ > y else -1
            if in_old(x, y) or g[y][x] in TOWNS or g[y][x] in '123456789':
                continue
            g[y][x] = '=' if g[y][x] == '~' else '#'


# Linden's east road leaves the old world at (36,20) for Mare.
road([(36, 20), (40, 20), (40, 18), (43, 18)])
# Mare north-east round the lake and down to Karst.
road([(43, 18), (43, 24), (62, 24), (62, 38), (64, 38), (64, 42)])
# The south road from the old desert to Sahal and on to Karst.
road([(30, 24), (30, 27), (46, 27), (46, 30)])
road([(46, 30), (46, 34), (56, 34), (56, 40), (64, 40), (64, 42)])
# North from the old forest to Nord.
road([(24, 13), (24, 9), (30, 9), (30, 5)])
# West from Linden's hedges to the forest and marsh.
road([(19, 22), (10, 22), (10, 30), (6, 30)])

# Roads to the new dungeons, and their entrances: 3 the marsh shrine,
# 4 the frost keep, 5 the old castle, 6 the volcano.
road([(30, 5), (64, 5), (64, 4)])
road([(62, 28), (68, 28)])
road([(50, 34), (50, 44)])
put(5, 30, '3')
put(64, 4, '4')
put(68, 28, '5')
put(50, 45, '6')

# Borders.
for x in range(W):
    g[0][x] = g[H - 1][x] = 'M'
for y in range(H):
    g[y][0] = g[y][W - 1] = 'M'

WALK = set('.,=:H123456789QRUV#wm_istpE')
BLOCK_OF = {'w': 'P', ',': 'T', '.': 'T', 'm': 'r', ':': 'A', '#': 'T', '=': '~'}


def reach(start):
    seen = {start}
    q = deque([start])
    while q:
        x, y = q.popleft()
        for dx, dy in ((1, 0), (-1, 0), (0, 1), (0, -1)):
            nx, ny = x + dx, y + dy
            if (nx, ny) not in seen and g[ny][nx] in WALK:
                seen.add((nx, ny))
                q.append((nx, ny))
    return seen


seen = reach(TOWNS['H'])
# Close off pockets that cannot be reached (never inside the old world).
for y in range(H):
    for x in range(W):
        if g[y][x] in WALK and (x, y) not in seen:
            assert not in_old(x, y), ('old cell cut off', x, y)
            g[y][x] = BLOCK_OF.get(g[y][x], 'M')

for c, (x, y) in list(TOWNS.items()) + [('3', (5, 30)), ('4', (64, 4)), ('5', (68, 28)), ('6', (50, 45))]:
    assert g[y][x] == c and (x, y) in seen, c
rows = [''.join(r) for r in g]
for y in range(12):
    assert rows[13 + y][19:37] == OLD[y + 1][1:19] or y == 0, ('old changed', y)
if '--idr' in sys.argv:
    print('\n'.join('  %s "%s"' % ('[' if i == 0 else ',', r) for i, r in enumerate(rows)) + '\n  ]')
else:
    print('\n'.join(rows))
    print(len(seen), 'cells reached')
