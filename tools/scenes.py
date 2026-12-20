"""scenes.py BASE_SAVE OUTDIR: from a save (made by tools/rec.sh), write
saves for before/after captures of the first-person view: each dungeon's
first floor at its up stairs facing the longest open line, the world by
day, dusk and night, and Linden by day and night.  Encounters are off."""
import os, re, sys

SRC = ['src/LambdaCrawl/Core/Maps.idr', 'src/LambdaCrawl/Core/Depths.idr']
text = ''.join(open(p, encoding='utf-8').read() for p in SRC)


def rows(var):
    m = re.search(r'^%s\s*=\s*\n((?:\s*[\[,]\s*"[^"]*"\s*\n)+)' % var, text, re.M)
    assert m, var
    return re.findall(r'"([^"]*)"', m.group(1))


def start(var):
    rs = rows(var)
    for want in '<.':
        for y in range((len(rs) - 1) // 2):
            for x in range((len(rs[0]) - 1) // 2):
                if rs[2 * y + 1][2 * x + 1] == want:
                    return rs, x, y


DIRS = {'N': (0, -1), 'E': (1, 0), 'S': (0, 1), 'W': (-1, 0)}


def run(rs, x, y, d):
    dx, dy = DIRS[d]
    n = 0
    while True:
        ex, ey = 2 * x + 1 + dx, 2 * y + 1 + dy
        if not (0 <= ey < len(rs) and 0 <= ex < len(rs[ey])) or rs[ey][ex] != ' ':
            return n
        x, y, n = x + dx, y + dy, n + 1


SCENES = [  # name, floor, rows variable
    ('labyrinth', 0, 'floor1'), ('temple', 4, 'temple1'), ('sewer', 13, 'sewer1'),
    ('wreck', 15, 'wreck1'), ('tomb', 17, 'tomb1'), ('icecave', 19, 'iceCave1'),
    ('mine', 21, 'mine1'), ('shrine', 23, 'shrine1'), ('frostkeep', 25, 'frostKeep1'),
    ('castle', 28, 'castle1'), ('volcano', 31, 'volcano1'), ('spring', 36, 'spring1'),
    ('manor', 38, 'manor1'),
]

base = open(sys.argv[1]).read().split('\n')
out_dir = sys.argv[2]
os.makedirs(out_dir, exist_ok=True)


def write(name, floor, x, y, facing, clock=600):
    out = []
    for l in base:
        k = l.split(' ')[0]
        if k == 'floor': l = 'floor %d' % floor
        elif k == 'pos': l = 'pos %d %d' % (x, y)
        elif k == 'facing': l = 'facing ' + facing
        elif k == 'visited': l = 'visited %d,%d,%d' % (floor, x, y)
        elif k == 'clock': l = 'clock %d' % clock
        elif k == 'rate': l = 'rate 0'
        out.append(l)
        # a save older than the clock (version 15) has no clock line
        if k == 'day' and not any(b.startswith('clock ') for b in base):
            out.append('clock %d' % clock)
    open(os.path.join(out_dir, name + '.save'), 'w').write('\n'.join(out))


for name, floor, var in SCENES:
    rs, x, y = start(var)
    d = max(DIRS, key=lambda d: run(rs, x, y, d))
    write(name, floor, x, y, d)


def sight(rs, want, ahead):
    """A cell and facing from which `want` lies `ahead` open cells away."""
    h, w = (len(rs) - 1) // 2, (len(rs[0]) - 1) // 2
    for y in range(h):
        for x in range(w):
            if rs[2 * y + 1][2 * x + 1] not in '.<':
                continue
            for d, (dx, dy) in DIRS.items():
                if run(rs, x, y, d) >= ahead:
                    tx, ty = x + dx * ahead, y + dy * ahead
                    if rs[2 * ty + 1][2 * tx + 1] == want:
                        return x, y, d


for want, label in (('$', 'chest'), ('>', 'down'), ('<', 'up')):
    for name, floor, var in SCENES:
        hit = sight(rows(var), want, 2)
        near = sight(rows(var), want, 1)
        if hit and near:
            write('%s-%s' % (label, name), floor, *hit)
            write('%s1-%s' % (label, name), floor, *near)
            break
for name, clock in (('world-dawn', 390), ('world-day', 600), ('world-dusk', 1080), ('world-night', 1260)):
    write(name, 3, 30, 20, 'N', clock)
for name, clock in (('town-day', 600), ('town-night', 1260)):
    write(name, 6, 10, 14, 'N', clock)
for name, clock in (('road-day', 600), ('road-dusk', 1080)):
    write(name, 3, 43, 22, 'N', clock)
write('road-west', 3, 43, 21, 'W', 600)
