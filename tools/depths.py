"""The M15 dungeons, drawn with wall tiles ('#'), converted to the edge
grid of Core.Level.  A '#' tile becomes a closed-off cell; 'D' and 'L'
are floor tiles with a door or a lock on their west side (or north, or
whichever side has floor).  The tricks of M18 are floor tiles too: '%' a
spinner, '*' darkness, '&' a warp (to the cell WARPS gives) and '!' a chute
(to the same cell of the floor below).  In M19, 'M', 'F', 'Y' and 'O' are
doors that let through only men, women, the young or the old (like 'D'),
'f' is the fountain that changes a member's sex, 'y' the spring of youth and
'@' the room of time.  The bottom of the Spring has a second '<', up to
Selene.  Checks that every floor tile is
reachable from the up stair (through doors and locks, and carried by warps
and chutes), that every tile reached leads back to it, that each floor has
one '<', and that each '>' sits on the '<' of the floor below."""
import sys
from collections import deque

DUNGEONS = [
 ('Sewer', 'rock', [
  ["#############",
   "#<....#.....#",
   "#.###.#.###$#",
   "#...#...#...#",
   "###.#####.#.#",
   "#...^...#.#.#",
   "#.#####.#.#.#",
   "#.#$..D.#...#",
   "#.#####.###.#",
   "#.......#..>#",
   "#############"],
  ["#############",
   "#$..#.......#",
   "#.#.#.#####.#",
   "#.#...#...#.#",
   "#.#####.#.#.#",
   "#...^...#...#",
   "###.#####.###",
   "#...#$..D...#",
   "#.###.###.#.#",
   "#.......#.#<#",
   "#############"]]),
 ('Wreck', 'rock', [
  ["#############",
   "#.....#....<#",
   "#.###.#.###.#",
   "#.#$#...#...#",
   "#.#.#####.###",
   "#...#.^...#$#",
   "###.#.###.#.#",
   "#...D.#.....#",
   "#.#####.###.#",
   "#>......#...#",
   "#############"],
  ["#############",
   "#$....#.....#",
   "#####.#.###.#",
   "#.....#.#$#.#",
   "#.#####.#.#.#",
   "#.#...^...#.#",
   "#.#.#######.#",
   "#...#.....D.#",
   "###.#.###.#.#",
   "#<....#$....#",
   "#############"]]),
 ('Tomb', 'sandstone', [
  ["#############",
   "#$#.......#$#",
   "#.#.#####.#.#",
   "#.D.#.>.#.D.#",
   "#.#.#...#.#.#",
   "#.#.##.##.#.#",
   "#...^.....^.#",
   "###.#####.###",
   "#...#...#...#",
   "#.....<.....#",
   "#############"],
  ["#############",
   "#...........#",
   "#.####.####.#",
   "#.#...<...#.#",
   "#.#.#####.#.#",
   "#.#.#$..D.#.#",
   "#.#.#####.#.#",
   "#.#.......#.#",
   "#.####L####.#",
   "#....#$#....#",
   "#############"]]),
 ('IceCave', 'rock', [
  ["#############",
   "#.....#....>#",
   "#.###.#.###.#",
   "#.#.....#...#",
   "#.#.###.#.#.#",
   "#...#$#...#.#",
   "###.#.#####.#",
   "#^..#.......#",
   "#.#####.###.#",
   "#.....<.#$..#",
   "#############"],
  ["#############",
   "#$..#......<#",
   "#.#.#.#####.#",
   "#.#...#...#.#",
   "#.#####.#.#.#",
   "#.....#.#...#",
   "#####.#.#####",
   "#.....^.....#",
   "#.#########.#",
   "#.....D...#$#",
   "#############"]]),
 ('Mine', 'rock', [
  ["#############",
   "#<....#.....#",
   "####.##.###.#",
   "#....#..#$#.#",
   "#.####.##.#.#",
   "#......^....#",
   "#.##.######.#",
   "#.#$.#....#.#",
   "#.####.##.#.#",
   "#......#..#>#",
   "#############"],
  ["#############",
   "#$....#...#$#",
   "#.###.#.#.#.#",
   "#...#...#...#",
   "###.#####.###",
   "#.....^.....#",
   "#.###.#.###.#",
   "#.#$#.#.#...#",
   "#.#.#.#.#.#.#",
   "#...#...D.#<#",
   "#############"]]),
 ('Shrine', 'rock', [
  ["###############",
   "#.......#....$#",
   "#.#####.#.###.#",
   "#.#...#...#...#",
   "#.#.#.#####.###",
   "#...#.....^...#",
   "###.#####.###.#",
   "#...#...#...#.#",
   "#.###.#.#.#.#.#",
   "#.....#...#.#.#",
   "#.#########.#.#",
   "#<..........#>#",
   "###############"],
  ["###############",
   "#$#.........#$#",
   "#.#.#######.#.#",
   "#.............#",
   "#####.###.#####",
   "#.....#^#.....#",
   "#.#####.#####.#",
   "#.#.........#.#",
   "#.#.###D###.#.#",
   "#...#.$.$.#...#",
   "#####.....#.###",
   "#.....###....<#",
   "###############"]]),
 ('FrostKeep', 'rock', [
  ["###############",
   "#.....#>#.....#",
   "#.###.#.#.###.#",
   "#.#$#.#.#.#$#.#",
   "#.#.#...#.#.#.#",
   "#.#.#####.#D#.#",
   "#.....^..%....#",
   "###.#######.###",
   "#...#*****#...#",
   "#.###.#*#.###.#",
   "#.....#.#.....#",
   "#######<#######",
   "###############"],
  ["###############",
   "#$....#<#.....#",
   "#.###.#.#.###.#",
   "#...#.%.#...#.#",
   "###.#######.#.#",
   "#...#.....#.#.#",
   "#.###.#^#.#.#.#",
   "#.....#.#...#.#",
   "#######.#####.#",
   "#.******#...#.#",
   "#.#####.#.#.#.#",
   "#.....#...#..>#",
   "###############"],
  ["###############",
   "#.............#",
   "#.###########.#",
   "#.#$.......$#.#",
   "#.#.#######.#.#",
   "#.#.#.....#.#.#",
   "#.#.#.###.#.#.#",
   "#.#...#$#...#.#",
   "#.#.###L###.#.#",
   "#.............#",
   "#.###########.#",
   "#............<#",
   "###############"]]),
 ('Castle', 'rock', [
  ["###############",
   "#.....#.....#>#",
   "#.###.#.###.#.#",
   "#.#%....#.....#",
   "#.#.#####.#####",
   "#...#$..D.....#",
   "###.#####.###.#",
   "#.......#.#$#.#",
   "#.#####.#.#.#.#",
   "#.#...^...#...#",
   "#.#.#######.#.#",
   "#<..........#.#",
   "###############"],
  ["###############",
   "#$....#......<#",
   "#.###.#.#####.#",
   "#...#...#.....#",
   "###.#####.#####",
   "#.....^.....#$#",
   "#.#########.#.#",
   "#.#&......#.#.#",
   "#.#.#####.#.D.#",
   "#...#...#.....#",
   "#####.#.#####.#",
   "#>....#.......#",
   "###############"],
  ["###############",
   "#.....#.#.....#",
   "#.###.#.#.###.#",
   "#.#$#.....#$#.#",
   "#.#.#######.#.#",
   "#......%......#",
   "#######D#######",
   "#.....#.#.....#",
   "#.###.#.#.###.#",
   "#.#$#...#.#$#.#",
   "#.#.#####.#.#.#",
   "#<............#",
   "###############"]]),
 ('Volcano', 'sandstone', [
  ["###############",
   "#>....#.....#$#",
   "#####.#.###.#.#",
   "#.....#...#...#",
   "#.#######.#####",
   "#.#.....^.!...#",
   "#.#.###.#####.#",
   "#...#$#.....#.#",
   "#####.#####.#.#",
   "#.....#...#...#",
   "#.###.#.#.###.#",
   "#...#..<#.....#",
   "###############"],
  ["###############",
   "#<..#.......#$#",
   "###.#.#####.#.#",
   "#...#.#...#...#",
   "#.###.#.#.#####",
   "#.......#.....#",
   "#######.#####.#",
   "#.....^.....#.#",
   "#.#########.#.#",
   "#.#$.....!#.#.#",
   "#.######D##.#.#",
   "#...........#>#",
   "###############"],
  ["###############",
   "#$...........$#",
   "#.###########.#",
   "#....*****....#",
   "#######.#######",
   "#.....#.#.....#",
   "#.###.#.#.###.#",
   "#...#.....#...#",
   "###.###.###.###",
   "#$#...#.#...#$#",
   "#.###.#.#.###.#",
   "#.....#.#....<#",
   "###############"]]),
 ('Spring', 'rock', [
  ["###############",
   "#<....#.......#",
   "#####.#.#####.#",
   "#.....#.#...#.#",
   "#.#####.#.#.#.#",
   "#.#.....M.#...#",
   "#.#.#####.#####",
   "#...#f..#.....#",
   "###.#.#.#.#####",
   "#...#.#...#$###",
   "#.###.#####.###",
   "#.....F......>#",
   "###############"],
  ["###############",
   "#<..#.....#..$#",
   "#.#.#.###.#.#Y#",
   "#.#...#@#...#.#",
   "#.#####.#####.#",
   "#.....#.#.....#",
   "#####.#.#.#####",
   "#$..M.f.#.....#",
   "#####.#####.#.#",
   "#y..O.#.....#.#",
   "#&###.#.#####.#",
   "#.......#....<#",
   "###############"]]),
]

FLOOR = set('.<>$^DL%*&!MFYOfy@')
DOORS = 'DLMFYO'

# Floors with more than one up stair: (site, floor from 1) -> how many.
UPS = {('Spring', 2): 2}

# Where each warp leads, on its own floor: (site, floor from 1) -> {tile: tile}.
WARPS = {('Castle', 2): {(2, 6): (12, 0)},
         ('Spring', 2): {(0, 9): (4, 8)}}   # out of the elder's pocket


def strip(rows):
    return [r[1:-1] for r in rows[1:-1]]


def tile(t, x, y):
    if 0 <= y < len(t) and 0 <= x < len(t[0]):
        return t[y][x]
    return '#'


def door_side(t, x, y):
    for side, (dx, dy) in (('W', (-1, 0)), ('N', (0, -1)), ('E', (1, 0)), ('S', (0, 1))):
        if tile(t, x + dx, y + dy) in FLOOR:
            return side
    return None


def convert(rows):
    t = strip(rows)
    h, w = len(t), len(t[0])
    assert all(len(r) == w for r in t), rows
    g = [[' '] * (2 * w + 1) for _ in range(2 * h + 1)]
    for gy in range(2 * h + 1):
        for gx in range(2 * w + 1):
            if gx % 2 == 0 and gy % 2 == 0:
                g[gy][gx] = '+'
            elif gx % 2 == 1 and gy % 2 == 1:
                c = t[gy // 2][gx // 2]
                g[gy][gx] = c if c in '.<>$^%*&!fy@' else '.'
            elif gx % 2 == 0:  # between (x-1, y) and (x, y)
                x, y = gx // 2, gy // 2
                a, b = tile(t, x - 1, y), tile(t, x, y)
                if a not in FLOOR or b not in FLOOR:
                    g[gy][gx] = '|'
                elif b in DOORS and door_side(t, x, y) == 'W':
                    g[gy][gx] = b
                elif a in DOORS and door_side(t, x - 1, y) == 'E':
                    g[gy][gx] = a
                else:
                    g[gy][gx] = ' '
            else:  # between (x, y-1) and (x, y)
                x, y = gx // 2, gy // 2
                a, b = tile(t, x, y - 1), tile(t, x, y)
                if a not in FLOOR or b not in FLOOR:
                    g[gy][gx] = '-'
                elif b in DOORS and door_side(t, x, y) == 'N':
                    g[gy][gx] = b
                elif a in DOORS and door_side(t, x, y - 1) == 'S':
                    g[gy][gx] = a
                else:
                    g[gy][gx] = ' '
    return [''.join(r) for r in g]


def cells(rows, c):
    t = strip(rows)
    return [(x, y) for y, r in enumerate(t) for x, k in enumerate(r) if k == c]


def steps(t, warps, p):
    """Where one step from tile p leads: a warp carries on at once, a chute
    leaves the floor (None)."""
    x, y = p
    k = tile(t, x, y)
    if k == '&':
        return [warps[p]]
    if k == '!':
        return [None]
    out = []
    for dx, dy in ((1, 0), (-1, 0), (0, 1), (0, -1)):
        n = (x + dx, y + dy)
        if tile(t, *n) in FLOOR:
            out.append(n)
    return out


def reach(t, warps, start):
    seen = {start}
    q = deque([start])
    while q:
        for n in steps(t, warps, q.popleft()):
            if n is not None and n not in seen:
                seen.add(n)
                q.append(n)
    return seen


def check(name, rows, warps, nups=1):
    t = strip(rows)
    ups = cells(rows, '<')
    assert len(ups) == nups, (name, 'up stairs', ups)
    for w in cells(rows, '&'):
        assert w in warps and tile(t, *warps[w]) in FLOOR and tile(t, *warps[w]) not in '&!', (name, 'warp', w)
    seen = reach(t, warps, ups[0])
    lost = [(x, y) for y, r in enumerate(t) for x, k in enumerate(r) if k in FLOOR and (x, y) not in seen]
    assert not lost, (name, 'cut off', lost)
    for p in seen:
        if tile(t, *p) not in '&!':
            assert ups[0] in reach(t, warps, p), (name, 'no way back from', p)
    for y, r in enumerate(t):
        for x, k in enumerate(r):
            if k in DOORS:
                assert door_side(t, x, y), (name, 'door with no way', x, y)


def sexes(floors, entrances, exits):
    """The Spring with the party's make-up, men, women or mixed, and its age,
    young, middle or elder.  A door 'M' or 'F' passes only men or women, 'Y'
    and 'O' only the young or the elder; a fountain 'f' makes any make-up,
    the spring 'y' makes the party a step younger (growing older again is not
    counted on), warps carry the party on, and the stairs join the floors on
    the same cell.  From every state reached from an entrance, some way out
    must still let that party through, whatever its age."""
    ts = [strip(f) for f in floors]
    ws = [WARPS.get(('Spring', i + 1), {}) for i in range(len(floors))]
    def passes(k, who, age):
        return not ((k == 'M' and who != 'men') or (k == 'F' and who != 'women')
                    or (k == 'Y' and age != 'young') or (k == 'O' and age != 'elder'))
    def moves(st):
        i, (x, y), who, age = st
        out = []
        here = tile(ts[i], x, y)
        if here == 'f':
            out += [(i, (x, y), w, age) for w in ('men', 'women', 'mixed') if w != who]
        if here == 'y' and age != 'young':
            out.append((i, (x, y), who, 'middle' if age == 'elder' else 'young'))
        for dx, dy in ((1, 0), (-1, 0), (0, 1), (0, -1)):
            n = (x + dx, y + dy)
            k = tile(ts[i], *n)
            # a door tile's door is passed both on the way onto it and off it
            if k in FLOOR and passes(k, who, age) and passes(here, who, age):
                out.append((i, ws[i].get(n, n) if k == '&' else n, who, age))
        if here == '>' and i + 1 < len(ts):
            out.append((i + 1, (x, y), who, age))
        if here == '<' and i > 0 and tile(ts[i - 1], x, y) == '>':
            out.append((i - 1, (x, y), who, age))
        return out
    def reach(starts):
        seen = set(starts)
        q = deque(starts)
        while q:
            for n in moves(q.popleft()):
                if n not in seen:
                    seen.add(n)
                    q.append(n)
        return seen
    starts = [(i, c, who, age) for (i, c, who) in entrances for age in ('young', 'middle', 'elder')]
    for st in reach(starts):
        assert any(r[:3] in exits for r in reach([st])), ('Spring', 'trapped', st)

for site, look, floors in DUNGEONS:
    for i, f in enumerate(floors):
        check('%s B%d' % (site, i + 1), f, WARPS.get((site, i + 1), {}), UPS.get((site, i + 1), 1))
        for c in cells(f, '!'):
            assert i + 1 < len(floors) and tile(strip(floors[i + 1]), *c) in FLOOR and tile(strip(floors[i + 1]), *c) not in '&!', (site, i, 'chute', c)
        if i + 1 < len(floors):
            downs = cells(f, '>')
            assert len(downs) == 1 and downs[0] in cells(floors[i + 1], '<'), (site, i, downs, cells(floors[i + 1], '<'))
        else:
            assert not cells(f, '>'), (site, 'stairs down from the bottom')

spring = [fs for site, _, fs in DUNGEONS if site == 'Spring'][0]
garm_in = cells(spring[0], '<')[0]
selene_in = [c for c in cells(spring[1], '<') if c not in cells(spring[0], '>')][0]
# Garm lets in only men and Selene only women, on the way in and out.
ways = [(0, garm_in, 'men'), (1, selene_in, 'women')]
sexes(spring, ways, ways)

if '--idr' in sys.argv:
    out = []
    for site, look, floors in DUNGEONS:
        for i, f in enumerate(floors):
            v = site[0].lower() + site[1:] + str(i + 1)
            out.append('||| %s, floor %d.\nexport\n%s : List String\n%s =\n%s\n' % (
                site, i + 1, v, v, '\n'.join('  %s "%s"' % ('[' if j == 0 else ',', r) for j, r in enumerate(convert(f))) + '\n  ]'))
    print('\n'.join(out))
elif '--warps' in sys.argv:
    # The warps and chutes as Idris: ((map, cell), (map, cell)), maps from 13;
    # Garm and Selene (34, 35) come before the Spring.
    out, m = [], 13
    for site, look, floors in DUNGEONS:
        if site == 'Spring':
            m += 2
        for i, f in enumerate(floors):
            for (x, y), (x2, y2) in sorted(WARPS.get((site, i + 1), {}).items()):
                out.append('((%d, MkPos %d %d), (%d, MkPos %d %d))' % (m, x, y, m, x2, y2))
            for x, y in cells(f, '!'):
                out.append('((%d, MkPos %d %d), (%d, MkPos %d %d))' % (m, x, y, m + 1, x, y))
            m += 1
    print('  [ ' + '\n  , '.join(out) + '\n  ]')
elif '--chests' in sys.argv:
    for site, look, floors in DUNGEONS:
        for i, f in enumerate(floors):
            print(site, i + 1, 'chests', cells(f, '$'), 'plain', len(cells(f, '.')))
else:
    print('depths ok:', sum(len(f) for _, _, f in DUNGEONS), 'floors')
