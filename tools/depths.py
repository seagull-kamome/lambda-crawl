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
 ('Manor', 'manor', [
  ["###############",
   "#<...gx.l#...$#",
   "#.###....GG.#.#",
   "#$###l..l#.##.#",
   "##########....#",
   "##...#...#.#.##",
   "##.#.#.#.#.#.##",
   "##.#...#...#.##",
   "##.#######.#.##",
   "##.....^...#.##",
   "######.#####.##",
   "#>.....#.....$#",
   "###############"],
  ["###############",
   "#$Q......#....#",
   "####.###.#.##.#",
   "#..#.#...#.#..#",
   "#.##.#.###.#.##",
   "#.#..#1.2#....#",
   "#.#.#....G.##.#",
   "#.#.##4.3#.#..#",
   "#.#.######.#.##",
   "#.#......#.#..#",
   "#.######.#.##.#",
   "#<.......#...>#",
   "###############"],
  ["###############",
   "#$D.....#.....#",
   "###.###.#####.#",
   "##.l..x.g..Q..#",
   "#############.#",
   "#$Q.........#.#",
   "##.#######.#..#",
   "##.#.....#.##K#",
   "##...###...#..#",
   "########.#.#.##",
   "##.......#...##",
   "##.#######...<#",
   "###############"]]),
 ('Jail', 'jail', [
  ["###############",
   "#<#############",
   "#g#############",
   "#.#############",
   "#.#############",
   "#.#####.....###",
   "#.#####.$...###",
   "#.#####.....###",
   "#.#######D#####",
   "#.#######.#####",
   "#.#######.#####",
   "#.l.......Gl.>#",
   "###############"],
  ["###############",
   "#l.G...########",
   "#..##$.########",
   "######.########",
   "##1.2#.########",
   "##.....Gx######",
   "##4.3###.######",
   "########.######",
   "########.######",
   "########.######",
   "########...Q..#",
   "#############<#",
   "###############"]]),
]

# The Clockwork Manor's wiring, by floor (from 1) and tile: what each lever
# flips, what the last of the floor's plates raises, what a shutter floor
# drops, and each riddle door's number and right answer.  Portcullises and
# doors are named by their tile; the edge is the one `door_side` gives.
MANOR = {
  1: {'levers': {(7, 0): [(4, 0), (8, 1)], (4, 2): [(9, 1)], (7, 2): [(4, 0), (9, 1)]},
      'plates': [], 'shutters': {(5, 0): [(4, 0)]}, 'riddles': {}},
  2: {'levers': {}, 'plates': [(8, 5)], 'shutters': {}, 'riddles': {(1, 0): (0, 1)}},
  3: {'levers': {(2, 2): [(7, 2)]}, 'plates': [], 'shutters': {(5, 2): [(7, 2)]},
      'riddles': {(10, 2): (1, 2), (1, 4): (2, 1)}},
}
COG = (2, (0, 0))     # floor (from 1) and tile of the chest with the brass cog

# Raul's jail: a lever in the cell, then plates and a shutter on B2; on B1
# two levers, the first trading one portcullis for the other.
JAIL = {
  1: {'levers': {(10, 10): [(9, 10), (0, 1)], (1, 10): [(0, 1)]}, 'plates': [], 'shutters': {}, 'riddles': {}},
  2: {'levers': {(0, 0): [(2, 0)]}, 'plates': [(6, 4)], 'shutters': {(7, 4): [(6, 4)]}, 'riddles': {(10, 9): (3, 2)}},
}

FLOOR = set('.<>$^DL%*&!MFYOfy@GgKQljx12345678')
DOORS = 'DLMFYOGgKQ'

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
                g[gy][gx] = c if c in '.<>$^%*&!fy@ljx12345678' else '.'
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

SIDES = {'W': (-1, 0), 'N': (0, -1), 'E': (1, 0), 'S': (0, 1)}


def door_between(t, a, b):
    """The door tile whose door lies between neighbouring tiles a and b."""
    for d, o in ((a, b), (b, a)):
        if tile(t, *d) in DOORS:
            dx, dy = SIDES[door_side(t, *d)]
            if (d[0] + dx, d[1] + dy) == o:
                return d
    return None


def manor_states(floors, wiring, cog, start_at=None):
    """Every state of the manor reached from its entrance, with the moves
    between them.  A state is the floor, the tile, the raised portcullises,
    how many plates of each floor are down (they go down in order) and the
    cog: 0 not found, 1 carried, 2 fitted.  A riddle door counts as open,
    since its answer can always be given; Return does not work inside."""
    ts = [strip(f) for f in floors]
    up0 = frozenset((i, (x, y)) for i, t in enumerate(ts) for y, r in enumerate(t) for x, k in enumerate(r) if k == 'g')
    nplates = [sum(1 for r in t for k in r if k in '1234') for t in ts]
    first = start_at or (0, cells(floors[0], '<')[0])
    start = (first[0], first[1], up0, tuple(0 for _ in ts), 0)

    def arrive(i, b, up, pressed, c):
        w = wiring[i + 1]
        k = tile(ts[i], *b)
        if b in w['shutters']:
            up = up - {(i, g) for g in w['shutters'][b]}
        if k in '1234':
            m, done = int(k), pressed[i]
            if m == done + 1:
                done = m
                if done == nplates[i]:
                    up = up | {(i, g) for g in w['plates']}
            elif m > done:
                done = 0
            pressed = pressed[:i] + (done,) + pressed[i + 1:]
        if cog is not None and (i + 1, b) == cog and c == 0:
            c = 1
        return (i, b, up, pressed, c)

    def moves(st):
        i, (x, y), up, pressed, c = st
        out = []
        for dx, dy in SIDES.values():
            b = (x + dx, y + dy)
            if tile(ts[i], *b) not in FLOOR:
                continue
            d = door_between(ts[i], (x, y), b)
            c2 = c
            if d is not None:
                k = tile(ts[i], *d)
                if k in 'Gg' and (i, d) not in up:
                    continue
                if k == 'K':
                    if c == 0:
                        continue
                    c2 = 2
                assert k in 'GgKQD', ('Manor', 'door', k)
            out.append(arrive(i, b, up, pressed, c2))
        here = tile(ts[i], x, y)
        lever = wiring[i + 1]['levers'].get((x, y))
        if lever is not None:
            out.append((i, (x, y), up ^ {(i, g) for g in lever}, pressed, c))
        if here == '>':
            out.append(arrive(i + 1, (x, y), up, pressed, c))
        if here == '<' and i > 0:
            out.append(arrive(i - 1, (x, y), up, pressed, c))
        return out

    seen, edges, q = {start}, {}, deque([start])
    while q:
        st = q.popleft()
        edges[st] = moves(st)
        for n in edges[st]:
            if n not in seen:
                seen.add(n)
                q.append(n)
    return start, seen, edges


def manor_check(floors, wiring, cog, start_at=None, treasure=True, name='Manor'):
    """From every state reached, the way out (the up stair of the first
    floor) can still be reached: one search backwards from the way out, not
    one per state.  Also, the treasure at the bottom can be reached.  The
    jail starts in its cell instead of at the way out, and has no treasure."""
    start, seen, edges = manor_states(floors, wiring, cog, start_at)
    back = {}
    for a, ns in edges.items():
        for n in ns:
            back.setdefault(n, []).append(a)
    exit0 = cells(floors[0], '<')[0]
    good = {st for st in seen if st[0] == 0 and st[1] == exit0}
    q = deque(good)
    while q:
        for a in back.get(q.popleft(), []):
            if a not in good:
                good.add(a)
                q.append(a)
    stuck = [st for st in seen if st not in good]
    assert not stuck, (name, 'trapped', len(stuck), sorted(stuck, key=lambda st: (st[0], st[1]))[0][:2])
    last = len(floors) - 1
    assert any(st[0] == 0 and st[1] == exit0 for st in seen), (name, 'no way out')
    if treasure:
        assert any(st[0] == last and st[1] == (0, 0) for st in seen), (name, 'treasure out of reach')
    return len(seen)


# The puzzle dungeons: the floors, the wiring, the first map number, the
# cog, where the party starts (None: at the way out) and whether there is a
# treasure at the bottom.
JAIL_CELL = (1, (1, 1))
PUZZLES = [('Manor', MANOR, 38, COG, None, True),
           ('Jail', JAIL, 42, None, JAIL_CELL, False)]
puzzle_size = 0
for site, wiring, base, cog, start_at, treasure in PUZZLES:
    floors = [fs for s, _, fs in DUNGEONS if s == site][0]
    for i, f in enumerate(floors):
        t = strip(f)
        w = wiring[i + 1]
        gates = [g for ls in list(w['levers'].values()) + list(w['shutters'].values()) for g in ls] + w['plates']
        assert all(tile(t, *g) in 'Gg' for g in gates), (site, i + 1, 'wired to no portcullis')
        assert all(tile(t, *l) == 'l' for l in w['levers']), (site, i + 1, 'lever')
        assert all(tile(t, *x) == 'x' for x in w['shutters']), (site, i + 1, 'shutter')
        assert sorted(w['riddles']) == sorted(cells(f, 'Q')), (site, i + 1, 'riddles')
        assert bool(w['plates']) == bool(cells(f, '1')), (site, i + 1, 'plates')
    if cog is not None:
        assert tile(strip(floors[cog[0] - 1]), *cog[1]) == '$'
    if start_at is not None:
        assert tile(strip(floors[start_at[0]]), *start_at[1]) in FLOOR, (site, 'start')
    puzzle_size += manor_check(floors, wiring, cog, start_at, treasure, site)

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
    # Garm and Selene (34, 35) come before the Spring, Raul (41) before the jail.
    out, m = [], 13
    for site, look, floors in DUNGEONS:
        if site in ('Spring', 'Jail'):
            m += 2 if site == 'Spring' else 1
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
elif '--manor' in sys.argv:
    # The wiring of a puzzle dungeon (the manor, or with --jail the jail)
    # as Idris: switches, then riddles.
    site, wiring, base = ('Jail', JAIL, 42) if '--jail' in sys.argv else ('Manor', MANOR, 38)
    floors = [fs for s, _, fs in DUNGEONS if s == site][0]
    sw, rd = [], []
    dirs = {'W': 'West', 'N': 'North', 'E': 'East', 'S': 'South'}
    opposite = {'W': 'East', 'N': 'South', 'E': 'West', 'S': 'North'}
    def gate(t, g):
        return '(MkPos %d %d, %s)' % (g[0], g[1], dirs[door_side(t, *g)])
    for i, f in enumerate(floors):
        t, w, m = strip(f), wiring[i + 1], base + i
        for (x, y), gs in sorted(w['levers'].items()):
            sw.append('((%d, MkPos %d %d), Pulls [%s])' % (m, x, y, ', '.join(gate(t, g) for g in gs)))
        for (x, y), gs in sorted(w['shutters'].items()):
            sw.append('((%d, MkPos %d %d), Shuts [%s])' % (m, x, y, ', '.join(gate(t, g) for g in gs)))
        if w['plates']:
            (x, y), = cells(f, str(max(int(k) for r in t for k in r if k in '1234')))
            sw.append('((%d, MkPos %d %d), Opens [%s])' % (m, x, y, ', '.join(gate(t, g) for g in w['plates'])))
        for (x, y), (n, right) in sorted(w['riddles'].items()):
            sd = door_side(t, x, y)
            dx, dy = SIDES[sd]
            rd.append('((%d, MkPos %d %d, %s), (%d, %d))' % (m, x, y, dirs[sd], n, right))
            rd.append('((%d, MkPos %d %d, %s), (%d, %d))' % (m, x + dx, y + dy, opposite[sd], n, right))
    print('  [ ' + '\n  , '.join(sw) + '\n  ]')
    print('  [ ' + '\n  , '.join(rd) + '\n  ]')
else:
    print('depths ok:', sum(len(f) for _, _, f in DUNGEONS), 'floors;', puzzle_size, 'puzzle states')
