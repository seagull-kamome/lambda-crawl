"""The five towns and Raul, 21x15 (Raul has a casino door `c` and no
dungeon door).  Checks: widths, one of each door and gate,
doors next to a street, the gate on the bottom edge with a street north
of it, everything walkable reachable from the gate, people on plain
walkable cells."""
import sys
from collections import deque

TOWNS = {
 'Linden': [
  "BBBBBBBBBBBBBBBBBBBBB",
  "BBBiBBBBBTTTBBBBsBBBB",
  "B___________________B",
  "B_BBBBB_hh_hh_BBBBB_B",
  "B_BBBBB_______BBBBB_B",
  "B_BBBBt_T~~~T_pBBBB_B",
  "B_______T~~~T_______B",
  "B_BBBB__T~~~T__BBBB_B",
  "B_BBBB_________BBBB_B",
  "B_BBBB__hh_hh__BBBB_B",
  "B___________________B",
  "BBBB_BBBBB_BBBBB_BBBB",
  "BBBB_TTTTB_BTTTT_BBBB",
  "BBBB____________DBBBB",
  "BBBBBBBBBBEBBBBBBBBBB",
 ],
 'Mare': [
  "BBBBBBBBBBBBBBBBBBBBB",
  "B~~~~~~~~~~~~~~~~~~~B",
  "B~~=====~~~~~=====~~B",
  "B~~=~~~=~~~~~=~~~=~~B",
  "B~~~~~~=======~~~=~~B",
  "BBBiBBB_______BBB_sBB",
  "B___________________B",
  "B_BBBB_BBBBBBB_BBBB_B",
  "B_BBBt_B~~~~~B_pBBB_B",
  "B______B~~~~~B______B",
  "B_BBBB_BBB_BBB_BBBB_B",
  "B__________________DB",
  "BTTTTBBBBB_BBBBBTTTTB",
  "BBBBBBBBBB_BBBBBBBBBB",
  "BBBBBBBBBBEBBBBBBBBBB",
 ],
 'Sahal': [
  "AAAAAAAAAAAAAAAAAAAAA",
  "ABBBiBBBBA:ABBBBsBBBA",
  "A::::::::::::::::::::A"[:21],
  "A:BBBB:T:~~~:T:BBBB:A",
  "A:BBBt:::~~~:::pBBB:A",
  "A::::::T:~~~:T::::::A",
  "AA:BB::::::::::::BB:A",
  "A:::BB:T:::::T:BB:::A",
  "A:A::::::BBB::::::A:A",
  "A:::BBB::B:B::BBB:::A",
  "AD::::::::::::::::::A",
  "AAA:BBBB::::BBBB:AAAA",
  "AAA:::::::::::::::AAA",
  "AAAAAAAAA:::AAAAAAAAA",
  "AAAAAAAAAAEAAAAAAAAAA",
 ],
 'Nord': [
  "MMMMMMMMMMMMMMMMMMMMM",
  "MPPBBBiBBBPPPBBBsBBPM",
  "MP_________________PM",
  "M__BBBB_PPPPP_BBBB__M",
  "M__BBBt_______pBBB__M",
  "M__BBBB__P_P__BBBB__M",
  "M___________________M",
  "MPP_BBBBB___BBBBB_PPM",
  "MP__BBBBB___BBBBB__PM",
  "M___________________M",
  "M_PP__BBB___BBB__PP_M",
  "M_PP__BBB___BBB__PP_M",
  "M__________________DM",
  "MPPPPPPPP___PPPPPPPPM",
  "MMMMMMMMMMEMMMMMMMMMM",
 ],
 'Karst': [
  "MMMMMMMMMMMMMMMMMMMMM",
  "MMMMBBiBBMMMBBsBBMMMM",
  "MMM___________________M"[:21],
  "MM__BBBBB_M_BBBBB__MM",
  "MM__BBBBt_M_pBBBB__MM",
  "M______________________M"[:21],
  "M_BBB__MMM_MMM__BBB_M",
  "M_BBB__M___D_M__BBB_M",
  "M______M_____M______M",
  "MM_____MMM_MMM_____MM",
  "MMM_BBB_______BBB_MMM",
  "MMM_BBB___M___BBB_MMM",
  "MMMM______M______MMMM",
  "MMMMMMMMM___MMMMMMMMM",
  "MMMMMMMMMMEMMMMMMMMMM",
 ],
 'Raul': [
  "BBBBBBBBBBBBBBBBBBBBB",
  "BBBBiBBBBBcBBBBBsBBBB",
  "BB_________________BB",
  "B__BBBB_h___h_BBBB__B",
  "B__BBBt_h___h_pBBB__B",
  "B___________________B",
  "B_BB_BBB_____BBB_BB_B",
  "B_BB_B_________B_BB_B",
  "B____B_________B____B",
  "BB___BBB_____BBB___BB",
  "BBB_BBB_______BBB_BBB",
  "BBB_BuB___h___BBB_BBB",
  "BBBB______h______BBBB",
  "BBBBBBBBB___BBBBBBBBB",
  "BBBBBBBBBBEBBBBBBBBBB",
 ],
}

WALK = set('_:=istpEw.,Dcu')
PEOPLE = {
 'Linden': {'Elder': (2, 6), 'Guard': (18, 6), 'Traveler': (7, 2), 'Scholar': (13, 10)},
 'Mare': {'Fisher': (10, 4), 'Sailor': (4, 9)},
 'Sahal': {'Nomad': (10, 7), 'Seer': (5, 10)},
 'Nord': {'Hunter': (10, 8), 'Smith': (2, 9)},
 'Karst': {'Miner': (10, 7), 'Hermit': (6, 12)},
 'Raul': {},
}

ok = True
for name, rows in TOWNS.items():
    assert all(len(r) == 21 for r in rows) and len(rows) == 15, (name, [len(r) for r in rows])
    cells = {(x, y): c for y, r in enumerate(rows) for x, c in enumerate(r)}
    for c in ('istpEcu' if name == 'Raul' else 'istpED'):
        found = [p for p, k in cells.items() if k == c]
        assert len(found) == 1, (name, c, found)
    ex, ey = [p for p, k in cells.items() if k == 'E'][0]
    assert ey == 14 and cells[(ex, ey - 1)] in WALK, name
    seen = {(ex, ey)}
    q = deque([(ex, ey)])
    while q:
        x, y = q.popleft()
        for dx, dy in ((1, 0), (-1, 0), (0, 1), (0, -1)):
            n = (x + dx, y + dy)
            if n in cells and n not in seen and cells[n] in WALK:
                seen.add(n)
                q.append(n)
    lost = [p for p, k in cells.items() if k in WALK and p not in seen]
    if lost:
        print(name, 'cut off:', lost)
        ok = False
    for who, p in PEOPLE[name].items():
        assert cells[p] in '_:w=' and p in seen, (name, who, p, cells[p])
assert ok
if '--idr' in sys.argv:
    for name, rows in TOWNS.items():
        print(name)
        print('\n'.join('  %s "%s"' % ('[' if i == 0 else ',', r) for i, r in enumerate(rows)) + '\n  ]')
else:
    print('towns ok')
