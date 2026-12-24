||| What the game world is made of besides its maps: items, chest contents,
||| where each map is, how the maps are linked, and where the party starts.
module LambdaCrawl.Core.Dungeon

import Data.List
import LambdaCrawl.Core.Gear
import LambdaCrawl.Core.Geometry
import LambdaCrawl.Core.Level
import LambdaCrawl.Core.Monster

%default total

||| `DragonFang` is the proof of the dragon's fall: coming home with it wins.
public export
data Item = Potion | Antidote | Herb | IronKey | Orb | DragonFang | Gear GearKind
  | ManaPotion | Restorative | Elixir | FireFlask | SmokeBall | ReturnScroll | GoldNeedle | MapScroll | YouthPotion | BrassCog
  -- Unknown: a piece of gear not yet identified; the name shows only the slot.
  | Unknown GearKind

public export
Eq Item where
  Potion == Potion = True
  Antidote == Antidote = True
  IronKey == IronKey = True
  Orb == Orb = True
  Herb == Herb = True
  DragonFang == DragonFang = True
  ManaPotion == ManaPotion = True
  Restorative == Restorative = True
  Elixir == Elixir = True
  GoldNeedle == GoldNeedle = True
  MapScroll == MapScroll = True
  YouthPotion == YouthPotion = True
  BrassCog == BrassCog = True
  FireFlask == FireFlask = True
  SmokeBall == SmokeBall = True
  ReturnScroll == ReturnScroll = True
  Gear a == Gear b = a == b
  Unknown a == Unknown b = a == b
  _ == _ = False

public export
Show Item where
  show Potion = "Potion"
  show Antidote = "Antidote"
  show IronKey = "IronKey"
  show Orb = "Orb"
  show Herb = "Herb"
  show DragonFang = "DragonFang"
  show ManaPotion = "ManaPotion"
  show Restorative = "Restorative"
  show Elixir = "Elixir"
  show GoldNeedle = "GoldNeedle"
  show MapScroll = "MapScroll"
  show YouthPotion = "YouthPotion"
  show BrassCog = "BrassCog"
  show FireFlask = "FireFlask"
  show SmokeBall = "SmokeBall"
  show ReturnScroll = "ReturnScroll"
  show (Gear k) = "Gear " ++ show k
  show (Unknown k) = "Unknown " ++ show k

export
itemPrice : Item -> Nat
itemPrice Potion = 25
itemPrice Antidote = 15
itemPrice Herb = 10
itemPrice (Gear k) = gearPrice k
itemPrice ManaPotion = 80
itemPrice Restorative = 40
itemPrice Elixir = 400
itemPrice GoldNeedle = 250
itemPrice MapScroll = 200
itemPrice YouthPotion = 3000
itemPrice FireFlask = 30
itemPrice SmokeBall = 50
itemPrice ReturnScroll = 150
itemPrice _ = 0

||| What the shop pays for an item: half its price, an eighth for gear not
||| identified, nothing for cursed gear.  Items without a price (the key
||| and the orb) are not bought.
export
sellPrice : Item -> Nat
sellPrice (Unknown k) = cast (the Integer (cast (gearPrice k) `div` 8))
sellPrice (Gear k) = if cursed k then 0 else cast (the Integer (cast (gearPrice k) `div` 2))
sellPrice i = cast (the Integer (cast (itemPrice i) `div` 2))

||| What the shop asks to identify a piece: half its price.
export
appraiseFee : GearKind -> Nat
appraiseFee k = cast (the Integer (cast (gearPrice k) `div` 2))

||| The gear an item is, known or not.
export
gearOf : Item -> Maybe GearKind
gearOf (Gear k) = Just k
gearOf (Unknown k) = Just k
gearOf _ = Nothing

public export
data Loot = Gold Nat | Found Item

public export
record ChestSpec where
  constructor MkChest
  loot : Loot
  trapped : Bool

public export
data Site = Labyrinth | Temple | Sewer | Wreck | Tomb | IceCave | Mine | Shrine | FrostKeep | Castle | Volcano | Spring | Manor | Jail

public export
Eq Site where
  Labyrinth == Labyrinth = True
  Temple == Temple = True
  Sewer == Sewer = True
  Wreck == Wreck = True
  Tomb == Tomb = True
  IceCave == IceCave = True
  Mine == Mine = True
  Shrine == Shrine = True
  FrostKeep == FrostKeep = True
  Castle == Castle = True
  Volcano == Volcano = True
  Spring == Spring = True
  Manor == Manor = True
  Jail == Jail = True
  _ == _ = False

public export
Show Site where
  show Labyrinth = "Labyrinth"
  show Temple = "Temple"
  show Sewer = "Sewer"
  show Wreck = "Wreck"
  show Tomb = "Tomb"
  show IceCave = "IceCave"
  show Mine = "Mine"
  show Shrine = "Shrine"
  show FrostKeep = "FrostKeep"
  show Castle = "Castle"
  show Volcano = "Volcano"
  show Spring = "Spring"
  show Manor = "Manor"
  show Jail = "Jail"

||| The towns of the world.
public export
data Burg = Linden | Mare | Sahal | Nord | Karst | Garm | Selene | Raul

public export
Eq Burg where
  Linden == Linden = True
  Mare == Mare = True
  Sahal == Sahal = True
  Nord == Nord = True
  Karst == Karst = True
  Garm == Garm = True
  Raul == Raul = True
  Selene == Selene = True
  _ == _ = False

public export
Show Burg where
  show Linden = "Linden"
  show Mare = "Mare"
  show Sahal = "Sahal"
  show Nord = "Nord"
  show Karst = "Karst"
  show Garm = "Garm"
  show Raul = "Raul"
  show Selene = "Selene"

export
allBurgs : List Burg
allBurgs = [Linden, Mare, Sahal, Nord, Karst, Garm, Selene, Raul]

||| Where a map is: the outside world, a town, or a floor of a dungeon
||| (0 = the first floor below ground).
public export
data Place = Overworld | Town Burg | Depth Site Nat

public export
Eq Place where
  Overworld == Overworld = True
  Town a == Town b = a == b
  Depth s n == Depth t m = s == t && n == m
  _ == _ = False

public export
Show Place where
  show Overworld = "Overworld"
  show (Town b) = "Town " ++ show b
  show (Depth s n) = "Depth " ++ show s ++ " " ++ show n

||| The rooms of the inn, from the stables to the suite.
public export
data Room = Stables | Cot | Shared | Private | Suite

public export
Eq Room where
  Stables == Stables = True
  Cot == Cot = True
  Shared == Shared = True
  Private == Private = True
  Suite == Suite = True
  _ == _ = False

public export
Show Room where
  show Stables = "Stables"
  show Cot = "Cot"
  show Shared = "Shared"
  show Private = "Private"
  show Suite = "Suite"

||| The rooms in the order the inn lists them.
export
allRooms : List Room
allRooms = [Stables, Cot, Shared, Private, Suite]

||| The price of a room for one living member.
export
roomPrice : Room -> Nat
roomPrice Stables = 0
roomPrice Cot = 10
roomPrice Shared = 30
roomPrice Private = 60
roomPrice Suite = 120

||| How many quarters of the most HP a night in the room gives back.
export
roomQuarters : Room -> Nat
roomQuarters Stables = 0
roomQuarters Cot = 1
roomQuarters Shared = 2
roomQuarters Private = 3
roomQuarters Suite = 4

||| The buildings of the town, entered from the cell at their door.
public export
data Facility = Inn | Shop | Chapel | Tavern | Casino | Den

public export
Eq Facility where
  Inn == Inn = True
  Shop == Shop = True
  Chapel == Chapel = True
  Tavern == Tavern = True
  Casino == Casino = True
  Den == Den = True
  _ == _ = False

public export
Show Facility where
  show Inn = "Inn"
  show Shop = "Shop"
  show Chapel = "Chapel"
  show Tavern = "Tavern"
  show Casino = "Casino"
  show Den = "Den"

||| The people of the town, who talk when spoken to.
public export
data Person = Elder | Guard | Traveler | Scholar
  | Fisher | Sailor | Nomad | Seer | Hunter | Smith | Miner | Hermit

public export
Eq Person where
  Elder == Elder = True
  Guard == Guard = True
  Traveler == Traveler = True
  Scholar == Scholar = True
  Fisher == Fisher = True
  Sailor == Sailor = True
  Nomad == Nomad = True
  Seer == Seer = True
  Hunter == Hunter = True
  Smith == Smith = True
  Miner == Miner = True
  Hermit == Hermit = True
  _ == _ = False

public export
Show Person where
  show Elder = "Elder"
  show Guard = "Guard"
  show Traveler = "Traveler"
  show Scholar = "Scholar"
  show Fisher = "Fisher"
  show Sailor = "Sailor"
  show Nomad = "Nomad"
  show Seer = "Seer"
  show Hunter = "Hunter"
  show Smith = "Smith"
  show Miner = "Miner"
  show Hermit = "Hermit"

||| Maps are numbered by their position in `floors`; `places` and
||| `monsters` go with them.
||| What a cell of the Clockwork Manor works, given as portcullises (cell
||| and side): a lever flips them, the last plate of the floor's set raises
||| them, a shutter floor drops them.
public export
data Switch = Pulls (List (Pos, Dir)) | Opens (List (Pos, Dir)) | Shuts (List (Pos, Dir))

public export
record Dungeon where
  constructor MkDungeon
  floors : List Level
  ||| The contents of every chest, by map and cell.
  chests : List (Nat, Pos, ChestSpec)
  ||| The map, cell and facing a new game starts at.
  start : (Nat, Pos, Dir)
  ||| The first town's gate: where a new game starts, and where `gateOf`
  ||| falls back to.
  town : (Nat, Pos)
  ||| The door of each facility of the town.
  facilities : List ((Nat, Pos), Facility)
  ||| Stairs and entrances: stepping on the first cell and pressing Enter
  ||| leads to the second.  Each way is listed.
  links : List ((Nat, Pos), (Nat, Pos))
  places : List Place
  ||| The monsters that roam each map.
  monsters : List (List MonsterKind)
  ||| Who stands where.
  people : List ((Nat, Pos), Person)
  ||| The words carved on the walls, by number, and where.
  writings : List ((Nat, Pos), Nat)
  ||| Where herbs grow.
  herbs : List (Nat, Pos)
  ||| The gate of each town, where the Return spell and a new start bring
  ||| the party.
  towns : List (Burg, (Nat, Pos))
  ||| Parts of a map with monsters of their own, as (map, west, north,
  ||| east, south); the first that holds the cell wins over `monsters`.
  zones : List (Nat, (Int, Int, Int, Int), List MonsterKind)
  ||| Where a warp or a chute takes the party.
  warps : List ((Nat, Pos), (Nat, Pos))
  ||| What each lever, plate and shutter floor works, by map and cell.
  switches : List ((Nat, Pos), Switch)
  ||| The riddle of each riddle door, by map, cell and side: its number and
  ||| the right answer.
  riddles : List ((Nat, Pos, Dir), (Nat, Nat))

export
chestAt : Dungeon -> Nat -> Pos -> Maybe ChestSpec
chestAt d f p = go d.chests
  where
    go : List (Nat, Pos, ChestSpec) -> Maybe ChestSpec
    go [] = Nothing
    go ((f', p', c) :: rest) = if f == f' && p == p' then Just c else go rest

||| Where the stairs or the entrance on this cell lead.
export
linkFrom : Dungeon -> Nat -> Pos -> Maybe (Nat, Pos)
linkFrom d f p = lookup (f, p) d.links

||| The facility whose door is on this cell.
export
facilityAt : Dungeon -> Nat -> Pos -> Maybe Facility
facilityAt d f p = lookup (f, p) d.facilities

||| Who stands on this cell.
export
personAt : Dungeon -> Nat -> Pos -> Maybe Person
personAt d f p = lookup (f, p) d.people

||| The words carved at this cell.
export
writingAt : Dungeon -> Nat -> Pos -> Maybe Nat
writingAt d f p = lookup (f, p) d.writings

export
placeOf : Dungeon -> Nat -> Place
placeOf d f = maybe Overworld id (getAt f d.places)

export
monstersOn : Dungeon -> Nat -> List MonsterKind
monstersOn d f = maybe [Slime] id (getAt f d.monsters)

||| The guardian of each dungeon's deepest floor: the dungeon, the floor
||| (from 0), the cell it stands on and its kind.  Each stands before the
||| floor's treasure or on the way to it.
public export
guardianPosts : List (Site, Nat, Pos, MonsterKind)
guardianPosts =
  [ (Sewer, 1, MkPos 0 1, RatKing), (Wreck, 1, MkPos 1 0, DrownedCaptain)
  , (Tomb, 1, MkPos 5 6, Pharaoh), (Shrine, 1, MkPos 6 8, LizardKing)
  , (IceCave, 1, MkPos 10 7, YetiKing), (Mine, 1, MkPos 10 1, IronColossus)
  , (Spring, 1, MkPos 12 2, SpringKeeper), (FrostKeep, 2, MkPos 6 8, FrostKnight)
  , (Castle, 2, MkPos 6 6, Archmage), (Volcano, 2, MkPos 6 3, FlameKing) ]

||| The guardian standing on this cell of this map, if any.
export
guardianAt : Dungeon -> Nat -> Pos -> Maybe MonsterKind
guardianAt d f p =
  case getAt f d.places of
    Just (Depth s n) => map (\(_, _, _, k) => k) (find (\(s', n', q, _) => s' == s && n' == n && q == p) guardianPosts)
    _ => Nothing

||| The monsters that roam this cell.
export
monstersAt : Dungeon -> Nat -> Pos -> List MonsterKind
monstersAt d f p =
  case find (\(f', (w, n, e, s), _) => f == f' && p.x >= w && p.x <= e && p.y >= n && p.y <= s) d.zones of
    Just (_, _, ks) => ks
    Nothing => monstersOn d f

||| The town a map is, if it is one.
export
townOf : Dungeon -> Nat -> Maybe Burg
townOf d f = case getAt f d.places of
  Just (Town b) => Just b
  _ => Nothing

||| The gate of a town.
export
gateOf : Dungeon -> Burg -> (Nat, Pos)
gateOf d b = maybe d.town id (lookup b d.towns)

||| What the shop of the town sells, in menu order.
export
shopStock : Burg -> List Item
shopStock b =
  [Potion, Antidote, Restorative, SmokeBall, ReturnScroll] ++ remedies b
  ++ map Gear [Mace, Leather, Sword, ChainMail, OakStaff, SmallShield, LeatherCap] ++ map Gear (more b)
  where
    remedies : Burg -> List Item
    remedies Mare = [ManaPotion, GoldNeedle]
    remedies Nord = [ManaPotion]
    remedies Sahal = [FireFlask]
    remedies Karst = [FireFlask, GoldNeedle]
    remedies Linden = [MapScroll]
    remedies Garm = []
    remedies Selene = [YouthPotion]
    remedies Raul = [ManaPotion, FireFlask]

    more : Burg -> List GearKind
    more Mare = [CoralMail, LargeShield]
    more Sahal = [FlameSword, IronHelm, ThiefDagger]
    more Nord = [HolyMace, IronHelm, MageStaff]
    more Karst = [Mithril, LargeShield]
    more Garm = [Katana, LargeShield]
    more Selene = [LargeShield]
    more Raul = [IronHelm, Katana]
    more Linden = []

