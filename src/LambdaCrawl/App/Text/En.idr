||| The English catalogue.
module LambdaCrawl.App.Text.En

import LambdaCrawl.Core.Level
import Data.String
import LambdaCrawl.App.Config
import LambdaCrawl.App.Label
import LambdaCrawl.Core.Class
import LambdaCrawl.Core.Combat
import LambdaCrawl.Core.Dungeon
import LambdaCrawl.Core.Gear
import LambdaCrawl.Core.Geometry
import LambdaCrawl.Core.Monster
import LambdaCrawl.Core.Note
import LambdaCrawl.Core.Party
import LambdaCrawl.Core.Spell
import LambdaCrawl.Core.Race
import LambdaCrawl.Core.Quest
import LambdaCrawl.Core.Casino
import LambdaCrawl.Core.Clock
import LambdaCrawl.Render.Theme

%default total

export
monsterName : MonsterKind -> String
monsterName Slime = "Slime"
monsterName GiantRat = "Giant Rat"
monsterName Kobold = "Kobold"
monsterName Skeleton = "Skeleton"
monsterName Bat = "Giant Bat"
monsterName Zombie = "Zombie"
monsterName Ogre = "Ogre"
monsterName Wraith = "Wraith"
monsterName TimeWraith = "Time Wraith"
monsterName Automaton = "Automaton"
monsterName CogSpider = "Cog Spider"
monsterName Watchman = "Watchman"
monsterName Ghoul = "Ghoul"
monsterName Werewolf = "Werewolf"
monsterName Troll = "Troll"
monsterName Salamander = "Salamander"
monsterName DarkMage = "Dark Mage"
monsterName Dragon = "Dragon"
monsterName Lizardman = "Lizardman"
monsterName Yeti = "Yeti"
monsterName Mummy = "Mummy"
monsterName Golem = "Golem"
monsterName DeathKnight = "Death Knight"
monsterName FireGiant = "Fire Giant"
monsterName Succubus = "Succubus"
monsterName Incubus = "Incubus"
monsterName RatKing = "Rat King"
monsterName DrownedCaptain = "Dead Captain"
monsterName Pharaoh = "Pharaoh"
monsterName LizardKing = "Lizard King"
monsterName YetiKing = "Yeti King"
monsterName IronColossus = "Iron Colossus"
monsterName SpringKeeper = "Spring Keeper"
monsterName FrostKnight = "Frost Knight"
monsterName Archmage = "Archmage"
monsterName FlameKing = "Flame King"

export
gearName : GearKind -> String
gearName Dagger = "Dagger"
gearName Mace = "Mace"
gearName Sword = "Steel Sword"
gearName Leather = "Leather Armour"
gearName ChainMail = "Chain Mail"
gearName FlameSword = "Flame Sword"
gearName HolyMace = "Holy Mace"
gearName Mithril = "Mithril Mail"
gearName CoralMail = "Coral Mail"
gearName RuneBlade = "Rune Blade"
gearName SmallShield = "Small shield"
gearName LargeShield = "Large shield"
gearName MirrorShield = "Mirror shield"
gearName LeatherCap = "Leather cap"
gearName IronHelm = "Iron helm"
gearName MithrilHelm = "Mithril helm"
gearName OakStaff = "Oak staff"
gearName MageStaff = "Mage staff"
gearName ThiefDagger = "Thief's dagger"
gearName Katana = "Katana"
gearName LordPlate = "Lord's plate"
gearName Shuriken = "Shuriken"
gearName CursedBlade = "Cursed blade"
gearName CursedMail = "Cursed mail"
gearName Cloak = "Ward Cloak"

slotNoun : Slot -> String
slotNoun Hand = "weapon"
slotNoun Body = "armour"
slotNoun Arm = "shield"
slotNoun Head = "helm"

export
itemName : Item -> String
itemName Potion = "Potion"
itemName Antidote = "Antidote"
itemName Herb = "Herb"
itemName IronKey = "Iron Key"
itemName DragonFang = "Dragon Fang"
itemName Orb = "Ancient Orb"
itemName (Gear k) = gearName k
itemName (Unknown k) = "unknown " ++ slotNoun (slotOf k)
itemName ManaPotion = "Mana potion"
itemName Restorative = "Smelling salts"
itemName Elixir = "Elixir"
itemName GoldNeedle = "Gold needle"
itemName MapScroll = "Map scroll"
itemName YouthPotion = "Youth potion"
itemName BrassCog = "Brass cog"
itemName FireFlask = "Fire flask"
itemName SmokeBall = "Smoke ball"
itemName ReturnScroll = "Return scroll"

export
siteName : Site -> String
siteName Labyrinth = "Old Labyrinth"
siteName Temple = "Sand Temple"
siteName Sewer = "Sewers"
siteName Wreck = "Wreck"
siteName Tomb = "Royal Tomb"
siteName IceCave = "Ice Cave"
siteName Mine = "Mine"
siteName Shrine = "Marsh Shrine"
siteName FrostKeep = "Frost Keep"
siteName Castle = "Old Castle"
siteName Volcano = "Volcano"
siteName Spring = "Spring Cave"
siteName Manor = "Clockwork Manor"
siteName Jail = "Raul Jail"

export
facilityName : Facility -> String
facilityName Inn = "the inn"
facilityName Shop = "the shop"
facilityName Chapel = "the temple"
facilityName Tavern = "the tavern"
facilityName Casino = "casino"
facilityName Den = "the den"

abilityShortEn : Nat -> String
abilityShortEn 0 = "St"
abilityShortEn 1 = "IQ"
abilityShortEn 2 = "Pi"
abilityShortEn 3 = "Vi"
abilityShortEn 4 = "Ag"
abilityShortEn _ = "Lu"

||| What a class asks of the abilities, one word per ability it names.
needs : (Nat -> String) -> Class -> List String
needs name c =
  map (\(n, v) => name n ++ show v) (filter (\(_, v) => v > 3) (zip [0 .. 5] (abilityList (requirement c))))

abilityEn : Nat -> String
abilityEn 0 = "Strength"
abilityEn 1 = "Intelligence"
abilityEn 2 = "Piety"
abilityEn 3 = "Vitality"
abilityEn 4 = "Agility"
abilityEn _ = "Luck"

roomEn : Room -> String
roomEn Stables = "stables"
roomEn Cot = "cot"
roomEn Shared = "shared room"
roomEn Private = "private room"
roomEn Suite = "suite"

restEn : Room -> String
restEn Stables = "SP only"
restEn Cot = "1/4 HP, SP"
restEn Shared = "1/2 HP, SP"
restEn Private = "3/4 HP, SP"
restEn Suite = "all HP and SP, cures poison"

slotEn : Slot -> String
slotEn Hand = "Weapon"
slotEn Body = "Armour"
slotEn Arm = "Shield"
slotEn Head = "Helm"

burgName : Burg -> String
burgName Linden = "Linden"
burgName Mare = "Mare"
burgName Sahal = "Sahal"
burgName Nord = "Nord"
burgName Karst = "Karst"
burgName Garm = "Garm"
burgName Selene = "Selene"
burgName Raul = "Raul"

shortEn : Quest -> String
shortEn RatHunt = "10 rats"
shortEn BoneHunt = "8 skeletons"
shortEn HerbGathering = "3 herbs"
shortEn LostCloak = "a cloak"
shortEn DeepDescent = "Labyrinth B5"
shortEn TrollHunt = "3 trolls"
shortEn AutomatonHunt = "4 automatons"
shortEn q = maybe "" (\b => "to " ++ burgName b) (deliverTo q)

questEn : Quest -> String
questEn RatHunt = "Rat Hunt"
questEn BoneHunt = "Bone Hunt"
questEn HerbGathering = "Herb Gathering"
questEn LostCloak = "The Lost Cloak"
questEn DeepDescent = "Into the Deep"
questEn TrollHunt = "Troll Hunt"
questEn AutomatonHunt = "Automaton Hunt"
questEn GoodsToMare = "Goods run"
questEn BlanketsToNord = "Blanket run"
questEn ElderLetter = "Elder's letter"
questEn FishToLinden = "Fish run"
questEn SaltToKarst = "Salt run"
questEn FisherNews = "Fisher's news"
questEn SpiceToLinden = "Spice run"
questEn FruitToKarst = "Fruit run"
questEn StarChart = "Star chart"
questEn FursToLinden = "Fur run"
questEn HunterMedicine = "Hunter's cure"
questEn OreToSahal = "Ore run"
questEn MithrilSample = "Mithril sample"
questEn WineToSelene = "Wine run"
questEn SilkToGarm = "Silk run"

goalEn : Quest -> String
goalEn RatHunt = "Slay 10 giant rats"
goalEn BoneHunt = "Slay 8 skeletons"
goalEn HerbGathering = "Bring 3 herbs"
goalEn LostCloak = "Bring a Guardian Cloak"
goalEn DeepDescent = "Reach B5 of the Labyrinth"
goalEn TrollHunt = "Slay 3 trolls"
goalEn AutomatonHunt = "Slay 4 automatons"
goalEn GoodsToMare = "Deliver to the tavern of Mare"
goalEn BlanketsToNord = "Deliver to the tavern of Nord"
goalEn ElderLetter = "Deliver to the tavern of Karst"
goalEn FishToLinden = "Deliver to the tavern of Linden"
goalEn SaltToKarst = "Deliver to the tavern of Karst"
goalEn FisherNews = "Deliver to the tavern of Nord"
goalEn SpiceToLinden = "Deliver to the tavern of Linden"
goalEn FruitToKarst = "Deliver to the tavern of Karst"
goalEn StarChart = "Deliver to the tavern of Nord"
goalEn FursToLinden = "Deliver to the tavern of Linden"
goalEn HunterMedicine = "Deliver to the tavern of Sahal"
goalEn OreToSahal = "Deliver to the tavern of Sahal"
goalEn MithrilSample = "Deliver to the tavern of Mare"
goalEn WineToSelene = "Deliver to the tavern of Selene"
goalEn SilkToGarm = "Deliver to the tavern of Garm"

personEn : Person -> String
personEn Elder = "elder"
personEn Guard = "guard"
personEn Traveler = "traveller"
personEn Scholar = "scholar"
personEn Fisher = "fisher"
personEn Sailor = "sailor"
personEn Nomad = "nomad"
personEn Seer = "seer"
personEn Hunter = "hunter"
personEn Smith = "smith"
personEn Miner = "miner"
personEn Hermit = "hermit"

talkEn : Person -> Nat -> String
talkEn Elder 0 = "Elder: \"A dragon dwells deep below. First find the orb on B3.\""
talkEn Elder 1 = "Elder: \"That orb breaks the seal on B4. Go, slay the dragon.\""
talkEn Elder _ = "Elder: \"The dragon's fang! Welcome home.\""
talkEn Guard _ = "Guard: \"The iron key lies on a shallow floor. No key opens the seal.\""
talkEn Traveler _ = "Traveller: \"Zombies haunt the desert temple. Carry antidotes.\""
talkEn Scholar _ = "Scholar: \"Dragon fire burns the front row. The undead fear holy light.\""
talkEn Fisher _ = "Fisher: \"Past the lake, in the mountains to the south-east, lies Karst.\""
talkEn Sailor _ = "Sailor: \"For Nord in the snow, take the road north out of Linden's woods.\""
talkEn Nomad _ = "Nomad: \"Sahal's shop sells a flame sword. Good against desert beasts.\""
talkEn Seer _ = "Seer: \"The stars say a holy mace is sold in the town of snow.\""
talkEn Hunter _ = "Hunter: \"The beasts of the snow are tough. Rest at the inn first.\""
talkEn Smith _ = "Smith: \"Want mithril armour? Go as far as Karst.\""
talkEn Miner _ = "Miner: \"This is the last town. Let the Return spell take you home.\""
talkEn Hermit _ = "Hermit: \"Return takes you to the town where you last slept at the inn.\""

writingEn : Nat -> String
writingEn 0 = "Below sleeps an old dragon. Without the orb, turn back."
writingEn 1 = "The iron door remembers the iron key."
writingEn 2 = "The orb is the one light that opens the sealed door."
writingEn 3 = "Past the seal, the lair. The dragon neither sleeps nor flees."
writingEn 4 = "Its breath burns the three in front. Healers, stay behind."
writingEn 5 = "The dead burn in holy light."
writingEn 6 = "The way goes on below the town. Follow the water."
writingEn 7 = "This ship sank with its treasure aboard."
writingEn 8 = "Cursed be who wakes the king. Without a key, no treasure."
writingEn 9 = "The white beast of the ice hates fire."
writingEn 10 = "The miners dug too deep and woke the giant of stone."
writingEn 11 = "The marsh folk guard the shrine. Beware their blades."
writingEn 12 = "The lord of the keep, though dead, guards the gate in black."
writingEn 13 = "The king's rune blade sleeps in the deepest room."
writingEn 14 = "The fire giant waits below the lava for the dragon to wake."
writingEn 15 = "No return spell reaches this house of cogs; solve its works."
writingEn 16 = "Press the four plates clockwise from the northwest corner."
writingEn _ = ""

storyEn : Nat -> String
storyEn 0 = "The town's elder says a dragon is waking deep in the Old Labyrinth."
storyEn 1 = "Gather companions at the tavern, find the orb, and slay the dragon."
storyEn _ = "Whoever brings its fang home will be called a true hero."

epilogueEn : Nat -> String
epilogueEn 0 = "The dragon has fallen and"
epilogueEn 1 = "the Labyrinth is quiet."
epilogueEn 3 = "The town cheers as you raise"
epilogueEn 4 = "the dragon's fang."
epilogueEn 6 = "The elder says:"
epilogueEn 7 = "\"Well done. Your names"
epilogueEn 8 = " will long be told.\""
epilogueEn _ = ""


export
label : Label -> String
label (InnTitle g) = "The inn  Gold " ++ show g
label (StayFor r n) = roomEn r ++ " (" ++ (if n == 0 then "free" else show n ++ " G") ++ ")  " ++ restEn r
label BuyEntry = "Buy"
label SellEntry = "Sell"
label (SellTitle g) = "Sell what?  Gold " ++ show g
label NothingToSell = "(nothing to sell)"
label (TempleTitle g) = "The temple  Gold " ++ show g
label (ReviveFor n) = "raise " ++ show n ++ " G"
label (TreatFor n) = "cure " ++ show n ++ " G"
label Healthy = "-"
label (CampTitle d) = "Camp  day " ++ show d
label CampItems = "Items"
label CampSpells = "Spells"
label CampMembers = "Members (status and gear)"
label CampSleep = "Sleep out (a day)"
label CampBreak = "Break camp"
label ItemKey = "i items"
label (BattleItemsTitle a) = "What does " ++ a ++ " use?"
label (TakeOff k) = "Take off (" ++ k ++ ")"
label (GearPickTitle a s) = slotEn s ++ " for " ++ a ++ "?"
label NoGearToUse = "(nothing to change to)"
label (TavernTitle p w) = "The tavern  Party " ++ show p ++ ", waiting " ++ show w
label RecruitEntry = "Make a character"
label JoinEntry = "Add to the party"
label LeaveEntry = "Leave the party"
label OrderEntry = "Marching order"
label (OrderTitle Nothing) = "Move whom? (the first three fight in front)"
label (OrderTitle (Just n)) = "Swap " ++ n ++ " with whom?"
label (RowMark True) = "F"
label (RowMark False) = "B"
label (ClassFull c) = show c
label QuestBoardEntry = "Quest board"
label ReportEntry = "Report quests"
label (QuestBoardTitle n) = "Quest board (taken " ++ show n ++ "/" ++ show questLimit ++ ")"
label QuestLogTitle = "Quests"
label CampQuests = "Quests"
label CampBook = "Monster book and records"
label (BookTitle m n) = "Monster book  " ++ show m ++ "/" ++ show n
label (TallyDays d s) = "Days " ++ show d ++ "  steps " ++ show s
label (TallyFights b w f) = "Battles " ++ show b ++ "  won " ++ show w ++ "  fled " ++ show f
label (TallySlain k f w g) = "Slain " ++ show k ++ "  fallen " ++ show f ++ "  wiped " ++ show w ++ "  gold " ++ show g ++ " G"
label BookUnknown = "???"
label BookNext = "Next page"
label BookPrev = "Previous page"
label (BookMet m s) = "Met " ++ show m ++ " times, slain " ++ show s
label (BookStats hp ac xp g) = "HP " ++ hp ++ "  AC " ++ show ac ++ "  XP " ++ show xp ++ "  gold " ++ show g
label (BookAttack h d s lo hi) = "To hit +" ++ show h ++ "  damage " ++ d ++ "  speed " ++ show s ++ "  groups of " ++ show lo ++ "-" ++ show hi
label (BookHint n) = "Slay " ++ show n ++ " more to learn more"
label (MonsterLore Slime) = "A slick blob of the upper floors.\nWeak, but it may come in a big crowd."
label (MonsterLore GiantRat) = "A rat of the sewers, grown large.\nQuick, and it bites in packs."
label (MonsterLore Bat) = "Very quick.\nIts bite may put one to sleep (1/4)."
label (MonsterLore Kobold) = "A dog-faced imp\nwith a little gold hoarded."
label (MonsterLore Zombie) = "Undead: never sleeps, hurt more by holy things.\nVery slow."
label (MonsterLore Skeleton) = "Undead: never sleeps, hurt more by holy things.\nComes sword in hand, few at a time."
label (MonsterLore Ghoul) = "A corpse-eater that comes out at night.\nNever met while the sun is up."
label (MonsterLore Watchman) = "One of Raul's watch.\nTwo bands of them raid the casino."
label (MonsterLore Lizardman) = "A warrior of the waterside.\nIts blow may poison (1/3)."
label (MonsterLore Ogre) = "A hulking brute: not quick,\nbut it hits hard and carries gold."
label (MonsterLore CogSpider) = "A clockwork spider of the mansion.\nQuick, and it moves in packs."
label (MonsterLore Wraith) = "Undead: never sleeps, hurt more by holy things.\nIts touch may drain a level (1/4)."
label (MonsterLore Mummy) = "Undead: never sleeps, hurt more by holy things.\nIts blow may paralyse (1/4)."
label (MonsterLore Salamander) = "A lizard clad in fire. Now and then\nit breathes fire on the front row (1/3, 2d4)."
label (MonsterLore Yeti) = "An ape of the snowfields. Now and then\nit breathes cold on the front row (1/3, 2d6)."
label (MonsterLore DarkMage) = "Casts about half the time: a bolt,\na sleeping mist or silence."
label (MonsterLore Troll) = "Its wounds close by 3 every round.\nKill it fast or it drags on."
label (MonsterLore TimeWraith) = "Undead: never sleeps, hurt more by holy things.\nIts touch may age one by 12 years (1/3)."
label (MonsterLore Werewolf) = "Comes out at night in the deeper labyrinths.\nQuick, and it hits hard."
label (MonsterLore Automaton) = "A machine soldier guarding the mansion.\nHard to hit and hard to break."
label (MonsterLore Golem) = "A giant of stone, proof against a ninja's blow.\nIts gaze may turn one to stone (1/4)."
label (MonsterLore DeathKnight) = "An undead knight, proof against a ninja's blow.\nNow and then it strikes double (1/5)."
label (MonsterLore FireGiant) = "A giant of fire. Now and then\nit breathes fire on the front row (1/3, 3d6)."
label (MonsterLore Succubus) = "A fiend found only in the Spring.\nIts blows hurt men three times as much."
label (MonsterLore Incubus) = "A fiend found only in the Spring.\nIts blows hurt women three times as much."
label (MonsterLore RatKing) = "Guardian of the sewers, king of the rats.\nBites twice a round; a bite may poison (1/4)."
label (MonsterLore DrownedCaptain) = "Guardian of the wreck, an undead captain.\nActs twice a round; its touch may\nparalyse (1/4)."
label (MonsterLore Pharaoh) = "Guardian of the tomb, an undead king.\nActs twice a round; its touch may\nparalyse (1/4)."
label (MonsterLore LizardKing) = "Guardian of the shrine, king of the lizardmen.\nActs twice a round; its claws may poison (1/3)."
label (MonsterLore YetiKing) = "Guardian of the ice cave. Acts twice a round;\nnow and then cold breath on the front row\n(1/3, 2d6)."
label (MonsterLore IronColossus) = "Guardian of the mine. Acts twice a round;\nnow and then a gaze that turns to stone (1/4)."
label (MonsterLore SpringKeeper) = "Guardian of the Spring; wakes once both\nfiends fall. Acts twice a round; its touch\nmay age 12 years (1/3)."
label (MonsterLore FrostKnight) = "Guardian of the frost keep, an undead knight.\nActs twice a round; now and then\na double blow (1/5)."
label (MonsterLore Archmage) = "Guardian of the castle. Acts twice a round;\nhalf the time a spell: sleep, silence\nor a bolt."
label (MonsterLore FlameKing) = "Guardian of the volcano. Acts twice a round;\nnow and then fire on the front row (1/3, 3d6)."
label (MonsterLore Dragon) = "The dragon of the lair, proof against a ninja.\nActs twice a round; now and then fire on the\nfront row (1/3, 2d8)."
label NoQuests = "(no quests taken)"
label (QuestName q) = questEn q
label (QuestGoalText q) = goalEn q
label (QuestPayText g x) = show g ++ " G  " ++ show x ++ " XP"
label TakenMark = " (taken)"
label (WaitMark n) = " (back in " ++ show n ++ " days)"
label (QuestShort q) = shortEn q
label (DoneCount n) = show n ++ " quests done"
label DoneMark = " (done)"
label (EpilogueLine n) = epilogueEn n
label RaceTitle = "Which race?"
label (RaceName r) = show r
label SexTitle = "Which sex?"
label FountainTitle = "Who steps in? (the sex changes)"
label RiddleTitle = "The riddle door"
label (CasinoTitle g) = "Casino (gold " ++ show g ++ " G)"
label SlotEntry = "Slots"
label PokerEntry = "Poker"
label RouletteEntry = "Roulette"
label (StakeEntry n) = "Stake " ++ show n ++ " G"
label (SlotTitle g) = "Slots (gold " ++ show g ++ " G)"
label (SlotTable 0) = "7x3 50x  BARx3 20x  BELx3 10x"
label (SlotTable _) = "CHRx3 5x  CHRx2 2x"
label (PokerTitle g) = "Poker (gold " ++ show g ++ " G)"
label PokerTable1 = "RSF 250 SF 50 4K 25 FH 8 FL 5"
label PokerTable2 = "ST 4 3K 3 2P 2 Jacks+ 1"
label (HoldTitle n) = "Hold which? (stake " ++ show n ++ " G)"
label NoHand = "No hand dealt"
label HeldMark = "held"
label DrawEntry = "Draw"
label (RouletteTitle g) = "Roulette (gold " ++ show g ++ " G)"
label (BetTitle n) = "Where do " ++ show n ++ " G go?"
label (BetName 0) = "Red (2x)"
label (BetName 1) = "Black (2x)"
label (BetName 2) = "Odd (2x)"
label (BetName 3) = "Even (2x)"
label (BetName _) = "One number (36x)"
label NumberTitle = "Which number? (0-36)"
label NumberGuide = "Type a number, Enter  BS erase  Esc close"
label RaidGuide = "r resist  s give in  m history"
label (DenTitle g) = "The den (gold " ++ show g ++ " G)"
label DrinkEntry = "Drinking contest (50 G)"
label ArenaEntry = "The arena (200 G)"
label TriggerEntry = "Russian roulette (4x, once a day)"
label DrinkWhoTitle = "Who drinks?"
label (VitShort v) = "VIT " ++ show v
label (DrinkTitle a k p) = a ++ "  " ++ show k ++ " cups  prize " ++ show p ++ " G"
label (MoreCup c p) = "Another (" ++ show c ++ "% to fall, prize " ++ show p ++ " G)"
label (StopCup p) = "Stop (take " ++ show p ++ " G)"
label (FirstCup c) = "Start drinking (" ++ show c ++ "% to fall)"
label (ArenaTitle g) = "The arena (gold " ++ show g ++ " G)"
label ArenaEnterEntry = "Enter (200 G, all must be fit)"
label ArenaTable = "Purse 150 400 800 1500 3000 G (5 rounds)"
label (ArenaBetween k p) = "Round " ++ show k ++ " won (purse " ++ show p ++ " G)"
label (ArenaNextEntry k) = "On to round " ++ show k
label (ArenaQuitEntry p) = "Stop (take " ++ show p ++ " G)"
label TriggerWhoTitle = "Who pulls the trigger? (1 in 6 dies)"
label TriggerStakeTitle = "How much? (4x if the chamber is empty)"
label (RiddleAsk 0 0) = "Four legs at dawn, two at noon,"
label (RiddleAsk 0 1) = "three at dusk: what am I?"
label (RiddleChoice 0 0) = "A beast"
label (RiddleChoice 0 1) = "A man"
label (RiddleChoice 0 2) = "An automaton"
label (RiddleChoice 0 3) = "A spider"
label (RiddleAsk 1 0) = "Many teeth, yet I never bite:"
label (RiddleAsk 1 1) = "what am I?"
label (RiddleChoice 1 0) = "A dragon"
label (RiddleChoice 1 1) = "A rat"
label (RiddleChoice 1 2) = "A cogwheel"
label (RiddleChoice 1 3) = "A mage"
label (RiddleAsk 2 0) = "The more you walk, the more of me"
label (RiddleAsk 2 1) = "you leave behind: what am I?"
label (RiddleChoice 2 0) = "A shadow"
label (RiddleChoice 2 1) = "Footprints"
label (RiddleChoice 2 2) = "Gold"
label (RiddleChoice 2 3) = "A key"
label (RiddleAsk 3 0) = "Easy to enter, hard to leave,"
label (RiddleAsk 3 1) = "a house of iron: what am I?"
label (RiddleChoice 3 0) = "An inn"
label (RiddleChoice 3 1) = "A temple"
label (RiddleChoice 3 2) = "A jail"
label (RiddleChoice 3 3) = "A tavern"
label (RiddleAsk _ _) = ""
label (RiddleChoice _ _) = ""
label YouthTitle = "Who drinks? (10 years younger, Lv-1)"
label RetireEntry = "Retire"
label RetireWhoTitle = "Who retires? (past old age)"
label (HeirTitle a) = "The class of " ++ a ++ "'s heir?"
label (SexName Male) = "male"
label (SexName Female) = "female"
label (SexMark Male) = "M"
label (SexMark Female) = "F"
label (AgeYears n) = show n ++ "y"
label (StatsTitle r n) = show r ++ "  bonus points left " ++ show n
label (AbilityName n) = abilityEn n
label ResetPoints = "Undo the points"
label Reroll = "Roll the bonus again"
label Decide = "Done"
label (ClassNeed c) = "(" ++ unwords (needs abilityShortEn c) ++ ")"
label (AbilitiesLine a) =
  "St" ++ show a.str ++ " IQ" ++ show a.iq ++ " Pi" ++ show a.piety
  ++ " Vi" ++ show a.vit ++ " Ag" ++ show a.agi ++ " Lu" ++ show a.luck
label ClassTitle = "Which class?"
label NameTitle = "Name? (up to 6 letters)"
label NameGuide = "Enter done  BS erase  Esc close"
label JoinTitle = "Who joins the party?"
label NobodyWaiting = "(nobody is waiting)"
label LeaveTitle = "Who leaves the party?"
label ChangeEntry = "Change class"
label AppraiseEntry = "Identify"
label (AppraiseTitle g) = "Identify what?  Gold " ++ show g ++ " G"
label NothingToAppraise = "(nothing unknown)"
label CampAppraise = "Identify (bishop)"
label BishopTitle = "What does the bishop identify?"
label (UncurseFor n) = "Lift curse " ++ show n ++ " G"
label (UnstoneFor n) = "Unstone " ++ show n ++ " G"
label SleepMark = " Slp"
label SilenceMark = " Sil"
label StoneMark = " Stn"
label ChangeWhoTitle = "Who changes class?"
label (ChangeToTitle a) = a ++ "'s new class (Lv1, spells kept)"
label DetailPickTitle = "Look at whom?"
label (DetailHead c l) = show c ++ "  level " ++ show l
label (DetailFight ac h d) = "AC " ++ show ac ++ "  hit " ++ (if h >= 0 then "+" else "") ++ show h ++ "  damage " ++ d
label (SlotLine s k) = slotEn s ++ " " ++ k
label (DetailXp x n) = "XP " ++ show x ++ "  next level in " ++ show (n `minus` x)
label (DetailStatus "") = "Status well"
label (DetailStatus m) = "Status" ++ m
label DetailSpells = "Spells"
label NoSpellsKnown = "(casts no spells)"
label DetailGuide = "BS back  Esc close"
label HistoryTitle = "Messages"
label HistoryGuide = "Up/Down scroll  Esc close"
label NoHistory = "(nothing yet)"
label WidenTerminal = "Please widen the terminal."
label HelpTitle = "Keys"
label HelpText = "w s Up Down  forward, back\na d L R      turn\nq e          step aside\nEnter x      look, go in\nc            camp (items, spells, members, order, quests, book, sleep)\nm            messages\no            options\nin battle    f fight p parry c cast i items r run\n             BS take back  v details\nEsc          quit"

export
placeName : Place -> String
placeName Overworld = "The Wilds"
placeName (Town b) = burgName b
placeName (Depth s n) = siteName s ++ " B" ++ show (S n)

export
className : Class -> String
className Fighter = "Ftr"
className Thief = "Thf"
className Priest = "Prs"
className Mage = "Mag"
className Samurai = "Sam"
className Lord = "Lrd"
className Ninja = "Nin"
className Bishop = "Bsh"

export
spellName : Spell -> String
spellName FireBolt = "Fire Bolt"
spellName IronSkin = "Iron Skin"
spellName Sleep = "Sleep Mist"
spellName Thunder = "Thunder"
spellName Return = "Return"
spellName Heal = "Heal"
spellName Prayer = "Prayer"
spellName Cure = "Cure"
spellName GreatHeal = "Great Heal"
spellName Blizzard = "Blizzard"
spellName Raise = "Raise"
spellName StoneCure = "Unstone"
spellName Clairvoyance = "Clairvoyance"
spellName HolyLight = "Holy Light"
spellName DeepHeal = "Deep Heal"
spellName HealCircle = "Healing Ring"
spellName FullHeal = "Restore"
spellName FullCircle = "Perfect Heal"
spellName FlameLance = "Flame Lance"
spellName Inferno = "Inferno"
spellName Meteor = "Meteor"
spellName Weaken = "Weaken"
spellName Haste = "Haste"
spellName Bless = "Bless"
spellName Sanctuary = "Sanctuary"

export
orderName : Order -> String
orderName (Fight _) = "Fight"
orderName Parry = "Parry"
orderName (Cast s _) = spellName s
orderName (UseItem i _) = itemName i

symbolText : Symbol -> String
symbolText Seven = "7"
symbolText Bar = "BAR"
symbolText Bell = "BEL"
symbolText Cherry = "CHR"
symbolText Blank = "---"

rankName : HandRank -> String
rankName NoHand = "Nothing"
rankName JacksOrBetter = "Jacks or better"
rankName TwoPair = "Two pair"
rankName ThreeOfAKind = "Three of a kind"
rankName Straight = "Straight"
rankName Flush = "Flush"
rankName FullHouse = "Full house"
rankName FourOfAKind = "Four of a kind"
rankName StraightFlush = "Straight flush"
rankName RoyalFlush = "Royal flush"

pocketColour : Nat -> String
pocketColour Z = "green"
pocketColour k = if elem k reds then "red" else "black"

export
noteText : Note -> String
noteText Bumped = "You bump into a wall."
noteText ThroughDoor = "Through the door."
noteText (Encounter [(k, n)]) = monsterName k ++ " ×" ++ show n ++ " appear!"
noteText (Encounter gs) = show (length gs) ++ " groups appear!"
noteText (Hit a k d) = a ++ " hits " ++ monsterName k ++ " for " ++ show d
noteText (Miss a k) = a ++ " misses"
noteText (SpellCast a s) = a ++ " casts " ++ spellName s
noteText (FoeHurt k d) = monsterName k ++ " takes " ++ show d
noteText (Healed a d) = a ++ " heals " ++ show d
noteText (Warded a w) = a ++ "'s AC +" ++ show w
noteText (PartyWarded w) = "Party AC +" ++ show w
noteText (Slept k 0) = monsterName k ++ " stay awake."
noteText (Slept k n) = show n ++ " " ++ monsterName k ++ " fall asleep."
noteText (Poisoned a) = a ++ " is poisoned"
noteText (Paralyzed a) = a ++ " is paralysed"
noteText (Cured a) = a ++ " is cured"
noteText Returned = "Back in the town."
noteText (Fizzled a) = a ++ "'s spell fizzles"
noteText (CannotCast a s) = a ++ " cannot cast " ++ spellName s ++ "."
noteText (Slain k) = monsterName k ++ " is slain"
noteText (FoeHit k a d) = monsterName k ++ " hits " ++ a ++ " for " ++ show d
noteText (FoeMiss k a) = monsterName k ++ " misses " ++ a
noteText (Fallen a) = a ++ " falls..."
noteText Escaped = "You got away."
noteText NoEscape = "No escape!"
noteText (Victory x g) = "Victory! XP " ++ show x ++ " Gold " ++ show g
noteText (LevelUp a l) = a ++ " reaches Lv" ++ show l ++ "!"
noteText (Grew a n) = a ++ "'s " ++ abilityEn n ++ " goes up."
noteText (Withered a n) = a ++ "'s " ++ abilityEn n ++ " fades with age."
noteText (DiedOfAge a) = a ++ " dies of old age..."
noteText (GoneForGood a) = a ++ " lived a full life and will not come back."
noteText TimeFlows = "An hourglass turns: everyone is a year older."
noteText (Retired a b) = a ++ " retires; " ++ b ++ " carries on."
noteText (NotOldEnough a) = a ++ " is not old enough to retire."
noteText (Rejuvenated a n) = a ++ " grows young again! (age " ++ show n ++ ")"
noteText (NoLevelToGive a) = a ++ " has no level to give the spring."
noteText GateShut = "An iron portcullis is down."
noteText CogDoorShut = "The door will not turn; a cog is missing from its works."
noteText CogFitted = "The brass cog fits; the door creaks open."
noteText RiddleDoorShut = "A riddle door. Face it and press Enter to answer."
noteText RiddleSolved = "Something clicks; the riddle door opens."
noteText RiddleWrong = "\"Wrong.\" An automaton steps out from beside the door!"
noteText LeverPulled = "The lever moves; somewhere a portcullis grinds."
noteText PlatePressed = "The floor sinks with a click."
noteText PlatesReset = "The floor jolts; every sunken plate rises again."
noteText PlatesDone = "The last plate sinks; somewhere a portcullis rises."
noteText ShutIn = "A portcullis crashes down behind you! You are shut in."
noteText ReturnJammed = "The whirr of the works scatters the power of return; nothing happens."
noteText (SlotStop ss n) = unwords (map symbolText ss) ++ (if n > 0 then "  You win " ++ show n ++ " G!" else "  No win.")
noteText (Dealt cs) = "Dealt: " ++ unwords (map cardText cs)
noteText (PokerShow cs r n) = unwords (map cardText cs) ++ "  " ++ rankName r ++ (if n > 0 then ": you win " ++ show n ++ " G!" else ".")
noteText (WheelStop k n) = "The ball drops into " ++ show k ++ " (" ++ pocketColour k ++ "). " ++ (if n > 0 then "You win " ++ show n ++ " G!" else "You lose.")
noteText RaidCome = "A raid! The watch bursts in: \"Nobody move!\""
noteText (Imprisoned n) = "The watch takes " ++ show n ++ " G and throws you in jail."
noteText FledTown = "You shake off the watch and flee Raul."
noteText (BannedGate n) = "Gatekeeper: \"You're wanted here. Not for " ++ show n ++ " more days.\""
noteText (Drank a k p) = a ++ " downs cup " ++ show k ++ ". The prize is " ++ show p ++ " G."
noteText (Collapsed a k d) = a ++ " falls at cup " ++ show k ++ (if d then ", never to rise again..." else ".")
noteText (DrinkPaid p) = "You take the drinking prize of " ++ show p ++ " G."
noteText (Click a n) = "Click. " ++ a ++ " lives, and wins " ++ show n ++ " G."
noteText (Shot a) = "BANG. " ++ a ++ " falls..."
noteText (ArenaBout k) = "The arena, round " ++ show k ++ "!"
noteText (ArenaWon k p) = "Round " ++ show k ++ " won! The purse is " ++ show p ++ " G."
noteText (ArenaChampion p) = "All five rounds won! The champion takes " ++ show p ++ " G."
noteText ArenaLost = "Beaten, you are carried out of the arena. The purse is lost."
noteText ArenaLeft = "You leave the arena. The purse is lost."
noteText (ArenaPaid p) = "You take the arena's purse of " ++ show p ++ " G."
noteText NotAllFit = "Bookmaker: \"Nobody fights here who can't stand.\""
noteText RoundWon = "The round is won!"
noteText PulledToday = "Bookmaker: \"One spin of the cylinder a day. Come back tomorrow.\""
noteText (Closed f) = "The door of " ++ facilityName f ++ " is shut (open " ++ (if f == Casino || f == Den then "5 pm to 5 am" else "5 am to 7 pm") ++ ")."
noteText (PhaseTurned Dawn) = "The eastern sky grows pale."
noteText (PhaseTurned Day) = "The sun is up."
noteText (PhaseTurned Dusk) = "The sun sinks; the sky turns red."
noteText (PhaseTurned Night) = "Night falls. Monsters are abroad."
noteText (AgedByTouch a) = "The Time Wraith's touch ages " ++ a ++ " a year!"
noteText (Critical a k) = a ++ " strikes the " ++ monsterName k ++ " in a vital spot!"
noteText (ClassChanged a c) = a ++ " becomes a " ++ show c ++ "."
noteText (CurseStruck a k) = "The " ++ gearName k ++ " is cursed! " ++ a ++ " cannot take it off."
noteText (StuckCursed a k) = a ++ "'s " ++ gearName k ++ " is cursed and will not come off."
noteText (Appraised k) = "It is a " ++ gearName k ++ "."
noteText (AppraiseFailed a) = a ++ " cannot tell what it is."
noteText NoBishop = "No bishop can identify it."
noteText (Uncursed a) = "The temple lifts the curse; " ++ a ++ "'s cursed gear crumbles."
noteText Wiped = "The party is wiped out..."
noteText Unlocked = "The iron key opens the door."
noteText LockedDoor = "The door is locked."
noteText SealedDoor = "A strange seal holds the door shut."
noteText (BarredDoor Men) = "\"Men only\" is carved on the door; it will not open."
noteText (BarredDoor Women) = "\"Women only\" is carved on the door; it will not open."
noteText (BarredDoor Young) = "\"The young only\" is carved on the door; it will not open."
noteText (BarredDoor Elder) = "\"The old only\" is carved on the door; it will not open."
noteText (GateBarred Garm) = "Gatekeeper: \"Garm is a town of men. No women pass.\""
noteText (GateBarred Selene) = "Gatekeeper: \"Selene is a town of women. Good day, sirs.\""
noteText (GateBarred b) = "The gate of " ++ burgName b ++ " is shut."
noteText (Bathed a Male) = a ++ " steps into the fountain... and comes out a man!"
noteText (Bathed a Female) = a ++ " steps into the fountain... and comes out a woman!"
noteText Unsealed = "The Ancient Orb shines and the seal breaks."
noteText DragonRoars = "The dragon wakes in its lair!"
noteText (GuardianStands k) = monsterName k ++ " bars the way!"
noteText SpringSealed = "The Spring Keeper sleeps. Slay the succubus and the incubus to wake it."
noteText SpringAwakens = "Both fiends have fallen. Deep in the Spring, its keeper wakes."
noteText NoFleeing = "There is no running from the dragon!"
noteText (Breath k) = monsterName k ++ " breathes fire!"
noteText (ColdBreath k) = monsterName k ++ " breathes frost!"
noteText Warped = "The floor glows and you are carried away!"
noteText FellThrough = "The floor gives way! You fall to the level below."
noteText InDarkness = "It is pitch dark here."
noteText MapRevealed = "The map of this level comes to mind."
noteText (Chilled a d) = a ++ " is frozen for " ++ show d
noteText (FellAsleep a) = a ++ " falls asleep"
noteText (Silenced a) = a ++ " is silenced"
noteText (Petrified a) = a ++ " turns to stone!"
noteText (Unpetrified a) = a ++ " is flesh again."
noteText (Drained a l) = a ++ " loses a level (Lv" ++ show l ++ ")"
noteText (SleepMist k) = monsterName k ++ " casts a sleep mist"
noteText (Gaze k) = monsterName k ++ "'s eyes flash"
noteText (DeadlyBlow k) = monsterName k ++ " swings a deadly blow!"
noteText (Burned a d) = a ++ " is burned for " ++ show d
noteText (FoeBolt k a d) = monsterName k ++ "'s fire bolt hits " ++ a ++ " for " ++ show d
noteText (Regenerated k) = monsterName k ++ "'s wounds close"
noteText DragonSlain = "The dragon is slain! You take its fang."
noteText (Raised a) = a ++ " lives again."
noteText (TrapAvoided a) = a ++ " spots a trap and avoids it."
noteText TrapSprung = "A trap!"
noteText (TrapHurt a d) = a ++ " takes " ++ show d
noteText (Disarmed a) = a ++ " disarms the chest."
noteText (NeedleHurt a d) = "A needle hits " ++ a ++ " for " ++ show d
noteText (FoundGold n) = "Found " ++ show n ++ " G."
noteText (FoundItem i) = "Found " ++ itemName i ++ "!"
noteText NothingHere = "Nothing here."
noteText (Entered Overworld) = "You step out into the open."
noteText (Entered p) = "You enter " ++ placeName p ++ "."
noteText (AtDoor f) = "The door of " ++ facilityName f ++ ". Enter to go in."
noteText (NotHere f) = "That is done at " ++ facilityName f ++ "."
noteText (Lodged r n) =
  "A night in the " ++ roomEn r ++ " (" ++ (if n == 0 then "free" else show n ++ " G") ++ "). "
  ++ (case r of
        Stables => "SP is back."
        Suite => "Every wound is healed."
        _ => "Wounds are partly healed.")
noteText (Treated a) = a ++ " is well again."
noteText (NoTreatment a) = a ++ " needs no care."
noteText (Sold i n) = "Sold " ++ itemName i ++ " for " ++ show n ++ " G."
noteText (TookOff a k) = a ++ " takes off the " ++ gearName k ++ "."
noteText (UsedAntidote a) = a ++ " drinks an antidote. The poison is gone."
noteText (NotPoisoned a) = a ++ " is not poisoned."
noteText (Recruited a) = a ++ " is ready at the tavern."
noteText (Joined a) = a ++ " joins the party."
noteText (LeftParty a) = a ++ " waits at the tavern."
noteText (Resisted a) = a ++ " is lucky and shrugs it off"
noteText (Dodged a) = a ++ " is lucky and dodges the trap."
noteText (NotQualified c) = "Those abilities do not make a " ++ show c ++ "."
noteText (Story n) = storyEn n
noteText (QuestTaken q) = "You take the quest: " ++ questEn q ++ "."
noteText (QuestNotOffered q) = "The quest " ++ questEn q ++ " is not on offer."
noteText QuestsFull = "You can take no more than " ++ show questLimit ++ " quests."
noteText (QuestProgress q n) = questEn q ++ " " ++ show n ++ "/" ++ show (questGoal q)
noteText (QuestDone q g x) = "Quest done: " ++ questEn q ++ "! " ++ show g ++ " G and " ++ show x ++ " XP"
noteText NoQuestDone = "There is no quest to report."
noteText (AtPerson p) = "The " ++ personEn p ++ " is here. (Enter to talk)"
noteText (Talk p n) = talkEn p n
noteText WritingHere = "Words are carved on the wall. (Enter to read)"
noteText (Inscription n) = "It reads: \"" ++ writingEn n ++ "\""
noteText HerbsHere = "Herbs grow here. (Enter to pick)"
noteText PickedHerb = "You pick a bunch of herbs."
noteText HerbsGone = "The herbs here were picked not long ago."
noteText (UsedHerb a d) = "A herb heals " ++ a ++ " for " ++ show d
noteText BadName = "That name will not do."
noteText (NameTaken a) = "There is already a " ++ a ++ "."
noteText TavernFull = "The tavern is full (12 at most)."
noteText PartyFull = "A party has at most 6."
noteText LastMember = "Nobody able to act would be left."
noteText (Camped d) = "A night in the open. Morning of day " ++ show d ++ "."
noteText (PoisonAche a) = "The poison keeps " ++ a ++ " awake; " ++ a ++ " weakens."
noteText Ambushed = "Monsters come in the night!"
noteText InTown = "A street of the town. Press Enter at a door to go in."
noteText (UsedPotion a d) = "A potion heals " ++ a ++ " " ++ show d
noteText (UsedItem "" i) = "Used the " ++ itemName i ++ "."
noteText (UsedItem a i) = a ++ " uses the " ++ itemName i ++ "."
noteText (ItemGone a i) = "No " ++ itemName i ++ " is left for " ++ a ++ "."
noteText (SpRestored a n) = a ++ " regains " ++ show n ++ " SP."
noteText (NoneLeft i) = "You have no " ++ itemName i ++ "."
noteText (Unneeded a i) = a ++ " puts the " ++ itemName i ++ " away unused."
noteText (Weakened k) = "The " ++ monsterName k ++ "'s guard is broken."
noteText PartyHasted = "The party moves faster."
noteText PartyBlessed = "A blessing rests on the party."
noteText Sanctified = "A sanctuary keeps the monsters away for a while."
noteText SanctuaryFaded = "The sanctuary fades."
noteText NoPotion = "No potions."
noteText NoNeed = "Nobody is hurt."
noteText (Revived a) = a ++ " lives again!"
noteText (CannotAfford a n) = "Reviving " ++ a ++ " costs " ++ show n ++ " G."
noteText Triumphed = "You slew the dragon and brought back its fang! Victory!"
noteText (Bought i) = "Bought " ++ itemName i ++ "."
noteText (TooPoor n) = "Not enough gold (" ++ show n ++ " G)."
noteText (Equipped a k) = a ++ " equips " ++ gearName k ++ "."
noteText (CannotEquip a k) = a ++ " cannot use " ++ gearName k ++ "."

export
dirName : Dir -> String
dirName North = "North"
dirName East = "East"
dirName South = "South"
dirName West = "West"

export
exploreGuide : String
exploreGuide = "wasd move Enter look/enter c camp m log ? keys"

export
menuGuide : String
menuGuide = "1-9 choose  BS back  Esc close"

export
shopTitle : Nat -> String
shopTitle gold = "Shop  Gold " ++ show gold ++ " G"

export
itemsTitle : String
itemsTitle = "Items"

export
noItems : String
noItems = "(nothing)"

export
giveTitle : Item -> String
giveTitle i = itemName i ++ ": to whom?"

export
casterTitle : String
casterTitle = "Who casts?"

export
spellsTitle : String -> String
spellsTitle who = who ++ "'s spells"

export
targetTitle : Spell -> String
targetTitle s = spellName s ++ ": on whom?"

export
noSpells : String
noSpells = "(no spell to cast now)"

export
defeatGuide : String
defeatGuide = "n new game  m log  Esc quit"

||| The inventory in a few cells: counts of potions and keys, and the orb.
export
inventoryText : List Item -> String
inventoryText items =
  let potions = length (filter (== Potion) items)
      keys = length (filter (== IronKey) items)
  in (if potions > 0 then " Pot" ++ show potions else "")
     ++ (if keys > 0 then " Key" else "")
     ++ (if elem Orb items then " Orb" else "")
     ++ (if elem DragonFang items then " Fang" else "")

export
place : Place -> Int -> Int -> String
place f x y = placeName f ++ "  Pos " ++ show x ++ "," ++ show y

export
heading : Dir -> Nat -> Nat -> Nat -> String
heading d steps day m = "Day " ++ show day ++ " " ++ clockText m ++ " " ++ dirName d ++ " Steps " ++ show steps

export
dead : String
dead = "dead"

export
poisonMark : String
poisonMark = " Psn"

export
paralysisMark : String
paralysisMark = " Par"

export
roundTitle : Nat -> String
roundTitle r = "Round " ++ show r

export
groupLine : Nat -> MonsterKind -> Nat -> Nat -> String
groupLine i k n a = show i ++ " " ++ monsterName k ++ " ×" ++ show n ++ (if a > 0 then " (" ++ show a ++ " asleep)" else "")

export
groupTitle : String
groupTitle = "Which group?"

export
asksOrder : String -> String
asksOrder who = who ++ ", your order?"

export
fightKey, parryKey, castKey, runKey, battleHelp : String
fightKey = "f fight"
parryKey = "p parry"
castKey = "c cast"
runKey = "r run"
battleHelp = "BS undo  ? keys"

export
partyNames : List String
partyNames = ["Aldo", "Belka", "Gou", "Sion", "Mira", "Nero"]

export
farewell : String
farewell = "You leave the labyrinth."

export
argError : ArgError -> String
argError (BadSeed s) = "--seed needs a non-negative integer: " ++ s
argError (BadLang s) = "--lang needs en or ja: " ++ s
argError (BadColor s) = "--color needs truecolor or 256: " ++ s
argError (UnknownArg s) = "Unknown option: " ++ s ++ " (use --seed N, --lang en|ja, --color truecolor|256, --new)"

export
optionsTitle : String
optionsTitle = "Options"

export
languageLabel : String
languageLabel = "Language (言語)"

export
writeFailed : String -> String
writeFailed e = "Could not write: " ++ e

export
noTerminal : String -> String
noTerminal e = "Could not open the terminal: " ++ e

||| The size of a terminal too small for the screen, and the size it needs.
export
terminalSize : (cols, rows, minCols, minRows : Int) -> String
terminalSize c r mc mr = "It is " ++ show c ++ " x " ++ show r ++ "; the game needs " ++ show mc ++ " x " ++ show mr ++ " or more."

export
langName : String
langName = "English"

export
saveUnreadable : String
saveUnreadable = "The save could not be read; it is kept as save.bak and a new game begins."

export
colorLabel : String
colorLabel = "Colours (色)"

export
colorName : ColorMode -> String
colorName TrueColor = "TrueColor"
colorName Ansi256 = "256 colours"
