||| The words of the town's menus, named so each language can say them.
module LambdaCrawl.App.Label

import LambdaCrawl.Core.Class
import LambdaCrawl.Core.Race
import LambdaCrawl.Core.Quest
import LambdaCrawl.Core.Dungeon
import LambdaCrawl.Core.Gear
import LambdaCrawl.Core.Monster

%default total

public export
data Label
  = InnTitle Nat          -- the gold
  | StayFor Room Nat      -- the room and the price of the night
  | BuyEntry
  | SellEntry
  | SellTitle Nat         -- the gold
  | NothingToSell
  | TempleTitle Nat       -- the gold
  | ReviveFor Nat
  | TreatFor Nat
  | Healthy
  | CampTitle Nat         -- the day
  | CampItems
  | CampSpells
  | CampMembers
  | CampBook
  | BookTitle Nat Nat           -- kinds met, kinds in all
  | TallyDays Nat Nat           -- days, steps
  | TallyFights Nat Nat Nat     -- battles, won, fled
  | TallySlain Nat Nat Nat Nat      -- slain, fallen, wiped, gold won
  | BookUnknown
  | BookNext                    -- to the book's second page
  | BookPrev                    -- back to its first
  | BookMet Nat Nat             -- times met, slain
  | BookStats String Int Nat Nat    -- hit dice, AC, experience, gold
  | BookAttack Int String Int Nat Nat  -- to hit, damage dice, speed, smallest and largest group
  | BookHint Nat                -- more to slay before the book tells more
  | MonsterLore MonsterKind
  | CampSleep
  | CampBreak
  | TakeOff String              -- what is taken off
  | ItemKey                     -- the battle key for items
  | BattleItemsTitle String     -- who uses an item
  | GearPickTitle String Slot   -- whose, which slot
  | NoGearToUse
  | TavernTitle Nat Nat   -- in the party, waiting
  | RecruitEntry
  | JoinEntry
  | LeaveEntry
  | OrderEntry
  | OrderTitle (Maybe String)  -- the member being moved
  | RowMark Bool                -- in the front row or not
  | ClassTitle
  | RaceTitle
  | QuestBoardEntry
  | ReportEntry
  | QuestBoardTitle Nat   -- quests taken
  | QuestLogTitle
  | CampQuests
  | NoQuests
  | QuestName Quest
  | QuestGoalText Quest
  | QuestShort Quest      -- the goal in a few words, for the board
  | DoneCount Nat
  | QuestPayText Nat Nat  -- gold, experience
  | TakenMark
  | WaitMark Nat          -- days until a quest comes back
  | DoneMark
  | EpilogueLine Nat      -- the ending, a line of the map panel at a time
  | RaceName Race
  | SexTitle
  | FountainTitle
  | RiddleTitle
  | CasinoTitle Nat
  | SlotEntry
  | PokerEntry
  | RouletteEntry
  | StakeEntry Nat
  | SlotTitle Nat
  | SlotTable Nat
  | PokerTitle Nat
  | PokerTable1
  | PokerTable2
  | HoldTitle Nat
  | NoHand
  | HeldMark
  | DrawEntry
  | RouletteTitle Nat
  | BetTitle Nat
  | BetName Nat
  | NumberTitle
  | NumberGuide
  | RaidGuide
  | DenTitle Nat
  | DrinkEntry
  | ArenaEntry
  | TriggerEntry
  | DrinkWhoTitle
  | VitShort Int
  | DrinkTitle String Nat Nat
  | MoreCup Nat Nat
  | StopCup Nat
  | FirstCup Nat
  | ArenaTitle Nat
  | ArenaEnterEntry
  | ArenaTable
  | ArenaBetween Nat Nat
  | ArenaNextEntry Nat
  | ArenaQuitEntry Nat
  | TriggerWhoTitle
  | TriggerStakeTitle
  | RiddleAsk Nat Nat     -- riddle, line
  | RiddleChoice Nat Nat  -- riddle, answer
  | YouthTitle
  | RetireEntry
  | RetireWhoTitle
  | HeirTitle String
  | SexName Sex
  | SexMark Sex
  | AgeYears Nat
  | StatsTitle Race Int   -- the race, the bonus points left
  | AbilityName Nat       -- in screen order
  | ResetPoints
  | Reroll
  | Decide
  | ClassNeed Class       -- what the class asks of the abilities
  | AbilitiesLine Abilities
  | ClassFull Class      -- the class named in full
  | NameTitle
  | NameGuide
  | JoinTitle
  | NobodyWaiting
  | LeaveTitle
  | AppraiseEntry
  | AppraiseTitle Nat     -- the gold
  | NothingToAppraise
  | CampAppraise
  | BishopTitle
  | UncurseFor Nat
  | UnstoneFor Nat
  | SleepMark
  | SilenceMark
  | StoneMark
  | ChangeEntry
  | ChangeWhoTitle
  | ChangeToTitle String  -- the member's name
  | DetailPickTitle
  | DetailHead Class Nat          -- class and level
  | DetailFight Int Int String    -- AC, to-hit bonus, damage dice
  | SlotLine Slot String          -- a slot and what is in it
  | DetailXp Nat Nat              -- experience, the next level at
  | DetailStatus String           -- the marks, or "" when well
  | DetailSpells                  -- the heading of the spells
  | NoSpellsKnown
  | DetailGuide
  | HistoryTitle
  | HistoryGuide
  | NoHistory
  | WidenTerminal                 -- the terminal is too small for the screen
  | HelpTitle
  | HelpText                      -- the key list, a line per key
