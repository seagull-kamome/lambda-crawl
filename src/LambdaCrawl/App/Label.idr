||| The words of the town's menus, named so each language can say them.
module LambdaCrawl.App.Label

import LambdaCrawl.Core.Class

%default total

public export
data Label
  = InnTitle Nat          -- the gold
  | StayFor Nat           -- the price of the night
  | BuyEntry
  | SellEntry
  | SellTitle Nat         -- the gold
  | NothingToSell
  | TempleTitle Nat       -- the gold
  | ReviveFor Nat
  | TreatFor Nat
  | Healthy
  | TakeOffEntry
  | TakeOffTitle
  | TakeOffFrom String    -- whose gear
  | TavernTitle Nat Nat   -- in the party, waiting
  | RecruitEntry
  | JoinEntry
  | LeaveEntry
  | ClassTitle
  | ClassFull Class      -- the class named in full
  | NameTitle
  | NameGuide
  | JoinTitle
  | NobodyWaiting
  | LeaveTitle
