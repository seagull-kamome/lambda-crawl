||| The games of Raul's casino: the slot machine, Jacks or Better poker
||| and the roulette wheel.  Every game pays a little less than it takes
||| in the long run.
module LambdaCrawl.Core.Casino

import Data.List
import LambdaCrawl.Core.Rng

%default total

||| The stakes a table takes.
public export
stakes : List Nat
stakes = [10, 50, 100, 500]

-------------------------------------------------------------------------------
-- The slot machine

public export
data Symbol = Seven | Bar | Bell | Cherry | Blank

public export
Eq Symbol where
  Seven == Seven = True
  Bar == Bar = True
  Bell == Bell = True
  Cherry == Cherry = True
  Blank == Blank = True
  _ == _ = False

public export
Show Symbol where
  show Seven = "Seven"
  show Bar = "Bar"
  show Bell = "Bell"
  show Cherry = "Cherry"
  show Blank = "Blank"

||| The ten stops of every reel.
export
reel : List Symbol
reel = [Seven, Bar, Bar, Bell, Bell, Bell, Cherry, Cherry, Cherry, Blank]

||| Spin the three reels.
export
spinReels : Rng -> (List Symbol, Rng)
spinReels r0 =
  let (a, r1) = stop r0
      (b, r2) = stop r1
      (c, r3) = stop r2
  in ([a, b, c], r3)
  where
    stop : Rng -> (Symbol, Rng)
    stop r = let (i, r') = uniform 10 r in (maybe Blank id (getAt i reel), r')

||| What three stops pay, as a multiple of the stake.
export
slotPay : List Symbol -> Nat
slotPay [a, b, c] =
  if a == b && b == c then triple a
  else if length (filter (== Cherry) [a, b, c]) == 2 then 2 else 0
  where
    triple : Symbol -> Nat
    triple Seven = 50
    triple Bar = 20
    triple Bell = 10
    triple Cherry = 5
    triple Blank = 0
slotPay _ = 0

-------------------------------------------------------------------------------
-- Poker

public export
data Suit = Spades | Hearts | Diamonds | Clubs

public export
Eq Suit where
  Spades == Spades = True
  Hearts == Hearts = True
  Diamonds == Diamonds = True
  Clubs == Clubs = True
  _ == _ = False

||| A card: its rank (2 to 14, the ace high) and suit.
public export
record Card where
  constructor MkCard
  rank : Nat
  suit : Suit

public export
Eq Card where
  a == b = a.rank == b.rank && a.suit == b.suit

||| A card in four characters at most: rank then suit, in plain letters,
||| e.g. "10H" or "AS".
export
cardText : Card -> String
cardText c = rankText c.rank ++ suitText c.suit
  where
    rankText : Nat -> String
    rankText 11 = "J"
    rankText 12 = "Q"
    rankText 13 = "K"
    rankText 14 = "A"
    rankText n = show n
    suitText : Suit -> String
    suitText Spades = "S"
    suitText Hearts = "H"
    suitText Diamonds = "D"
    suitText Clubs = "C"

public export
Show Card where
  show = cardText

||| The 52 cards.
export
deck : List Card
deck = [MkCard r s | s <- [Spades, Hearts, Diamonds, Clubs], r <- [2 .. 14]]

||| `n` different cards off the shuffled deck.
export
drawCards : Nat -> Rng -> (List Card, Rng)
drawCards n r = go n deck r
  where
    go : Nat -> List Card -> Rng -> (List Card, Rng)
    go Z _ r = ([], r)
    go (S k) left r =
      let (i, r1) = uniform (length left) r
      in case getAt i left of
           Nothing => ([], r1)
           Just c => let (cs, r2) = go k (deleteAt' i left) r1 in (c :: cs, r2)
      where
        deleteAt' : Nat -> List Card -> List Card
        deleteAt' _ [] = []
        deleteAt' Z (_ :: xs) = xs
        deleteAt' (S j) (x :: xs) = x :: deleteAt' j xs

public export
data HandRank = NoHand | JacksOrBetter | TwoPair | ThreeOfAKind | Straight | Flush
  | FullHouse | FourOfAKind | StraightFlush | RoyalFlush

public export
Show HandRank where
  show NoHand = "NoHand"
  show JacksOrBetter = "JacksOrBetter"
  show TwoPair = "TwoPair"
  show ThreeOfAKind = "ThreeOfAKind"
  show Straight = "Straight"
  show Flush = "Flush"
  show FullHouse = "FullHouse"
  show FourOfAKind = "FourOfAKind"
  show StraightFlush = "StraightFlush"
  show RoyalFlush = "RoyalFlush"

public export
Eq HandRank where
  a == b = show a == show b

||| What a hand of five is.
export
rankHand : List Card -> HandRank
rankHand cs =
  let rs = sort (map (.rank) cs)
      counts = reverse (sort (map (\r => length (filter (== r) rs)) (nub rs)))
      flush = case cs of
                (c :: rest) => all (\d => d.suit == c.suit) rest
                [] => False
      straight = length (nub rs) == 5
                 && (maybe False id (do lo <- head' rs; hi <- last' rs; pure ((hi `minus` lo) == 4))
                     || rs == [2, 3, 4, 5, 14])
  in if straight && flush then (if rs == [10, 11, 12, 13, 14] then RoyalFlush else StraightFlush)
     else if counts == [4, 1] then FourOfAKind
     else if counts == [3, 2] then FullHouse
     else if flush then Flush
     else if straight then Straight
     else if counts == [3, 1, 1] then ThreeOfAKind
     else if counts == [2, 2, 1] then TwoPair
     else if counts == [2, 1, 1, 1] && any (\r => r >= 11 && length (filter (== r) rs) == 2) rs then JacksOrBetter
     else NoHand

||| The 8/5 table: what a hand pays, as a multiple of the stake.
export
pokerPay : HandRank -> Nat
pokerPay NoHand = 0
pokerPay JacksOrBetter = 1
pokerPay TwoPair = 2
pokerPay ThreeOfAKind = 3
pokerPay Straight = 4
pokerPay Flush = 5
pokerPay FullHouse = 8
pokerPay FourOfAKind = 25
pokerPay StraightFlush = 50
pokerPay RoyalFlush = 250

||| Keep the held cards of the first five, and fill the others in turn
||| from the five dealt after them.
export
drawHand : List Bool -> List Card -> List Card
drawHand holds cards = go holds (take 5 cards) (drop 5 cards)
  where
    go : List Bool -> List Card -> List Card -> List Card
    go (True :: hs) (c :: cs) spare = c :: go hs cs spare
    go (False :: hs) (_ :: cs) (s :: spare) = s :: go hs cs spare
    go (False :: hs) (c :: cs) [] = c :: go hs cs []
    go [] cs _ = cs
    go _ [] _ = []

-------------------------------------------------------------------------------
-- Roulette

public export
data Bet = OnRed | OnBlack | OnOdd | OnEven | OnNumber Nat

public export
Eq Bet where
  OnRed == OnRed = True
  OnBlack == OnBlack = True
  OnOdd == OnOdd = True
  OnEven == OnEven = True
  OnNumber a == OnNumber b = a == b
  _ == _ = False

public export
Show Bet where
  show OnRed = "OnRed"
  show OnBlack = "OnBlack"
  show OnOdd = "OnOdd"
  show OnEven = "OnEven"
  show (OnNumber n) = "OnNumber " ++ show n

||| The red pockets; 0 is green, the rest black.
export
reds : List Nat
reds = [1, 3, 5, 7, 9, 12, 14, 16, 18, 19, 21, 23, 25, 27, 30, 32, 34, 36]

||| Spin the wheel: a pocket from 0 to 36.
export
spinWheel : Rng -> (Nat, Rng)
spinWheel = uniform 37

odd : Nat -> Bool
odd Z = False
odd (S k) = not (odd k)

||| What a bet pays when the ball stops in pocket `n`, as a multiple of
||| the stake.
export
wheelPay : Bet -> Nat -> Nat
wheelPay _ Z = 0
wheelPay (OnNumber k) n = if k == n then 36 else 0
wheelPay OnRed n = if elem n reds then 2 else 0
wheelPay OnBlack n = if elem n reds then 0 else 2
wheelPay OnOdd n = if odd n then 2 else 0
wheelPay OnEven n = if odd n then 0 else 2
