||| The only source of randomness: a xoroshiro128+ generator seeded through
||| splitmix64.  The same seed and the same commands give the same run.
module LambdaCrawl.Core.Rng

import Data.Bits

%default total

public export
record Rng where
  constructor MkRng
  s0, s1 : Bits64

public export
Eq Rng where
  MkRng a b == MkRng c d = a == c && b == d

splitmix64 : Bits64 -> (Bits64, Bits64)
splitmix64 state =
  let state' = state + 0x9e3779b97f4a7c15
      z1 = (state' `xor` (state' `shiftR` 30)) * 0xbf58476d1ce4e5b9
      z2 = (z1 `xor` (z1 `shiftR` 27)) * 0x94d049bb133111eb
  in (z2 `xor` (z2 `shiftR` 31), state')

export
fromSeed : Bits64 -> Rng
fromSeed seed =
  let (a, seed') = splitmix64 seed
      (b, _) = splitmix64 seed'
  in MkRng a b

rotl24, rotl37 : Bits64 -> Bits64
rotl24 x = (x `shiftL` 24) .|. (x `shiftR` 40)
rotl37 x = (x `shiftL` 37) .|. (x `shiftR` 27)

export
next64 : Rng -> (Bits64, Rng)
next64 (MkRng s0 s1) =
  let result = s0 + s1
      s1' = s1 `xor` s0
      s0' = rotl24 s0 `xor` s1' `xor` (s1' `shiftL` 16)
  in (result, MkRng s0' (rotl37 s1'))

||| A number in `0 .. n - 1`; 0 when `n` is 0.  The modulo bias is far
||| below anything a game can notice for the small `n` used here.
export
uniform : Nat -> Rng -> (Nat, Rng)
uniform Z g = (Z, g)
uniform n g =
  let (v, g') = next64 g
  in (cast ((v `shiftR` 11) `mod` cast n), g')

||| The sum of `count` dice with `sides` sides each, plus `bonus`.
public export
record Dice where
  constructor MkDice
  count : Nat
  sides : Nat
  bonus : Int

export
roll : Dice -> Rng -> (Int, Rng)
roll (MkDice c s b) g = go c b g
  where
    go : Nat -> Int -> Rng -> (Int, Rng)
    go Z acc g = (acc, g)
    go (S k) acc g = let (v, g') = uniform s g in go k (acc + cast v + 1) g'

||| `True` with probability `num / den`.
export
chance : Nat -> Nat -> Rng -> (Bool, Rng)
chance num den g = let (v, g') = uniform den g in (v < num, g')

||| A uniformly chosen element.
export
pick : List a -> Rng -> (Maybe a, Rng)
pick xs g = let (i, g') = uniform (length xs) g in (go i xs, g')
  where
    go : Nat -> List a -> Maybe a
    go _ [] = Nothing
    go Z (x :: _) = Just x
    go (S k) (_ :: rest) = go k rest
