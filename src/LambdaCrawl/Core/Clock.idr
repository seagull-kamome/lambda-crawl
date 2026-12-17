||| The time of day: minutes from midnight, 0 to 1439, and the four parts
||| of the day they fall in.
module LambdaCrawl.Core.Clock

%default total

public export
data Phase = Dawn | Day | Dusk | Night

public export
Eq Phase where
  Dawn == Dawn = True
  Day == Day = True
  Dusk == Dusk = True
  Night == Night = True
  _ == _ = False

public export
Show Phase where
  show Dawn = "Dawn"
  show Day = "Day"
  show Dusk = "Dusk"
  show Night = "Night"

||| The minutes in a day, and the morning the party wakes to.
export
minutesPerDay, morning : Nat
minutesPerDay = 1440
morning = 360

||| Dawn from 5 to 8, day to 17, dusk to 19, then night.
export
phaseOf : Nat -> Phase
phaseOf m =
  if m >= 300 && m < 480 then Dawn
  else if m >= 480 && m < 1020 then Day
  else if m >= 1020 && m < 1140 then Dusk
  else Night

||| The time as "HH:MM".
export
clockText : Nat -> String
clockText m =
  let i = cast {to = Integer} m
  in two (i `div` 60) ++ ":" ++ two (i `mod` 60)
  where
    two : Integer -> String
    two n = if n < 10 then "0" ++ show n else show n
