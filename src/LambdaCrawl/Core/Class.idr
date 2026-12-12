||| The classes a member can have.
module LambdaCrawl.Core.Class

%default total

public export
data Class = Fighter | Thief | Priest | Mage

public export
Eq Class where
  Fighter == Fighter = True
  Thief == Thief = True
  Priest == Priest = True
  Mage == Mage = True
  _ == _ = False
