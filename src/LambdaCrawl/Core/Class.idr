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

public export
Show Class where
  show Fighter = "Fighter"
  show Thief = "Thief"
  show Priest = "Priest"
  show Mage = "Mage"

||| Every class, in the order the tavern offers them.
export
allClasses : List Class
allClasses = [Fighter, Thief, Priest, Mage]
