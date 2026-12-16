||| The classes a member can have.
module LambdaCrawl.Core.Class

%default total

public export
data Class = Fighter | Thief | Priest | Mage | Samurai | Lord | Ninja | Bishop

public export
Eq Class where
  Fighter == Fighter = True
  Thief == Thief = True
  Priest == Priest = True
  Mage == Mage = True
  Samurai == Samurai = True
  Lord == Lord = True
  Ninja == Ninja = True
  Bishop == Bishop = True
  _ == _ = False

public export
Show Class where
  show Fighter = "Fighter"
  show Thief = "Thief"
  show Priest = "Priest"
  show Mage = "Mage"
  show Samurai = "Samurai"
  show Lord = "Lord"
  show Ninja = "Ninja"
  show Bishop = "Bishop"

||| Every class, in the order the tavern offers them.
export
allClasses : List Class
allClasses = [Fighter, Thief, Priest, Mage, Samurai, Lord, Ninja, Bishop]
