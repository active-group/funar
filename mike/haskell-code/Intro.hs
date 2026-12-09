{-# LANGUAGE InstanceSigs #-}
module Intro where

import Prelude hiding (Semigroup, Monoid)

x :: Integer
x = 23 + 42

y :: Integer
y = x * 2

-- Zahl verdoppelt
double :: Integer -> Integer

-- >>> double 23
-- 46

-- double = \ x -> x * 2
double x = x * 2

doublePlus :: Integer -> Integer
doublePlus x =
 let d = x * 2
     q = d + d
 in d + q + x

doubleTimes :: Integer -> Integer -> Integer
doubleTimes = \ x -> \ y -> x * 2 * y 

doubleTimes' :: (Integer, Integer) -> Integer
doubleTimes'(x, y) = x * 2 * y

-- Haustier ist eins der folgenden:
-- - Hund -ODER-
-- - Katze -ODER-
-- - Schlange
-- neuer Typ:
data Pet =
    Dog
  | Cat
  | Snake
  deriving (Eq, Show) -- macht Instanz für Eq

{-
instance Eq Pet where
    (==) :: Pet -> Pet -> Bool
    (==) Dog Dog = True
    (==) Cat Cat = True
    (==) Snake Snake = True
    (==) _ _ = False
-}

-- Ist Haustier niedlich?
isCute :: Pet -> Bool

-- >>> isCute Dog
-- True
-- >>> isCute Snake
-- False

{-
isCute pet =
    case pet of
        Dog -> True
        Cat -> True
        Snake -> False
-}
isCute Dog = True
isCute Cat = True
isCute Snake = False

-- Gürteltier hat folgende Eigenschaften:
-- - lebendig -ODER- tot?
-- - Gewicht

data Liveness = Alive | Dead
  deriving Show

-- Typ-Alias
type Weight = Integer

{-
data Dillo =
    MkDillo {
        dilloLiveness :: Liveness,
        dilloWeight :: Weight
    }
    deriving Show

-- lebendiges Gürteltier, 10kg
dillo1 :: Dillo
dillo1 = MkDillo { dilloLiveness = Alive, dilloWeight = 10 }

-- totes Gürteltier, 8kg
dillo2 :: Dillo
dillo2 = MkDillo Dead 8

-- >>> dilloLiveness dillo1
-- Alive
-- >>> dilloWeight dillo2
-- 8

-- Gürteltier überfahren
runOverDillo :: Dillo -> Dillo

-- >>> runOverDillo dillo1
-- MkDillo {dilloLiveness = Dead, dilloWeight = 10}

-- runOverDillo dillo =
--    MkDillo { dilloLiveness = Dead, dilloWeight = dilloWeight dillo }
-- runOverDillo dillo = MkDillo Dead (dilloWeight dillo)
-- runOverDillo (MkDillo { dilloLiveness = l, dilloWeight = w}) = MkDillo Dead w
-- runOverDillo (MkDillo _ weight) = MkDillo Dead weight
-- functional update:
runOverDillo dillo = dillo { dilloLiveness = Dead }
-}

-- algebraischer Datentyp
data Animal =
    MkDillo { dilloLiveness :: Liveness, dilloWeight :: Weight }
  | MkParrot String Weight
  deriving Show

dillo1 :: Animal
dillo1 = MkDillo { dilloLiveness = Alive, dilloWeight = 10 }

dillo2 :: Animal
dillo2 = MkDillo Dead 8

parrot1 :: Animal
parrot1 = MkParrot "Welcome!" 1

-- Tier überfahren
runOverAnimal :: Animal -> Animal
-- 1 Gleichung pro Fall, jede Gleichung muß Konstruktor erwähnen

-- >>> runOverAnimal dillo1
-- MkDillo {dilloLiveness = Dead, dilloWeight = 10}
-- >>> runOverAnimal parrot1
-- MkParrot "" 1
runOverAnimal (MkDillo _ weight) = MkDillo Dead weight
runOverAnimal (MkParrot _ weight) = MkParrot "" weight

-- Tier füttern

-- >>> feedAnimal dillo1 5
-- MkDillo {dilloLiveness = Alive, dilloWeight = 15}
-- >>> feedAnimal dillo2 5
-- MkDillo {dilloLiveness = Dead, dilloWeight = 8}
-- >>> feedAnimal parrot1 5
-- MkParrot "Welcome!" 6
feedAnimal :: Animal -> Weight -> Animal
feedAnimal dillo@(MkDillo liveness weight) amount = -- Alias-Pattern
    case liveness of
        Alive -> MkDillo Alive (weight + amount)
        Dead -> dillo --  MkDillo liveness weight
feedAnimal (MkParrot sentence weight) amount =
    MkParrot sentence (weight + amount)

-- Inputs vertauschen
-- swap :: (Animal -> Weight -> Animal) -> (Weight -> Animal -> Animal)

-- swap f = \ weight -> \ animal -> f animal weight
-- Typvariablen
-- eingebaut als flip
swap :: (a -> b -> c) -> (b -> a -> c)
swap f b a = f a b

-- entdeckt:
-- - Haskell Curry
-- - Moses Schönfinkel (Ukraine)

-- eingebaut als uncurry
entschönfinkeln :: (a -> b -> c) -> ((a, b) -> c)
-- tuplify f = \(a, b) -> f a b
entschönfinkeln f (a, b) = f a b

-- eingebaut als curry
schönfinkeln :: ((a, b) -> c) -> (a -> b -> c)
schönfinkeln f = \ a -> \ b -> f (a, b)

-- eingebaut .
o :: (b -> c) -> (a -> b) -> (a -> c)
o f g = \ a -> f (g a)

foo :: Animal -> Animal

-- >>> foo dillo1
-- MkDillo {dilloLiveness = Dead, dilloWeight = 15}
foo = runOverAnimal . swap feedAnimal 5


-- "Geometric Region Server"

-- Eine Figur ("Shape") ist eins der folgenden:
-- - ein Kreis   -ODER-
-- - ein Quadrat -ODER-
-- - die Kombination zweier Figuren

-- 1. Datentyp
-- 2. Funktion, die ermittelt, ob ein Punkt innerhalb oder außerhalb
--    einer Figur ist

data Point = MkPoint Double Double
  deriving (Show)

point1 = MkPoint 1 1

point2 = MkPoint 3 3

point3 :: Point
point3 = MkPoint 10 4

data Shape
  = MkCircle {center :: Point, radius :: Double}
  | MkSquare {leftBottom :: Point, sideLength :: Double}
  | MkOverlap {shape1 :: Shape, shape2 :: Shape}
  deriving (Show)

circle1 = MkCircle (MkPoint 2 2) 2.0

square1 = MkSquare (MkPoint 3 3) 4.0

overlap1 = MkOverlap circle1 square1

within :: Shape -> Point -> Bool
within (MkCircle (MkPoint centerX centerY) radius) (MkPoint x y) =
  let distanceX = (x - centerX) ^ 2
      distanceY = (y - centerY) ^ 2
      difference = sqrt (distanceX + distanceY)
   in difference <= radius
within (MkSquare (MkPoint squareX squareY) sideLength) (MkPoint x y) =
  let rightTopX = squareX + sideLength
      rightTopY = squareY + sideLength
   in ((x >= squareX) && (x <= rightTopX))
        && ((y >= squareY) && (y <= rightTopY))
within (MkOverlap shape1 shape2) point =
  within shape1 point || within shape2 point

-- Liste ist eins der folgenden:
-- - die leere Liste   []
-- - eine Cons-Liste   :

list1 :: [Integer]
list1 = 5 : []

list2 :: [Integer]
list2 = 2 : 5 : []

list3 :: [Integer]
list3 = [3, 2, 5]

-- Liste aufsummieren
listSum :: [Integer] -> Integer

-- >>> listSum list3
-- 10

listSum [] = 0
listSum (first : rest) = first + listSum rest

-- eingebaut als map
listMap :: (a -> b) -> [a] -> [b]
listMap f [] = []
listMap f (x:xs) = (f x) : (listMap f xs)

listFold :: (a -> b -> b) -> b -> [a] -> b
listFold fun one [] = one
listFold fun one (x:xs) = fun x (listFold fun one xs) 

data Optional a =
    Value a
  | None
  deriving Show

optionalMap :: (a -> b) -> Optional a -> Optional b
optionalMap f (Value a) = Value (f a)
optionalMap f None = None

-- >>> :info Functor
-- type Functor :: (* -> *) -> Constraint
-- class Functor f where
--   fmap :: (a -> b) -> f a -> f b
instance Functor Optional where
    fmap :: (a -> b) -> Optional a -> Optional b
    fmap = optionalMap

-- Eq a: Constraint, "Werte von a müssen vergleichbar sein"

-- Index eines Elements in einer Liste finden
listIndex :: Eq a => a -> [a] -> Optional Integer

-- >>> listIndex 2 [3, 4, 5, 2, 1, 0]
-- Value 3
-- >>> listIndex Snake [Cat, Dog, Dog, Snake, Cat]
-- Value 3

listIndex element [] = None
listIndex element (x:xs) =
    if x == element
    then Value 0
--     else fmap (\index -> index + 1) (listIndex element xs) 
    else fmap (+1) (listIndex element xs)
        
        {- case listIndex element xs of
           Value index -> Value (index + 1)
           None -> None -}


-- Typklasse:  ~ Interface
-- Instanz: Implementierung einer Typklasse
-- >>> :info Eq
-- type Eq :: * -> Constraint
-- class Eq a where
--   (==) :: a -> a -> Bool

--- >>> :info Show
-- type Show :: * -> Constraint
-- class Show a where
--   show :: a -> String

-- >>> :info Num
-- type Num :: * -> Constraint
-- class Num a where
--   (+) :: a -> a -> a
--   (-) :: a -> a -> a
--   (*) :: a -> a -> a
--   negate :: a -> a
--   abs :: a -> a
--   signum :: a -> a
--   fromInteger :: Integer -> a
--   {-# MINIMAL (+), (*), abs, signum, fromInteger, (negate | (-)) #-}
--   	-- Defined in ‘GHC.Internal.Num’
-- instance Num Double -- Defined in ‘GHC.Internal.Float’
-- instance Num Float -- Defined in ‘GHC.Internal.Float’
-- instance Num Int -- Defined in ‘GHC.Internal.Num’
-- instance Num Integer -- Defined in ‘GHC.Internal.Num’
-- instance Num Word -- Defined in ‘GHC.Internal.Num’

bar = {- fromInteger -} 1 + 1.0

-- >>> :info (/)
-- type Fractional :: * -> Constraint
-- class Num a => Fractional a where
--   (/) :: a -> a -> a
--   ...
--   	-- Defined in ‘GHC.Internal.Real’
-- infixl 7 /

-- >>> :info Ord
-- type Ord :: * -> Constraint
-- class Eq a => Ord a where
--   compare :: a -> a -> Ordering
--   (<) :: a -> a -> Bool
--   (<=) :: a -> a -> Bool
--   (>) :: a -> a -> Bool
--   (>=) :: a -> a -> Bool
--   max :: a -> a -> a
--   min :: a -> a -> a
--   {-# MINIMAL compare | (<=) #-}
--   	-- Defined in ‘GHC.Classes’
-- instance Ord Integer -- Defined in ‘GHC.Num.Integer’
-- instance Ord Bool -- Defined in ‘GHC.Classes’
-- instance Ord Char -- Defined in ‘GHC.Classes’
-- instance Ord Double -- Defined in ‘GHC.Classes’
-- instance Ord Float -- Defined in ‘GHC.Classes’
-- instance Ord Int -- Defined in ‘GHC.Classes’

-- Umgang mit Typklassen:
-- - alle sinnvollen Typklassen gibt's schon
-- - domänenunabhängig
-- - am besten aus der Mathematik

-- Algebra:

-- Menge / Typ a
-- Operationen auf a
-- Gesetze

-- Halbgruppe
-- Typ a
-- op :: a -> a -> a
-- Assoziativität
-- op x (op y z) == op (op x y) z

class Semigroup a where
    -- op x (op y z) == op (op x y) z
    op :: a -> a -> a

instance Semigroup [b] where
    op :: [b] -> [b] -> [b]
    op = (++)

-- >>> op [1,2,3] [4,5,6]
-- [1,2,3,4,5,6]

instance Semigroup Shape where
    op :: Shape -> Shape -> Shape
    op = MkOverlap

instance (Semigroup b, Semigroup c) => Semigroup (b, c) where
    op :: (b, c) -> (b, c) -> (b, c)
    op (b1, c1) (b2, c2) = (op b1 b2, op c1 c2)

data Overrunnable a = MkOverrunnable {
    runOver :: a -> a
}

-- Monoid:
-- Halbgruppe +
-- neutrales Element
-- neutral :: a
-- op neutral x = op x neutral = x
class Semigroup a => Monoid a where
     -- op neutral x = op x neutral = x
     neutral :: a 

instance Monoid [b] where
    neutral :: [b]
    neutral = []

instance (Monoid b, Monoid c) => Monoid (b, c) where
    neutral :: (b, c)
    neutral = (neutral, neutral)

-- >>> op ([1,2,3], [4,5,6]) ([7,8], [9])
-- ([1,2,3,7,8],[4,5,6,9])

monoidFold :: Monoid b => [b] -> b

--- >>> monoidFold [[1,2,3], [4,5,6], [7,8,9]]
-- [1,2,3,4,5,6,7,8,9]
monoidFold list = listFold op neutral list

instance Semigroup a => Semigroup (Optional a) where
  op :: Optional a -> Optional a -> Optional a
  op x None = x
  op None x = x
  op (Value a) (Value a') = Value (op a a')

instance Semigroup a => Monoid (Optional a) where
  neutral :: Optional a
  neutral = None
