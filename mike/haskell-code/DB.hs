{-# LANGUAGE InstanceSigs #-}
module DB where

import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map, (!)) -- Datentyp, Lookup

{-
put "Mike" 100
x = get "Mike"
put "Mike" (x+1)
y = get "Mike"
return (show (x+y))
-}

type Key = String

type Value = Integer

{-
data DBCommand a = -- a Typ des Ergebnisses
    Put Key Value
  | Get Key
  | Return a

type DBProgram a = [DBCommand a]

p1 = [Put "Mike" 100,
      Get "Mike",
      Put "Mike" ]
-}

data DB a =
    Get Key       (Value -> DB a)  -- Continuation, Callback
  | Put Key Value (()    -> DB a)
  | Return a

-- jeder Befehl für sich, klein geschrieben
get :: Key -> DB Value
get key = Get key Return

put :: Key -> Value -> DB ()
put key value = Put key value Return

c1 :: DB ()
c1 = put "Mike" 100

c2 :: DB Value
c2 = get "Mike"

splice :: DB a -> (a -> DB b) -> DB b
splice (Get key cont) next =
    Get key (\value -> splice (cont value) next)
splice (Put key value cont) next = 
    Put key value (\() -> splice (cont ()) next)
splice (Return result) next = next result

-- >>> :info Monad
-- type Monad :: (* -> *) -> Constraint
-- class Applicative m => Monad m where
--   (>>=) :: m a -> (a -> m b) -> m b
--   return :: a -> m a

-- fmap ::       (a ->   b) -> f a -> f b
-- (<*>) ::    f (a ->   b) -> f a -> f b
-- flip (>>=) :: (a -> f b) -> f a -> f b
-- (>>=) :: f a -> (a -> f b) -> f b
instance Functor DB where

instance Applicative DB where

instance Monad DB where
    return :: a -> DB a
    return = Return
    (>>=) :: DB a -> (a -> DB b) -> DB b
    (>>=) = splice

{-
instance Monad [] where
    (>>=) :: [a] -> (a -> [b]) -> [b]
-}

-- >>> [1,2,3] >>= (\x -> [x, x+1, x*2])
-- [1,2,2,2,3,4,3,4,6]

-- >>> map (\x -> [x, x+1, x*2]) [1,2,3]
-- [[1,2,2],[2,3,4],[3,4,6]]

tieFighter :: Monad f => f (a -> b) -> f a -> f b
tieFighter ff fa =
    do f <- ff
       a <- fa
       return (f a)

p1 :: DB String
p1 = Put "Mike" 100 (\() ->
     Get "Mike" (\x ->
     Put "Mike" (x+1) (\() ->
     Get "Mike" (\y ->
     Return (show (x+y))))))

p1' :: DB String
p1' = splice (put "Mike" 100) (\() ->
      splice (get "Mike") (\x ->
      splice (put "Mike" (x+1)) (\() ->
      splice (get "Mike") (\y ->
      Return (show (x+y))))))

p1'' :: DB String
p1'' = do put "Mike" 100  -- syntaktischer Zucker >>=
          x <- get "Mike"
          put "Mike" (x+1)
          y <- get "Mike"
          return (show (x+y))

p1''' :: DB String
p1''' = put "Mike" 100 >>= (\() ->
        get "Mike" >>= (\x ->
        put "Mike" (x+1) >>= (\() ->
        get "Mike" >>= (\y ->
        return (show (x+y))))))

runDB :: DB a -> Map Key Value -> (a, Map Key Value)

-- >>> runDB p1 Map.empty
-- ("201",fromList [("Mike",101)])

runDB (Get key cont) mp =
    let value = mp ! key -- "lookup"
    in runDB (cont value) mp
runDB (Put key value cont) mp = 
    let mp' = Map.insert key value mp
    in runDB (cont ()) mp'
runDB (Return result) mp = (result, mp)
