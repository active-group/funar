module Validation where

-- "Make illegal states unrepresentable." -- Yaron Minsky
-- "Stell invalide Objekte gar nicht erst her!"

-- 1. Typsystem
-- 2. ???

data Car = MkCar {
    licensePlate :: String,
    seatCount :: Integer
}

-- data Maybe a = Just a | Nothing

data Validated a =
    Valid a
  | Invalid [String] -- Fehlermeldungen
  deriving Show

mkCar :: String -> Integer -> Validated Car
mkCar l s =
    if length l < 2
    then if s < 2 
         then Invalid ["license plate too short", "seat count too low"]
         else Invalid ["license plate too short"]
    else if length l > 14
    then if s < 2
         then Invalid ["license plate too long", "seat count too low"]
         else Invalid ["license plate too long"]
    else if s < 2
    then Invalid ["seat count too low"]
    else Valid (MkCar l s)