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

mkCar :: String -> Integer -> Maybe Car
mkCar l s =
    if length licensePlate < 2
    then Nothing
    if length licensePlate > 14
    then Nothing
    if seatCount < 2
    then Nothing
    else Just (MkCar l s)