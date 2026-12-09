{-# LANGUAGE InstanceSigs #-}
module Validation where

-- "Make illegal states unrepresentable." -- Yaron Minsky
-- "Stell invalide Objekte gar nicht erst her!"

-- 1. Typsystem
-- 2. ???

data Car = MkCar {
    licensePlate :: String,
    seatCount :: Integer
 }
 deriving Show

-- data Maybe a = Just a | Nothing

data Validated a =
    Valid a
  | Invalid [String] -- Fehlermeldungen
  deriving Show

instance Functor Validated where
    fmap :: (a -> b) -> Validated a -> Validated b
    fmap f (Valid a) = (Valid (f a))
    fmap f (Invalid errors) = Invalid errors

mkCar :: String -> Integer -> Validated Car

-- >>> mkCar "" 1
-- No instance for `Show Car' arising from a use of `evalPrint'
-- In a stmt of an interactive GHCi command: evalPrint it_amZ6v
mkCar l s = validatedMap2 MkCar (validateLicensePlate l) (validateSeatCount s)

    {-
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
-}

data Car1 = MkCar1 { seatCount1 :: Integer}
  deriving Show

validateSeatCount :: Integer -> Validated Integer
validateSeatCount s =
    if s < 2
    then Invalid ["seat count too low"]
    else Valid s

validateLicensePlate :: String -> Validated String
validateLicensePlate l =
    if length l >= 2 && length l <= 14
    then Valid l
    else Invalid ["license plate has wrong length"]

-- fmap :: (a -> b) -> f a -> f b
validatedMap2 :: (a -> b -> c) -> Validated a -> Validated b -> Validated c
validatedMap2 f (Valid a) (Valid b) = Valid (f a b)
validatedMap2 f (Valid a) (Invalid errors) = Invalid errors
validatedMap2 f (Invalid errors) (Valid b) = Invalid errors
validatedMap2 f (Invalid errorsa) (Invalid errorsb) = Invalid (errorsa ++ errorsb)


mkCar1 :: Integer -> Validated Car1
mkCar1 s = fmap MkCar1 (validateSeatCount s)
--    case validateSeatCount s of
--        Valid s' -> Valid (MkCar1 s')
--        Invalid errors -> Invalid errors
