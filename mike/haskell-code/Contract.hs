module Contract where

{-
Zero-Bond / zero-coupon bond
"Ich bekomme am 24.12.2026 100€."
-}

data Date = MkDate String
  deriving Show

xmas = MkDate "2026-12-24"

before :: Date -> Date -> Bool
before (MkDate date1) (MkDate date2) = date1 < date2