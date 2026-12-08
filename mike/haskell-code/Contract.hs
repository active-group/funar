module Contract where

{-
Zero-Bond / zero-coupon bond
"Ich bekomme am 24.12.2026 100€."
-}

data Date = MkDate String
  deriving Show

today = MkDate "2026-12-08"
xmas = MkDate "2026-12-24"

-- liegt das erste Datum vor dem zweiten?
before :: Date -> Date -> Bool

-- >>> before today xmas

before (MkDate date1) (MkDate date2) = date1 < date2