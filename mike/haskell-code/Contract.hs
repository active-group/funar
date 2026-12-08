module Contract where

{-
Einfaches Beispiel:
Zero-Bond / zero-coupon bond
"Ich bekomme am 24.12.2026 100€."

Beispiel in "atomare Bestandteile" zerlegen, z.B. entlang der Attribute:
- Währung: "Ich bekomme jetzt 1€."
- Betrag
- Datum

-}

data Date = MkDate String
  deriving Show

today :: Date
today = MkDate "2026-12-08"
xmas :: Date
xmas = MkDate "2026-12-24"

-- liegt das erste Datum vor dem zweiten?
before :: Date -> Date -> Bool

-- >>> before today xmas
-- True

before (MkDate date1) (MkDate date2) = date1 < date2

type Amount = Double

data Currency = EUR | USD | YEN | GBP | CHF
  deriving Show

{-
data Contract =
    ZeroCouponBond Date Amount Currency
    deriving Show

-- "Ich bekomme Weihnachten 100€"
zcb1 :: Contract
zcb1 = ZeroCouponBond xmas 100 EUR
-}

data Contract = Foo
