module Contract where

{-
Einfaches Beispiel:
Zero-Bond / zero-coupon bond
"Ich bekomme am 24.12.2026 100€."

Beispiel in "atomare Bestandteile" zerlegen, z.B. entlang der Attribute:
- Währung: "Ich bekomme jetzt   1€."
- Betrag:  "Ich bekomme jetzt 100€."
- Datum: ...

Currency Swap:
Weihnachten bekomme ich 100€ UND bezahle 100CHF.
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

data Contract =
    Zero
  | One Currency
  | Multiple Amount Contract 
  | Timed Date Contract
  | And Contract Contract
  | Inverse Contract
  deriving Show

-- "Ich bekomme 1E jetzt."
c1 :: Contract
c1 = One EUR

-- "Ich bekomme 100€ jetzt."
c2 :: Contract
c2 = Multiple 100 (One EUR)

-- "Ich bekomme jetzt 2000€."
c3 :: Contract
c3 = Multiple 20 (Multiple 100 (One EUR))

-- "Ich bekomme Weihnachten 100€."
c4 :: Contract
c4 = Timed xmas (Multiple 100 (One EUR))

zeroCouponBond :: Date -> Amount -> Currency -> Contract
zeroCouponBond date amount currency =
    Timed date (Multiple amount (One currency))

zcb1 :: Contract
zcb1 = zeroCouponBond xmas 100 EUR

-- "Ich bezahle 100CHF jetzt."
c5 :: Contract
c5 = Inverse (Multiple 100 (One CHF))

-- "Ich bekomme 100CHF jetzt."
c6 :: Contract
c6 = Inverse c5

data Direction = Long | Short
  deriving Show

data Payment = MkPayment Date Direction Amount Currency
  deriving Show

-- Semantik
-- Zahlungen bis zum Datum, "heute"
semantics :: Contract -> Date -> ([Payment], Contract)
