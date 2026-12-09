{-# LANGUAGE InstanceSigs #-}
module Contract where

import Prelude hiding (and)
import Control.Parallel.Strategies (Eval)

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

-- "smart constructor"
and :: Contract -> Contract -> Contract
and Zero c = c
and c Zero = c
and c1 c2 = And c1 c2

instance Semigroup Contract where
    (<>) :: Contract -> Contract -> Contract
    (<>) = and

instance Monoid Contract where
    mempty :: Contract
    mempty = Zero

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

data EvaluatePaymentResult = MkEvaluatePaymentResult
  { payments :: [Payment],
    remainingContract :: Contract
  }
  deriving (Show)

instance Semigroup EvaluatePaymentResult where
    (<>) :: EvaluatePaymentResult -> EvaluatePaymentResult -> EvaluatePaymentResult
    (<>) (MkEvaluatePaymentResult payments1 remainingContract1)
         (MkEvaluatePaymentResult payments2 remainingContract2) =
            MkEvaluatePaymentResult (payments1 <> payments2) 
                                    (remainingContract1 <> remainingContract2)

instance Monoid EvaluatePaymentResult where
    mempty :: EvaluatePaymentResult
    mempty = MkEvaluatePaymentResult mempty mempty                    

-- Semantik
-- Zahlungen bis zum Datum, "heute"
evaluatePayment :: Contract -> Date -> EvaluatePaymentResult
evaluatePayment Zero _ = mempty
  -- MkEvaluatePaymentResult mempty mempty -- [] Zero
evaluatePayment (One currency) date =
  MkEvaluatePaymentResult [MkPayment date Long 1 currency] Zero
evaluatePayment (Multiple amount contract) date =
  let MkEvaluatePaymentResult resultPayments resultRemainingContract = evaluatePayment contract date
   in MkEvaluatePaymentResult (map (multiplyPayment amount) resultPayments) (Multiple amount resultRemainingContract)
evaluatePayment (And contract1 contract2) date =
--  let MkEvaluatePaymentResult p1 c1 = (evaluatePayment contract1 date)
--      MkEvaluatePaymentResult p2 c2 = (evaluatePayment contract2 date)
--   in -- MkEvaluatePaymentResult (p1 <> p2) (c1 <> c2) -- (p1 ++ p2) (and c1 c2)
--      MkEvaluatePaymentResult p1 c1 <> MkEvaluatePaymentResult p2 c2
      evaluatePayment contract1 date <> evaluatePayment contract2 date
evaluatePayment (Timed contractDate contract) date =
  if before contractDate date
    then evaluatePayment contract date
    else MkEvaluatePaymentResult [] (Timed contractDate contract)
evaluatePayment (Inverse contract) date =
  let MkEvaluatePaymentResult p c = evaluatePayment contract date
   in MkEvaluatePaymentResult (map inversePayment p) (Inverse c)

inversePayment :: Payment -> Payment
inversePayment (MkPayment date direction amount currency) =
  case direction of
    Long -> MkPayment date Short amount currency
    Short -> MkPayment date Long amount currency

multiplyPayment :: Double -> Payment -> Payment
multiplyPayment factor (MkPayment date direction amount currency) = (MkPayment date direction (amount * factor) currency)

-- >>> evaluatePayment (Multiple 100 (One EUR)) today
-- MkEvaluatePaymentResult {payments = [MkPayment (MkDate "2026-12-08") Long 100.0 EUR], remainingContract = Multiple 100.0 Zero}

-- >>> evaluatePayment (Timed xmas (Multiple 100 (One EUR))) today
-- MkEvaluatePaymentResult {payments = [], remainingContract = Timed (MkDate "2026-12-24") (Multiple 100.0 (One EUR))}

c7 = And (One EUR) (Timed xmas (One EUR))

-- >>> evaluatePayment c7 today
-- MkEvaluatePaymentResult {payments = [MkPayment (MkDate "2026-12-08") Long 1.0 EUR], remainingContract = Timed (MkDate "2026-12-24") (One EUR)}
