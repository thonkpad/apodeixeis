{-# LANGUAGE DerivingVia #-}

-- |
-- Module      : Domain.Money
-- Description : Types and functions for representing and handling money
--
-- Monetary amounts in Philippine Pesos (PHP), stored as a whole number of
-- centavos (1 peso = 100 centavos).
--
-- Integers are used instead of floating point numbers to avoid imprecision.
-- For example, @0.1 + 0.2 /= 0.3@ in 'Double'.
--
-- = Invariant
--
-- A 'Money' value is never negative. The 'Money' constructor is not exported,
-- so values can only be built through 'mkMoneyFromCentavos' and
-- 'mkMoneyFromPesos', which reject negative amounts.
--
-- = Combining amounts
--
-- 'Money' is a 'Monoid' under addition, with a zero amount as the identity:
--
-- >>> mconcat <$> traverse mkMoneyFromCentavos [100, 250, 50]
-- Right (Money 400)
module Domain.Money
  ( -- * Types
    Money,
    MoneyError (..),

    -- * Constructors
    mkMoneyFromCentavos,
    mkMoneyFromPesos,

    -- * Utils
    centavos,
    scaleMoney,
    subtractMoney,
    percentOf,
  )
where

import Data.Monoid (Sum (..))
import Domain.Percent (Percent, percentToInt)
import Domain.Quantity

-- | A non-negative amount of money, stored as an integer number of centavos.
--
-- The 'Semigroup' instance adds amounts, and the 'Monoid' instance uses zero
-- as 'mempty'. Both preserve non-negativity.
--
-- Construct values with 'mkMoneyFromCentavos' or 'mkMoneyFromPesos'.
newtype Money = Money Integer
  deriving (Show, Eq, Ord)
  deriving (Semigroup, Monoid) via (Sum Integer)

data MoneyError = NegativeMoney
  deriving (Eq, Show)

-- | Build a 'Money' value from a raw 'Integer'.
--
-- Returns 'NegativeMoney' if the amount is below zero. Zero is allowed.
--
-- >>> mkMoneyFromCentavos 250
-- Right (Money 250)
--
-- >>> mkMoneyFromCentavos 0
-- Right (Money 0)
--
-- >>> mkMoneyFromCentavos (-1)
-- Left NegativeMoney
mkMoneyFromCentavos :: Integer -> Either MoneyError Money
mkMoneyFromCentavos amount
  | amount < 0 = Left NegativeMoney
  | otherwise = Right $ Money amount

-- | Multiplies a number by 100 (to turn into cents) and
-- constructs a `Money` value.
-- Returns 'NegativeMoney' if the amount is below zero. For amounts with a
-- fractional part, use 'mkMoneyFromCentavos'.
--
-- >>> mkMoneyFromPesos 5
-- Right (Money 500)
--
-- >>> mkMoneyFromPesos (-5)
-- Left NegativeMoney
mkMoneyFromPesos :: Integer -> Either MoneyError Money
mkMoneyFromPesos = mkMoneyFromCentavos . (* 100)

-- | Turns a 'Money' instance back to raw 'Integer'.
--
-- >>> centavos <$> mkMoneyFromPesos 5
-- Right 500
centavos :: Money -> Integer
centavos (Money amount) = amount

-- | Multiply a 'Money' amount by a 'Quantity'.
--
-- Because a 'Quantity' is always positive, the result always satisfies the
-- 'Money' non-negativity invariant.
--
-- >>> let q = either (error . show) id (mkQuantity 3)
-- >>> centavos (scaleMoney q (either (error . show) id (mkMoneyFromCentavos 250)))
-- 750
scaleMoney :: Quantity -> Money -> Money
scaleMoney quantity (Money amount) =
  Money (toInteger (quantityToInt quantity) * amount)

-- | Subtract the second amount from the first.
--
-- Returns 'Nothing' if the second amount is larger, since the result would be
-- negative.
--
-- >>> fmap centavos <$> (subtractMoney <$> mkMoneyFromPesos 5 <*> mkMoneyFromPesos 2)
-- Right (Just 300)
--
-- >>> subtractMoney <$> mkMoneyFromPesos 2 <*> mkMoneyFromPesos 5
-- Right Nothing
subtractMoney :: Money -> Money -> Maybe Money
subtractMoney (Money a) (Money b)
  | a >= b = Just (Money (a - b))
  | otherwise = Nothing

-- | Take a percentage of an amount, rounding half a centavo up.
--
-- Because a 'Percent' is at most 100, the result is never larger than the
-- original amount.
--
-- >>> let p = either (error . show) id (mkPercent 20)
-- >>> fmap (centavos . percentOf p) (mkMoneyFromCentavos 3333)
-- Right 667
percentOf :: Percent -> Money -> Money
percentOf percent (Money amount) =
  Money ((amount * toInteger (percentToInt percent) + 50) `div` 100)
