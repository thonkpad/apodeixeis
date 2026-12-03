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
  )
where

import Data.Monoid (Sum (..))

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

mkMoneyFromCentavos :: Integer -> Either MoneyError Money
mkMoneyFromCentavos amount
  | amount < 0 = Left NegativeMoney
  | otherwise = Right $ Money amount

mkMoneyFromPesos :: Integer -> Either MoneyError Money
mkMoneyFromPesos = mkMoneyFromCentavos . (* 100)

centavos :: Money -> Integer
centavos (Money amount) = amount

scaleMoney :: Integer -> Money -> Money
scaleMoney quantity (Money amount) = Money (quantity * amount)
