-- |
-- Module      : Domain.Percent
-- Description : Whole-number percentages from 1 to 100
--
-- 'Percent' lives in its own module so that both "Domain.Money" (to take a
-- percentage of an amount) and "Domain.Discount" (to describe percentage
-- discounts) can use it without importing each other.
--
-- = Invariant
--
-- A 'Percent' is always between 1 and 100 inclusive. The constructor is
-- hidden and 'mkPercent' rejects anything else.
module Domain.Percent
  ( -- * Errors
    PercentError (..),

    -- * Percent
    Percent,
    mkPercent,
    percentToInt,
  )
where

-- | A whole-number percentage from 1 to 100.
--
-- Construct values with 'mkPercent'.
newtype Percent = Percent Int
  deriving (Eq, Ord, Show)

-- | Errors returned when constructing a 'Percent'.
data PercentError = InvalidPercent Int
  deriving (Eq, Show)

-- | Build a 'Percent' from an 'Int'.
--
-- Returns 'InvalidPercent' if the value is below 1 or above 100.
--
-- >>> mkPercent 20
-- Right (Percent 20)
--
-- >>> mkPercent 0
-- Left (InvalidPercent 0)
--
-- >>> mkPercent 101
-- Left (InvalidPercent 101)
mkPercent :: Int -> Either PercentError Percent
mkPercent n
  | n < 1 || n > 100 = Left (InvalidPercent n)
  | otherwise = Right (Percent n)

-- | Extract the value of a 'Percent' as an 'Int' from 1 to 100.
percentToInt :: Percent -> Int
percentToInt (Percent n) = n
