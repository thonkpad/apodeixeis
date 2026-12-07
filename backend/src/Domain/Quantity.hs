-- |
-- Module      : Domain.Quantity
-- Description : Whole-number quantities that are always positive
--
-- Quantities (for example, how many of a product appear on an order or a
-- receipt) are whole numbers greater than zero. 'Quantity' makes that
-- invariant unrepresentable: the constructor is hidden and 'mkQuantity'
-- rejects zero and negative input.
--
-- There is deliberately no 'Num' instance, so a negative quantity cannot be
-- written as a numeric literal.
module Domain.Quantity
  ( -- * Errors
    QuantityError (..),

    -- * Quantity
    Quantity,
    mkQuantity,
    quantityToInt,
  )
where

-- | A strictly positive whole-number quantity.
--
-- Construct values with 'mkQuantity'. No 'Num' instance is provided, so
-- numeric literals cannot be used to bypass validation.
newtype Quantity = Quantity Int
  deriving (Eq, Show, Ord)

-- | Errors returned when constructing a 'Quantity'.
data QuantityError = NonPositiveQuantity Int
  deriving (Eq, Show)

-- | Build a 'Quantity' from an 'Int'.
--
-- Returns 'NonPositiveQuantity' if the value is zero or negative.
--
-- >>> mkQuantity 3
-- Right (Quantity 3)
--
-- >>> mkQuantity 0
-- Left (NonPositiveQuantity 0)
--
-- >>> mkQuantity (-2)
-- Left (NonPositiveQuantity (-2))
mkQuantity :: Int -> Either QuantityError Quantity
mkQuantity n
  | n <= 0 = Left (NonPositiveQuantity n)
  | otherwise = Right (Quantity n)

-- | Extract the value of a 'Quantity' as an 'Int'.
--
-- The result is always positive.
--
-- >>> either (error . show) quantityToInt (mkQuantity 7)
-- 7
quantityToInt :: Quantity -> Int
quantityToInt (Quantity n) = n
