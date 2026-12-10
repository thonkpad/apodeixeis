module Domain.Discount
  ( -- * Errors
    DiscountError (..),

    -- * IdNumber
    IdNumber,
    mkIdNumber,
    unIdNumber,

    -- * Discount
    DiscountAmount (..),
    DiscountReason (..),
    Discount (..),
    discountAmount,
    applyDiscount,
  )
where

import Data.Text (Text)
import Data.Text qualified as T
import Domain.Money (Money, percentOf, subtractMoney)
import Domain.Percent (Percent)

data DiscountAmount
  = PercentOff Percent
  | AmountOff Money
  deriving (Eq, Show)

data DiscountError
  = EmptyIdNumber
  | DiscountExceedsSubtotal
      -- | Subtotal.
      Money
      -- | Discount amount.
      Money
  deriving (Eq, Show)

data DiscountReason
  = SeniorCitizen IdNumber
  | PWD IdNumber
  | Promo Text
  | Manual Text
  deriving (Eq, Show)

newtype IdNumber = IdNumber Text
  deriving (Eq, Show)

mkIdNumber :: Text -> Either DiscountError IdNumber
mkIdNumber raw
  | T.null trimmed = Left EmptyIdNumber
  | otherwise = Right $ IdNumber trimmed
  where
    trimmed = T.strip raw

unIdNumber :: IdNumber -> Text
unIdNumber (IdNumber t) = t

data Discount = Discount DiscountAmount DiscountReason
  deriving (Eq, Show)

-- | How much the discount takes off the given subtotal.
--
-- A 'PercentOff' discount is rounded to the nearest centavo (half a centavo
-- rounds up) and can never exceed the subtotal. An 'AmountOff' discount
-- fails with 'DiscountExceedsSubtotal' if it is larger than the subtotal.
discountAmount :: Discount -> Money -> Either DiscountError Money
discountAmount (Discount amount _) subtotal =
  case amount of
    PercentOff percent -> Right (percentOf percent subtotal)
    AmountOff off
      | off <= subtotal -> Right off
      | otherwise -> Left (DiscountExceedsSubtotal subtotal off)

-- | The subtotal after the discount: the amount due.
--
-- Fails with 'DiscountExceedsSubtotal' under the same condition as
-- 'discountAmount'.
applyDiscount :: Discount -> Money -> Either DiscountError Money
applyDiscount discount subtotal = do
  off <- discountAmount discount subtotal
  maybe
    (Left (DiscountExceedsSubtotal subtotal off))
    Right
    (subtractMoney subtotal off)
