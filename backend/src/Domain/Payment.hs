{-# LANGUAGE PatternSynonyms #-}

-- |
-- Module      : Domain.Payment
-- Description : How a receipt was paid: cash or GCash
--
-- A 'Payment' records how the customer settled a 'Receipt'.
--
-- * A cash payment records the amount tendered and the change given back.
-- * A GCash payment records the reference number from the GCash
--   transaction. GCash payments are always for the exact receipt total, so
--   no amount is stored.
--
-- = Invariants
--
-- The 'Payment' constructors are not exported. Payments can only be built
-- with 'payCash' and 'payGCash', so:
--
-- * a cash payment always covers the receipt total, and its change is
--   exactly the tendered amount minus the total;
-- * a GCash payment always carries a valid 'GCashRef'.
--
-- 'payCash' takes the 'Receipt' rather than a bare amount due, so the amount
-- due always comes from 'receiptTotal' and cannot be swapped with the
-- tendered amount.
--
-- To inspect a payment, match on the read-only patterns 'CashPayment' and
-- 'GCashPayment':
--
-- @
-- case payment of
--   CashPayment tendered change -> ...
--   GCashPayment ref -> ...
-- @
module Domain.Payment
  ( -- * Errors
    PaymentError (..),

    -- * GCashRef
    GCashRef,
    mkGCashRef,
    unGCashRef,

    -- * Payment
    Payment,
    pattern CashPayment,
    pattern GCashPayment,
    payCash,
    payGCash,
  )
where

import Data.Char (isDigit, isSpace)
import Data.Text (Text)
import Data.Text qualified as T
import Domain.Money (Money, subtractMoney)
import Domain.Receipt (Receipt, receiptTotal)

-- | A 13-digit GCash reference number.
--
-- Construct values with 'mkGCashRef'.
newtype GCashRef = GCashRef Text
  deriving (Eq, Show)

-- | How a receipt was paid.
--
-- Construct values with 'payCash' or 'payGCash'.
data Payment
  = -- | Paid in cash.
    Cash
      -- | Amount tendered by the customer.
      Money
      -- | Change given back to the customer.
      Money
  | -- | Paid via GCash, for the exact receipt total.
    GCash
      -- | Reference number from the GCash receipt.
      GCashRef
  deriving (Eq, Show)

-- | Errors returned when constructing payments or GCash references.
data PaymentError
  = -- | The cash tendered does not cover the amount due.
    InsufficientCash
      -- | Amount due.
      Money
      -- | Amount tendered.
      Money
  | -- | The text is not a valid GCash reference number.
    InvalidGCashRef
      -- | The rejected input.
      Text
  deriving (Eq, Show)

-- | Match a cash payment, binding the amount tendered and the change.
--
-- This pattern can only be used for matching, not for building a 'Payment'.
pattern CashPayment :: Money -> Money -> Payment
pattern CashPayment tendered change <- Cash tendered change

-- | Match a GCash payment, binding its reference number.
--
-- This pattern can only be used for matching, not for building a 'Payment'.
pattern GCashPayment :: GCashRef -> Payment
pattern GCashPayment ref <- GCash ref

{-# COMPLETE CashPayment, GCashPayment #-}

-- | Validate a GCash reference number.
--
-- Whitespace is removed first, so @"1234 567 890123"@ is accepted. The
-- result must be exactly 13 digits; otherwise 'InvalidGCashRef' is returned
-- with the original input.
mkGCashRef :: Text -> Either PaymentError GCashRef
mkGCashRef raw
  | T.length ref == 13 && T.all isDigit ref = Right (GCashRef ref)
  | otherwise = Left (InvalidGCashRef raw)
  where
    ref = T.filter (not . isSpace) raw

-- | The 13 digits of a GCash reference number, without whitespace.
unGCashRef :: GCashRef -> Text
unGCashRef (GCashRef ref) = ref

-- | Record a cash payment for a receipt.
--
-- The amount due is the receipt's total. Fails with 'InsufficientCash' if
-- the tendered amount is less than that; otherwise the change is the
-- tendered amount minus the total.
payCash :: Receipt -> Money -> Either PaymentError Payment
payCash receipt tendered =
  case subtractMoney tendered due of
    Nothing -> Left (InsufficientCash due tendered)
    Just change -> Right (Cash tendered change)
  where
    due = receiptTotal receipt

-- | Record a GCash payment.
--
-- GCash payments are always for the exact receipt total, so only the
-- reference number is needed.
payGCash :: GCashRef -> Payment
payGCash = GCash
