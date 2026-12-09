module Domain.Payment
  ( -- * Errors
    PaymentError (..),

    -- * GCashRef
    GCashRef,
    mkGCashRef,
    unGCashRef,

    -- * Payment
    Payment (..),
  )
where

import Data.Char (isDigit, isSpace)
import Data.Text (Text)
import qualified Data.Text as T
import Domain.Money (Money)

newtype GCashRef = GCashRef Text
  deriving (Eq, Show)

data Payment
  = -- | Paid in cash.
    Cash
      Money -- ^ Amount tendered by the customer.
  | -- | Paid via GCash.
    GCash
      GCashRef -- ^ Reference number from the GCash receipt.
  deriving (Eq, Show)

data PaymentError
  = -- | The cash tendered does not cover the amount due.
    InsufficientCash
      Money -- ^ Amount due.
      Money -- ^ Amount tendered.
  | -- | The text is not a valid GCash reference number.
    InvalidGCashRef
      Text -- ^ The rejected input.
  deriving (Eq, Show)

mkGCashRef :: Text -> Either PaymentError GCashRef
mkGCashRef raw
  | T.length ref == 13 && T.all isDigit ref = Right (GCashRef ref)
  | otherwise = Left (InvalidGCashRef raw)
  where
    ref = T.filter (not . isSpace) raw

unGCashRef :: GCashRef -> Text
unGCashRef (GCashRef ref) = ref
