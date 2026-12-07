-- |
-- Module : Domain.Receipt
-- Description : Modeling receipts for completed orders
--
-- A 'Receipt' records the purchased items, their prices, the total, and the
-- time of purchase. Its total is calculated from its items.
--
-- Receipts are meant to be printed on a receipt printer
-- implementing the ESC/POS protocol.
module Domain.Receipt
  ( -- * Errors
    ReceiptError (..),

    -- * ReceiptItem
    ReceiptItem,
    mkReceiptItem,
    receiptProductName,
    receiptUnitPrice,
    receiptQuantity,

    -- * ReceiptId
    ReceiptId,
    mkReceiptId,

    -- * Receipt
    Receipt,
    mkReceipt,
    receiptId,
    receiptItems,
    receiptTotal,
    receiptDate,
    lineTotal,
  )
where

import Data.Bifunctor (first)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Semigroup (sconcat)
import Data.Text (Text)
import Data.Time (UTCTime)
import Domain.Money (Money, scaleMoney)
import Domain.Order (OrderError, validateQuantity)
import Domain.Product (ProductError, validateName)
import Domain.Quantity (Quantity)

-- | A product name, unit price, and quantity recorded on a receipt.
--
-- These are value snapshots rather than references to the current product
-- catalog. When completing a sale, build receipt items from the product
-- details and prices that apply to that sale. Keeping those values here lets
-- a receipt retain what was sold even if the product is renamed or repriced
-- later. 'OrderItem' contains only a product ID and quantity, so this
-- conversion must be performed by the application or sale workflow.
data ReceiptItem = ReceiptItem
  { receiptProductName :: Text,
    receiptUnitPrice :: Money,
    receiptQuantity :: Quantity
  }
  deriving (Eq, Show)

-- | Errors returned when constructing receipt IDs, items, or receipts.
data ReceiptError
  = InvalidReceiptId Int
  | EmptyReceipt
  | InvalidTotalPrice
  | ReceiptProductError ProductError
  | ReceiptOrderError OrderError
  deriving (Eq, Show)

-- | Create a receipt item, validating its product name and quantity.
--
-- Returns a wrapped product or order validation error if either is invalid.
mkReceiptItem :: Text -> Money -> Int -> Either ReceiptError ReceiptItem
mkReceiptItem rawName price rawQty = do
  name <- first ReceiptProductError (validateName rawName)
  qty <- first ReceiptOrderError (validateQuantity rawQty)
  pure (ReceiptItem name price qty)

-- | A non-negative numeric identifier for a receipt.
--
-- Construct values with 'mkReceiptId'.
newtype ReceiptId = ReceiptId Int
  deriving (Eq, Show, Ord)

-- | Create a 'ReceiptId' from a raw 'Int'.
--
-- Returns 'InvalidReceiptId' if the value is negative; zero is allowed.
mkReceiptId :: Int -> Either ReceiptError ReceiptId
mkReceiptId i
  | i < 0 = Left (InvalidReceiptId i)
  | otherwise = Right (ReceiptId i)

-- | A completed receipt with at least one item and its calculated total.
data Receipt = Receipt
  { receiptId :: ReceiptId,
    receiptItems :: NonEmpty ReceiptItem,
    receiptTotal :: Money,
    receiptDate :: UTCTime
  }
  deriving (Eq, Show)

-- | Create a receipt from its ID, items, and purchase time.
--
-- Fails for a negative ID or an empty item list. The total is calculated
-- from the supplied items.
mkReceipt :: Int -> [ReceiptItem] -> UTCTime -> Either ReceiptError Receipt
mkReceipt rawId rawItems time = do
  rid <- mkReceiptId rawId
  items <- validateReceiptItems rawItems
  let total = receiptTotalOf items
  pure (Receipt rid items total time)

-- | Ensure a receipt has at least one item.
validateReceiptItems :: [ReceiptItem] -> Either ReceiptError (NonEmpty ReceiptItem)
validateReceiptItems = maybe (Left EmptyReceipt) Right . nonEmpty

-- | Sum the line totals for all receipt items.
receiptTotalOf :: NonEmpty ReceiptItem -> Money
receiptTotalOf = sconcat . fmap lineTotal

-- | Calculate an item's total price by multiplying its unit price by its quantity.
lineTotal :: ReceiptItem -> Money
lineTotal (ReceiptItem _ unit qty) =
  scaleMoney qty unit
