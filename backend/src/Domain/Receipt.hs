-- |
-- Module : Domain.Receipt
-- Description : Modeling receipts for completed orders
--
-- A 'Receipt' records the order it was issued for, the purchased items, their
-- prices, any discount, the totals, and the time of purchase.
--
-- = Totals
--
-- * 'receiptSubtotal' is the sum of the line totals.
-- * 'receiptDiscountAmount' is how much the discount took off (zero when
--   there is no discount).
-- * 'receiptTotal' is the subtotal minus the discount: the amount due, which
--   "Domain.Payment" checks payments against.
--
-- All three are calculated by 'mkReceipt', so they always agree.
--
-- Receipts are meant to be printed on a receipt printer
-- implementing the ESC/POS protocol.
--
-- A receipt's identifier is not part of the receipt itself: a stored receipt
-- is an @'Domain.Id.Entity' Receipt@, which pairs it with its 'ReceiptId'
-- (see "Domain.Id").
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

    -- * Receipt
    Receipt,
    mkReceipt,
    receiptOrder,
    receiptItems,
    receiptSubtotal,
    receiptDiscount,
    receiptDiscountAmount,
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
import Domain.Discount (Discount, DiscountError, applyDiscount, discountAmount)
import Domain.Id (Id)
import Domain.Money (Money, scaleMoney)
import Domain.Order (OrderId)
import Domain.Product (ProductError, validateName)
import Domain.Quantity (Quantity, QuantityError, mkQuantity)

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

-- | Errors returned when constructing receipt items or receipts.
data ReceiptError
  = EmptyReceipt
  | ReceiptProductError ProductError
  | ReceiptQuantityError QuantityError
  | ReceiptDiscountError DiscountError
  deriving (Eq, Show)

-- | Create a receipt item, validating its product name and quantity.
--
-- Returns a wrapped product or quantity validation error if either is
-- invalid.
mkReceiptItem :: Text -> Money -> Int -> Either ReceiptError ReceiptItem
mkReceiptItem rawName price rawQty = do
  name <- first ReceiptProductError (validateName rawName)
  qty <- first ReceiptQuantityError (mkQuantity rawQty)
  pure (ReceiptItem name price qty)

-- | The identifier of a stored 'Receipt'.
--
-- An alias for @'Id' Receipt@. Values come from the database layer.
type ReceiptId = Id Receipt

-- | A completed receipt with at least one item, an optional discount, and
-- its calculated totals.
data Receipt = Receipt
  { receiptOrder :: OrderId,
    receiptItems :: NonEmpty ReceiptItem,
    -- | Sum of the line totals, before any discount.
    receiptSubtotal :: Money,
    -- | The discount applied, if any.
    receiptDiscount :: Maybe Discount,
    -- | How much the discount took off; zero when there is none.
    receiptDiscountAmount :: Money,
    -- | The subtotal minus the discount: the amount due.
    receiptTotal :: Money,
    receiptDate :: UTCTime
  }
  deriving (Eq, Show)

-- | Create a receipt for a stored order from its items, an optional
-- discount, and the purchase time.
--
-- The subtotal is calculated from the supplied items, and the discount is
-- applied to it. Fails with 'EmptyReceipt' for an empty item list, or with a
-- wrapped 'DiscountError' if the discount is larger than the subtotal.
mkReceipt ::
  OrderId ->
  [ReceiptItem] ->
  Maybe Discount ->
  UTCTime ->
  Either ReceiptError Receipt
mkReceipt orderId rawItems discount time = do
  items <- validateReceiptItems rawItems
  let subtotal = receiptTotalOf items
  (off, total) <- first ReceiptDiscountError (discountTotals discount subtotal)
  pure (Receipt orderId items subtotal discount off total time)

-- | The amount taken off and the discounted total for a subtotal.
--
-- With no discount, nothing is taken off and the total is the subtotal.
discountTotals :: Maybe Discount -> Money -> Either DiscountError (Money, Money)
discountTotals Nothing subtotal = Right (mempty, subtotal)
discountTotals (Just discount) subtotal =
  (,) <$> discountAmount discount subtotal <*> applyDiscount discount subtotal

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
