module Domain.Receipt
  ( ReceiptError (..),
    ReceiptItem,
    mkReceiptItem,
    receiptProductName,
    receiptUnitPrice,
    receiptQuantity,
    ReceiptId,
    mkReceiptId,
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
import Data.Semigroup (stimes)
import Data.Text (Text)
import Data.Time (UTCTime)
import Domain.Order (OrderError, validateQuantity)
import Domain.Product (Price, ProductError, validateName)

data ReceiptItem = ReceiptItem
  { receiptProductName :: Text,
    receiptUnitPrice :: Price,
    receiptQuantity :: Int
  }
  deriving (Eq, Show)

data ReceiptError
  = InvalidReceiptId Int
  | EmptyReceipt
  | InvalidTotalPrice
  | ReceiptProductError ProductError
  | ReceiptOrderError OrderError
  deriving (Eq, Show)

mkReceiptItem :: Text -> Price -> Int -> Either ReceiptError ReceiptItem
mkReceiptItem rawName price rawQty = do
  name <- first ReceiptProductError (validateName rawName)
  qty <- first ReceiptOrderError (validateQuantity rawQty)
  pure (ReceiptItem name price qty)

newtype ReceiptId = ReceiptId Int
  deriving (Eq, Show, Ord)

mkReceiptId :: Int -> Either ReceiptError ReceiptId
mkReceiptId i
  | i < 0 = Left (InvalidReceiptId i)
  | otherwise = Right (ReceiptId i)

data Receipt = Receipt
  { receiptId :: ReceiptId,
    receiptItems :: [ReceiptItem],
    receiptTotal :: Price,
    receiptDate :: UTCTime
  }
  deriving (Eq, Show)

mkReceipt :: Int -> [ReceiptItem] -> UTCTime -> Either ReceiptError Receipt
mkReceipt rawId rawItems time = do
  rid <- mkReceiptId rawId
  items <- validateReceiptItems rawItems
  let total = receiptTotalOf items
  pure (Receipt rid items total time)

validateReceiptItems :: [ReceiptItem] -> Either ReceiptError [ReceiptItem]
validateReceiptItems [] = Left EmptyReceipt
validateReceiptItems rawItems = Right rawItems

receiptTotalOf :: [ReceiptItem] -> Price
receiptTotalOf = foldMap lineTotal

lineTotal :: ReceiptItem -> Price
lineTotal (ReceiptItem _ unit qty) = stimes qty unit
