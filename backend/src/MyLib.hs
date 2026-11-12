{-# LANGUAGE DerivingVia #-}

module MyLib (someFunc) where

import Data.Bifunctor (first)
import Data.Map.Strict (Map)
import Data.Monoid (Sum (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)

someFunc :: IO ()
someFunc = putStrLn "someFunc"

newtype Price = Price Int
  deriving (Show, Eq, Ord)
  deriving (Semigroup, Monoid) via (Sum Int)

mkPrice :: Int -> Either ProductError Price
mkPrice n
  | n < 0 = Left NegativePrice
  | otherwise = Right (Price (n * 100))

data ProductError
  = InvalidProductId Int
  | EmptyProductName
  | NegativePrice
  deriving (Eq, Show)

newtype ProductId = ProductId Int
  deriving (Eq, Show, Ord)

mkProductId :: Int -> Either ProductError ProductId
mkProductId n
  | n > 0 = Right (ProductId n)
  | otherwise = Left (InvalidProductId n)

unProductId :: ProductId -> Int
unProductId (ProductId n) = n

data Product = Product
  { productId :: ProductId,
    productName :: Text,
    productPrice :: Price
  }
  deriving (Show, Eq)

mkProduct :: Int -> Text -> Price -> Either ProductError Product
mkProduct rawId rawName price = do
  pid <- mkProductId rawId
  name <- validateName rawName
  p <- validatePrice price
  pure (Product pid name p)

validateName :: Text -> Either ProductError Text
validateName name
  | T.null trimmed = Left EmptyProductName
  | otherwise = Right trimmed
  where
    trimmed = T.strip name

validatePrice :: Price -> Either ProductError Price
validatePrice price
  | price < Price 0 = Left NegativePrice
  | otherwise = Right price

type ProductCatalog = Map ProductId Product

data OrderError
  = InvalidOrderId Int
  | InvalidQuantity
  | EmptyOrder
  deriving (Eq, Show)

data OrderItem = OrderItem
  { orderProduct :: ProductId,
    orderQuantity :: Int
  }
  deriving (Show, Eq)

mkOrderItem :: ProductId -> Int -> Either OrderError OrderItem
mkOrderItem prodId qty = do
  n <- validateQuantity qty
  pure (OrderItem prodId n)

validateQuantity :: Int -> Either OrderError Int
validateQuantity n
  | n <= 0 = Left InvalidQuantity
  | otherwise = Right n

newtype OrderId = OrderId Int
  deriving (Eq, Show, Ord)

mkOrderId :: Int -> Either OrderError OrderId
mkOrderId rawId
  | rawId < 0 = Left (InvalidOrderId rawId)
  | otherwise = Right (OrderId rawId)

unOrderId :: OrderId -> Int
unOrderId (OrderId id) = id

data Order = Order
  { orderId :: OrderId,
    orderItems :: [OrderItem]
  }
  deriving (Eq, Show)

mkOrder :: Int -> [OrderItem] -> Either OrderError Order
mkOrder rawId rawItems = do
  oid <- mkOrderId rawId
  items <- validateItems rawItems
  pure (Order oid items)

validateItems :: [OrderItem] -> Either OrderError [OrderItem]
validateItems [] = Left EmptyOrder
validateItems items = Right items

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
mkReceiptItem rawName rawPrice rawQty = do
  name <- first ReceiptProductError (validateName rawName)
  price <- first ReceiptProductError (validatePrice rawPrice)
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
lineTotal (ReceiptItem _ (Price p) q) = Price (p * q)

type InventoryItem = Map ProductId Int

data Inventory = Inventory
  { inventoryId :: Int,
    inventoryItems :: [InventoryItem],
    inventoryDate :: UTCTime
  }
  deriving (Eq, Show)
