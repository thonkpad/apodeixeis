module MyLib (someFunc) where

import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Time (UTCTime)

someFunc :: IO ()
someFunc = putStrLn "someFunc"

newtype ProductId = ProductId Int
  deriving (Eq, Show, Ord)

data Product = Product
  { productId :: ProductId,
    productName :: Data.Text.Text,
    productPrice :: Price
  }
  deriving (Show, Eq)

newtype Price = Price Int
  deriving (Show, Eq, Ord)

type ProductCatalog = Map ProductId Product

data OrderItem = OrderItem
  { orderProduct :: ProductId,
    orderQuantity :: Int
  }
  deriving (Show, Eq)

newtype OrderId = OrderId Int
  deriving (Eq, Show, Ord)

data Order = Order
  { orderId :: OrderId,
    orderItems :: [OrderItem]
  }
  deriving (Eq, Show)

data ReceiptItem = ReceiptItem
  { receiptProductName :: Data.Text.Text,
    receiptUnitprice :: Price,
    receiptQuantity :: Int
  }
  deriving (Eq, Show)

data Receipt = Receipt
  { receiptId :: Int,
    receiptItems :: [ReceiptItem],
    receiptTotal :: Price,
    receiptDate :: UTCTime
  }
  deriving (Eq, Show)
