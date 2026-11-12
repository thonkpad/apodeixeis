module Domain.Order
  ( OrderError (..),
    OrderId,
    mkOrderId,
    unOrderId,
    OrderItem,
    mkOrderItem,
    orderProduct,
    orderQuantity,
    validateQuantity,
    Order,
    mkOrder,
    orderId,
    orderItems,
  )
where

import Domain.Product (ProductId)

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
  | rawId <= 0 = Left (InvalidOrderId rawId)
  | otherwise = Right (OrderId rawId)

unOrderId :: OrderId -> Int
unOrderId (OrderId oid) = oid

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
