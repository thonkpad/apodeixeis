-- |
-- Module : Domain.Order
-- Description : Modeling and handling product(s) orders
--
-- An 'Order' is a collection of 'OrderItem's. An 'OrderItem' is
-- a specific 'Product' (via its 'ProductId') and its quantity.
--
-- = Invariants
--
-- An 'OrderItem' must have a quantity >= 1.
--
-- An 'OrderId' must be a number >= 1.
--
-- 'Order' instances cannot be empty.
module Domain.Order
  ( -- * Errors
    OrderError (..),

    -- * OrderId
    OrderId,
    mkOrderId,
    unOrderId,

    -- * OrderItem
    OrderItem,
    mkOrderItem,
    orderProduct,
    orderQuantity,
    validateQuantity,

    -- * Order
    Order,
    mkOrder,
    orderId,
    orderItems,
  )
where

import Domain.Product (ProductId)
import Domain.Quantity (Quantity, mkQuantity)

data OrderError
  = InvalidOrderId Int
  | InvalidQuantity
  | EmptyOrder
  deriving (Eq, Show)

-- | A product identifier and the quantity ordered.
--
-- Constructed via 'mkOrderItem'. An 'OrderItem' deliberately stores only a
-- 'ProductId'; it does not retain the product name or price. Code that turns
-- an order into a completed sale must resolve the product and capture the
-- relevant details in the receipt at that time. This means an 'Order' alone
-- is not a historical record of what was sold.
data OrderItem = OrderItem
  { orderProduct :: ProductId,
    orderQuantity :: Quantity
  }
  deriving (Show, Eq)

-- | Create an order item from a product ID and quantity.
--
-- Returns 'InvalidQuantity' if the quantity is not positive.
mkOrderItem :: ProductId -> Int -> Either OrderError OrderItem
mkOrderItem prodId qty = do
  n <- validateQuantity qty
  pure (OrderItem prodId n)

-- | Validate that a quantity is positive and return it as a 'Quantity'.
--
-- Returns 'InvalidQuantity' for zero or negative values.
validateQuantity :: Int -> Either OrderError Quantity
validateQuantity n = case mkQuantity n of
  Left _ -> Left InvalidQuantity
  Right quantity -> Right quantity

-- | A positive numeric identifier for an order.
--
-- Create values with 'mkOrderId'.
newtype OrderId = OrderId Int
  deriving (Eq, Show, Ord)

-- | A positive numeric identifier for an order.
--
-- Construct with 'mkOrderId'.
--
-- >>> mkOrderId 3
-- Right (OrderId 3)
-- >>> mkOrderId 0
-- Left (InvalidOrderId 0)
mkOrderId :: Int -> Either OrderError OrderId
mkOrderId rawId
  | rawId <= 0 = Left (InvalidOrderId rawId)
  | otherwise = Right (OrderId rawId)

-- | Extract the numeric value of an 'OrderId'.
unOrderId :: OrderId -> Int
unOrderId (OrderId oid) = oid

-- | An order containing an identifier and one or more items.
--
-- Create values with 'mkOrder'.
data Order = Order
  { orderId :: OrderId,
    orderItems :: [OrderItem]
  }
  deriving (Eq, Show)

-- | Create an order from its raw ID and items.
--
-- Fails if the ID is not positive or the item list is empty.
mkOrder :: Int -> [OrderItem] -> Either OrderError Order
mkOrder rawId rawItems = do
  oid <- mkOrderId rawId
  items <- validateItems rawItems
  pure (Order oid items)

-- | Validate that an order contains at least one item.
validateItems :: [OrderItem] -> Either OrderError [OrderItem]
validateItems [] = Left EmptyOrder
validateItems items = Right items
