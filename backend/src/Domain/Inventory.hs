-- |
-- Module      : Domain.Inventory
-- Description : Stock snapshots for products
--
-- An 'Inventory' is a point-in-time snapshot of how many units of each
-- 'ProductId' are on hand. Stock counts are stored as 'Quantity' values, so a
-- negative count cannot be represented; a product with no entry has zero
-- stock.
module Domain.Inventory
  ( InventoryError (..),
    Stock,
    mkStock,
    stockOf,
    stockToList,
    InventoryId,
    mkInventoryId,
    Inventory (..),
    mkInventory,
  )
where

import Data.Foldable (traverse_)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Time (UTCTime)
import Domain.Product (ProductId)
import Domain.Quantity (Quantity, mkQuantity, quantityToInt)

data InventoryError
  = InvalidInventoryId Int
  | NegativeStock ProductId Int
  | StockTotalOverflow ProductId Integer
  deriving (Eq, Show)

-- | Positive stock counts keyed by product.
--
-- Only products with a positive count are stored; 'stockOf' treats a missing
-- product as zero.
newtype Stock = Stock (Map ProductId Quantity)
  deriving (Eq, Show)

-- | Build a stock snapshot from raw counts.
--
-- Negative counts are rejected with 'NegativeStock'. Repeated product IDs are
-- summed, and zero totals are omitted. A summed total that does not fit in an
-- 'Int' is rejected with 'StockTotalOverflow' rather than wrapping around.
mkStock :: [(ProductId, Int)] -> Either InventoryError Stock
mkStock entries = do
  traverse_ check entries
  let totals = Map.fromListWith (+) (map (fmap toInteger) entries)
  pairs <- traverse toEntry (Map.toList (Map.filter (/= 0) totals))
  pure (Stock (Map.fromList pairs))
  where
    check (pid, n)
      | n < 0 = Left (NegativeStock pid n)
      | otherwise = Right ()

    toEntry (pid, total)
      | total > toInteger (maxBound :: Int) =
          Left (StockTotalOverflow pid total)
      | otherwise =
          case mkQuantity (fromInteger total) of
            Left _ -> Left (StockTotalOverflow pid total)
            Right quantity -> Right (pid, quantity)

-- | How many units of a product are in stock; zero if there is no entry.
stockOf :: ProductId -> Stock -> Int
stockOf pid (Stock m) = maybe 0 quantityToInt (Map.lookup pid m)

-- | The stock snapshot as a list of non-zero counts.
stockToList :: Stock -> [(ProductId, Int)]
stockToList (Stock m) = map (fmap quantityToInt) (Map.toList m)

newtype InventoryId = InventoryId Int
  deriving (Eq, Show, Ord)

mkInventoryId :: Int -> Either InventoryError InventoryId
mkInventoryId n
  | n <= 0 = Left (InvalidInventoryId n)
  | otherwise = Right (InventoryId n)

data Inventory = Inventory
  { inventoryId :: InventoryId,
    inventoryStock :: Stock,
    inventoryDate :: UTCTime
  }
  deriving (Eq, Show)

mkInventory :: Int -> Stock -> UTCTime -> Either InventoryError Inventory
mkInventory rawId stock time = do
  iid <- mkInventoryId rawId
  pure $ Inventory iid stock time
