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

data InventoryError
  = InvalidInventoryId Int
  | NegativeStock ProductId Int
  deriving (Eq, Show)

newtype Stock = Stock (Map ProductId Int)
  deriving (Eq, Show)

mkStock :: [(ProductId, Int)] -> Either InventoryError Stock
mkStock entries = do
  traverse_ check entries
  pure (Stock (Map.fromListWith (+) entries))
  where
    check (pid, n)
      | n < 0 = Left (NegativeStock pid n)
      | otherwise = Right ()

stockOf :: ProductId -> Stock -> Int
stockOf pid (Stock m) = Map.findWithDefault 0 pid m

stockToList :: Stock -> [(ProductId, Int)]
stockToList (Stock m) = Map.toList m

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
