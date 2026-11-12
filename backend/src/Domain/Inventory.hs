module Domain.Inventory
  ( InventoryItem,
    Inventory (..),
  )
where

import Data.Map.Strict (Map)
import Data.Time (UTCTime)
import Domain.Product (ProductId)

type InventoryItem = Map ProductId Int

data Inventory = Inventory
  { inventoryId :: Int,
    inventoryItems :: [InventoryItem],
    inventoryDate :: UTCTime
  }
  deriving (Eq, Show)
