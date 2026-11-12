{-# LANGUAGE DerivingVia #-}

module MyLib (someFunc) where

import Data.Bifunctor (first)
import Data.Map.Strict (Map)
import Data.Monoid (Sum (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import Domain.Product (ProductId)

someFunc :: IO ()
someFunc = putStrLn "someFunc"

type InventoryItem = Map ProductId Int

data Inventory = Inventory
  { inventoryId :: Int,
    inventoryItems :: [InventoryItem],
    inventoryDate :: UTCTime
  }
  deriving (Eq, Show)
