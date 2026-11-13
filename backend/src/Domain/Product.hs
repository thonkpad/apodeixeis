{-# LANGUAGE DerivingVia #-}

module Domain.Product
  ( ProductError (..),
    ProductId,
    mkProductId,
    unProductId,
    Price,
    mkPriceFromCents,
    mkPriceFromUnits,
    priceCents,
    scalePrice,
    Product,
    mkProduct,
    productId,
    productName,
    productPrice,
    validateName,
    ProductCatalog,
  )
where

import Data.Map.Strict (Map)
import Data.Monoid (Sum (..))
import Data.Text (Text)
import Data.Text qualified as T

newtype Price = Price Int
  deriving (Show, Eq, Ord)
  deriving (Semigroup, Monoid) via (Sum Int)

mkPriceFromCents :: Int -> Either ProductError Price
mkPriceFromCents n
  | n < 0 = Left NegativePrice
  | otherwise = Right (Price n)

mkPriceFromUnits :: Int -> Either ProductError Price
mkPriceFromUnits = mkPriceFromCents . (* 100)

priceCents :: Price -> Int
priceCents (Price n) = n

scalePrice :: Int -> Price -> Price
scalePrice n (Price p) = Price $ n * p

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
  pure (Product pid name price)

validateName :: Text -> Either ProductError Text
validateName name
  | T.null trimmed = Left EmptyProductName
  | otherwise = Right trimmed
  where
    trimmed = T.strip name

type ProductCatalog = Map ProductId Product
