module Domain.Product
  ( ProductError (..),
    ProductId,
    mkProductId,
    unProductId,
    Product,
    mkProduct,
    updatePrice,
    productId,
    productName,
    productPrice,
    validateName,
    ProductCatalog,
  )
where

import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Text qualified as T
import Domain.Money (Money, MoneyError (..))

data ProductError
  = InvalidProductId Int
  | EmptyProductName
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
    productPrice :: Money
  }
  deriving (Show, Eq)

mkProduct :: Int -> Text -> Money -> Either ProductError Product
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

updatePrice :: Product -> Money -> Either MoneyError Product
updatePrice prod newPrice
  | newPrice < mempty = Left NegativeMoney
  | otherwise = Right $ prod {productPrice = newPrice}

type ProductCatalog = Map ProductId Product
