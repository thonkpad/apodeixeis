-- |
-- Module : Domain.Product
-- Description : Modeling and handling products in a PoS
--
-- Products in a PoS system carry their product name and price (see "Domain.Money"), along with a unique identifier.
--
-- = Invariant
--
-- A 'ProductId' must be at least 1. The 'ProductId' must be constructed from
-- 'mkProductId'.
--
-- Instances of 'Product' can't have empty names. The 'Product'
-- is constructed from 'mkProduct'.
module Domain.Product
  ( -- * Errors
    ProductError (..),

    -- * ProductId
    ProductId,

    -- * Product
    Product,
    mkProduct,
    updatePrice,
    updateName,
    productId,
    productName,
    productPrice,
    validateName,

    -- * Catalog
    ProductCatalog,
  )
where

import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Text qualified as T
import Domain.Id (Id)
import Domain.Money (Money, MoneyError (..))

data ProductError
  = EmptyProductName
  deriving (Eq, Show)

-- | The identifier of a stored 'Product'.
--
-- An alias for @'Id' Product@, so other modules can keep writing
-- 'ProductId'. Values come from the database layer.
type ProductId = Id Product

-- | A 'Product' is represented by its product ID, name, and price.
--
-- Use 'mkProduct' to create instances of the type.
data Product = Product
  { productName :: Text,
    productPrice :: Money
  }
  deriving (Show, Eq)

-- | Takes an int, text, and 'Money' instance to create a 'Product'.
--
-- The inputs are validated through 'mkProductId' and 'validateName'.
--
-- >>> mkProduct 1 (T.pack "  algo  ") (money 50)
-- Right (Product {productId = ProductId 1, productName = "algo", productPrice = Money 5000})
-- >>> mkProduct 1 (T.pack "") (money 50)
-- Left EmptyProductName
mkProduct :: Text -> Money -> Either ProductError Product
mkProduct rawName price = do
  name <- validateName rawName
  pure (Product name price)

-- | Trims any trailing whitespaces and returns the trimmed
-- text.
--
-- But returns 'EmptyProductName' if text is empty.
validateName :: Text -> Either ProductError Text
validateName name
  | T.null trimmed = Left EmptyProductName
  | otherwise = Right trimmed
  where
    trimmed = T.strip name

-- | Change the price of an existing product.
--
-- >>> let p = either (error . show) id (mkProduct 1 (T.pack "  algo  ") (money 50))
-- >>> updatePrice p (money 25)
-- Right (Product {productId = ProductId 1, productName = "algo", productPrice = Money 2500})
updatePrice :: Product -> Money -> Either MoneyError Product
updatePrice prod newPrice
  | newPrice < mempty = Left NegativeMoney
  | otherwise = Right $ prod {productPrice = newPrice}

-- | Change the name of an existing product.
updateName :: Product -> Text -> Either ProductError Product
updateName prod newName = (\name -> prod {productName = name}) <$> validateName newName

type ProductCatalog = Map ProductId Product

-- $setup
-- >>> import Data.Either (fromRight)
-- >>> import Domain.Money (mkMoneyFromPesos)
-- >>> let money = fromRight mempty . mkMoneyFromPesos
