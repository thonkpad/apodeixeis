-- |
-- Module : Domain.Product
-- Description : Modeling and handling products in a PoS
--
-- Products in a PoS system carry their product name and price (see
-- "Domain.Money"). A product's identifier is not part of the product itself:
-- a stored product is an @'Entity' Product@, which pairs it with its
-- 'ProductId' (see "Domain.Id").
--
-- = Invariant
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
import Domain.Money (Money)

data ProductError
  = EmptyProductName
  deriving (Eq, Show)

-- | The identifier of a stored 'Product'.
--
-- An alias for @'Id' Product@, so other modules can keep writing
-- 'ProductId'. Values come from the database layer.
type ProductId = Id Product

-- | A 'Product' is represented by its name and price.
--
-- It has no identifier of its own; a stored product is an
-- @'Domain.Id.Entity' Product@.
--
-- Use 'mkProduct' to create instances of the type.
data Product = Product
  { productName :: Text,
    productPrice :: Money
  }
  deriving (Show, Eq)

-- | Takes a name and a 'Money' price to create a 'Product'.
--
-- The name is validated through 'validateName'.
--
-- >>> mkProduct (T.pack "  algo  ") (money 50)
-- Right (Product {productName = "algo", productPrice = Money 5000})
-- >>> mkProduct (T.pack "") (money 50)
-- Left EmptyProductName
mkProduct :: Text -> Money -> Either ProductError Product
mkProduct rawName price = do
  name <- validateName rawName
  pure (Product name price)

-- | Trims leading and trailing whitespace and returns the trimmed text.
--
-- Returns 'EmptyProductName' if nothing is left after trimming.
validateName :: Text -> Either ProductError Text
validateName name
  | T.null trimmed = Left EmptyProductName
  | otherwise = Right trimmed
  where
    trimmed = T.strip name

-- | Change the price of an existing product.
--
-- >>> let p = either (error . show) id (mkProduct (T.pack "  algo  ") (money 50))
-- >>> updatePrice p (money 25)
-- Product {productName = "algo", productPrice = Money 2500}
updatePrice :: Product -> Money -> Product
updatePrice prod newPrice = prod {productPrice = newPrice}

-- | Change the name of an existing product.
updateName :: Product -> Text -> Either ProductError Product
updateName prod newName = (\name -> prod {productName = name}) <$> validateName newName

-- | Products keyed by their identifier.
type ProductCatalog = Map ProductId Product

-- $setup
-- >>> import Data.Either (fromRight)
-- >>> import Domain.Money (mkMoneyFromPesos)
-- >>> let money = fromRight mempty . mkMoneyFromPesos
