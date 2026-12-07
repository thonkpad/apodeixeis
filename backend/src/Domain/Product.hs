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
    mkProductId,
    unProductId,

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
import Domain.Money (Money, MoneyError (..))

data ProductError
  = InvalidProductId Int
  | EmptyProductName
  deriving (Eq, Show)

-- | A positive number identifier for a product.
--
-- Not created directly by hand. Use 'mkProductId'
newtype ProductId = ProductId Int
  deriving (Eq, Show, Ord)

-- | Create a 'ProductId' from a raw 'Int'
--
-- Returns 'InvalidProduct n' if n <= 0.
--
-- This normally isn't used directly but is instead part of
-- the validation process of 'mkProduct'.
--
-- >>> mkProductId 3
-- Right (ProductId 3)
-- >>> mkProductId (-3)
-- Left (InvalidProductId (-3))
mkProductId :: Int -> Either ProductError ProductId
mkProductId n
  | n > 0 = Right (ProductId n)
  | otherwise = Left (InvalidProductId n)

-- | Extracts a 'ProductId' number back to 'Int'.
unProductId :: ProductId -> Int
unProductId (ProductId n) = n

-- | A 'Product' is represented by its product ID, name, and price.
--
-- Use 'mkProduct' to create instances of the type.
data Product = Product
  { productId :: ProductId,
    productName :: Text,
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
mkProduct :: Int -> Text -> Money -> Either ProductError Product
mkProduct rawId rawName price = do
  pid <- mkProductId rawId
  name <- validateName rawName
  pure (Product pid name price)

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
