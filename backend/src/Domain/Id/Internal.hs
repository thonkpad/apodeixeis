{-# LANGUAGE RoleAnnotations #-}

-- |
-- Module      : Domain.Id.Internal
-- Description : Construction of entity identifiers (restricted use)
--
-- This module exposes the 'Id' constructor and 'mkId'. Import it only from
-- code that is allowed to create identifiers:
--
-- * the database layer, when reading rows back, and
-- * tests, to build fixtures.
--
-- Everything else should import "Domain.Id", which exports the 'Id' type
-- without any way to create one. That way an 'Id' in the domain always
-- comes from storage instead of being made up by hand.
module Domain.Id.Internal
  ( -- * Errors
    IdError (..),

    -- * Id
    Id (..),
    mkId,
    unId,
  )
where

-- | A positive identifier for an entity of type @a@.
--
-- The type parameter only labels which entity the identifier belongs to; it
-- is never stored. An @Id Product@ cannot be used where an @Id Order@ is
-- expected.
newtype Id a = Id Int
  deriving (Eq, Ord, Show)

-- The default role for an unused type parameter is phantom, which would let
-- 'Data.Coerce.coerce' turn an @Id Product@ into an @Id Order@. Making it
-- nominal rules that out.
type role Id nominal

-- | Errors returned when constructing an 'Id'.
data IdError = NonPositiveId Int
  deriving (Eq, Show)

-- | Build an 'Id' from a raw 'Int'.
--
-- Returns 'NonPositiveId' if the value is zero or negative, matching
-- database-generated keys, which start at 1.
--
-- >>> mkId 3 :: Either IdError (Id ())
-- Right (Id 3)
--
-- >>> mkId 0 :: Either IdError (Id ())
-- Left (NonPositiveId 0)
mkId :: Int -> Either IdError (Id a)
mkId n
  | n <= 0 = Left (NonPositiveId n)
  | otherwise = Right (Id n)

-- | Extract the raw value of an 'Id', for example to write it to a database
-- column.
unId :: Id a -> Int
unId (Id n) = n
