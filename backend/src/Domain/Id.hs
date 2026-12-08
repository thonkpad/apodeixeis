-- |
-- Module      : Domain.Id
-- Description : Typed identifiers and stored entities
--
-- Domain types such as products and orders do not carry their own
-- identifiers. An identifier is attached once a value has been stored, by
-- wrapping it in an 'Entity'.
--
-- 'Id' is labelled with the type it identifies, so mixing up identifiers is a
-- type error:
--
-- @
-- getProduct :: Id Product -> ...
-- getProduct orderId   -- rejected: orderId is an Id Order
-- @
--
-- This module exports no way to create an 'Id'. Identifiers come from the
-- database layer, which uses "Domain.Id.Internal".
module Domain.Id
  ( -- * Errors
    IdError (..),

    -- * Id
    Id,
    unId,

    -- * Entity
    Entity (..),
  )
where

import Domain.Id.Internal (Id, IdError (..), unId)

-- | A stored value together with its identifier.
--
-- The identifier's type is tied to the value's type: an @Entity Product@
-- always carries an @Id Product@.
data Entity a = Entity
  { entityId :: Id a,
    entityVal :: a
  }
  deriving (Eq, Show)
