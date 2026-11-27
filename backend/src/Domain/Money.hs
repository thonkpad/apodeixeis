{-# LANGUAGE DerivingVia #-}

module Domain.Money
  ( Money,
    MoneyError (..),
    mkMoneyFromCentavos,
    mkMoneyFromPesos,
    centavos,
    scaleMoney,
  )
where

import Data.Monoid (Sum (..))

newtype Money = Money Integer
  deriving (Show, Eq, Ord)
  deriving (Semigroup, Monoid) via (Sum Integer)

data MoneyError = NegativeMoney
  deriving (Eq, Show)

mkMoneyFromCentavos :: Integer -> Either MoneyError Money
mkMoneyFromCentavos amount
  | amount < 0 = Left NegativeMoney
  | otherwise = Right $ Money amount

mkMoneyFromPesos :: Integer -> Either MoneyError Money
mkMoneyFromPesos = mkMoneyFromCentavos . (* 100)

centavos :: Money -> Integer
centavos (Money amount) = amount

scaleMoney :: Integer -> Money -> Money
scaleMoney quantity (Money amount) = Money (quantity * amount)
