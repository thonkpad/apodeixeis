module Main (main) where

import Domain.MoneyTest qualified as MoneyTest
import Domain.ProductTest qualified as ProductTest
import Test.Tasty (defaultMain, testGroup)
import Test.Tasty.Hspec (testSpec)

main :: IO ()
main = do
  money <- testSpec "Money" MoneyTest.spec
  prod <- testSpec "Product" ProductTest.spec
  defaultMain (testGroup "Domain" [money, prod])
