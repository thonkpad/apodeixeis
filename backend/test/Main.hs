module Main (main) where

import Domain.MoneyTest qualified as MoneyTest
import Domain.OrderTest qualified as OrderTest
import Domain.ProductTest qualified as ProductTest
import Domain.QuantityTest qualified as QuantityTest
import Domain.ReceiptTest qualified as ReceiptTest
import Test.Tasty (defaultMain, testGroup)
import Test.Tasty.Hspec (testSpec)

main :: IO ()
main = do
  money <- testSpec "Money" MoneyTest.spec
  prod <- testSpec "Product" ProductTest.spec
  order <- testSpec "Order" OrderTest.spec
  receipt <- testSpec "Receipt" ReceiptTest.spec
  quantity <- testSpec "Quantity" QuantityTest.spec
  defaultMain (testGroup "Domain" [money, prod, order, receipt, quantity])
