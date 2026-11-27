module Main (main) where

import Domain.MoneyTest qualified as MoneyTest
import Test.Tasty (defaultMain, testGroup)
import Test.Tasty.Hspec (testSpec)

main :: IO ()
main = do
  money <- testSpec "Money" MoneyTest.spec
  defaultMain (testGroup "Domain" [money])
