module Domain.OrderTest (spec) where

import Data.Either
import Domain.Order
import Test.Hspec

spec :: Spec
spec = do
  describe "mkOrderId" $ do
    it "creates a valid OrderId" $ do
      mkOrderId 5 `shouldSatisfy` isRight

    it "fails on ints <= 0" $ do
      mkOrderId (-5) `shouldSatisfy` isLeft
