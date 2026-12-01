module Domain.OrderTest (spec) where

import Data.Either
import Domain.Order
import Domain.Product (mkProductId)
import Test.Hspec

spec :: Spec
spec = do
  describe "mkOrderId" $ do
    it "creates a valid OrderId" $ do
      mkOrderId 5 `shouldSatisfy` isRight

    it "fails on ints <= 0" $ do
      mkOrderId (-5) `shouldSatisfy` isLeft

  describe "unOrderId" $ do
    it "reverts OrderId to raw Int" $ do
      case mkOrderId 5 of
        Left err -> expectationFailure (show err)
        Right oid -> unOrderId oid `shouldBe` 5

  describe "mkOrderItem" $ do
    it "creates a valid OrderItem" $ do
      let pidResult = mkProductId 1
      case pidResult of
        Left err -> expectationFailure (show err)
        Right pid ->
          case mkOrderItem pid 5 of
            Left err -> expectationFailure (show err)
            Right item -> do
              orderProduct item `shouldBe` pid
              orderQuantity item `shouldBe` 5
