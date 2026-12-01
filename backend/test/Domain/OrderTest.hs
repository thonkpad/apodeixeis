module Domain.OrderTest (spec) where

import Data.Either
import Domain.Order
import Domain.Product (ProductId, mkProductId)
import Test.Hspec

expectRight :: (Show e) => Either e a -> a
expectRight = either (error . ("Invalid test fixture: " ++) . show) id

testProductId :: ProductId
testProductId = expectRight (mkProductId 1)

testOrderId :: OrderId
testOrderId = expectRight (mkOrderId 5)

testOrderItem :: OrderItem
testOrderItem = expectRight (mkOrderItem testProductId 5)

testOrder :: Order
testOrder = expectRight (mkOrder 5 [testOrderItem])

spec :: Spec
spec = do
  describe "mkOrderId" $ do
    it "creates a valid OrderId" $ do
      mkOrderId 5 `shouldSatisfy` isRight

    it "fails on ints <= 0" $ do
      mkOrderId (-5) `shouldSatisfy` isLeft

  describe "unOrderId" $ do
    it "reverts OrderId to raw Int" $ do
      unOrderId testOrderId `shouldBe` 5

  describe "mkOrderItem" $ do
    it "creates a valid OrderItem" $ do
      mkOrderItem testProductId 5 `shouldBe` Right testOrderItem
    it "rejects a non-positive qty" $ do
      mkOrderItem testProductId 0 `shouldBe` Left InvalidQuantity

  describe "mkOrder" $ do
    it "creates a valid Order" $ do
      case mkOrder 5 [testOrderItem] of
        Left err -> expectationFailure (show err)
        Right order -> do
          orderId order `shouldBe` orderId testOrder
          orderItems order `shouldBe` orderItems testOrder

    it "rejects an empty order" $ do
      mkOrder 5 [] `shouldBe` Left EmptyOrder

    it "rejects an invalid order id" $ do
      mkOrder 0 [testOrderItem] `shouldBe` Left (InvalidOrderId 0)
