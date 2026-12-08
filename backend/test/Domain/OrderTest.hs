module Domain.OrderTest (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Domain.Id.Internal (mkId)
import Domain.Order
import Domain.Product (ProductId)
import Test.Hspec

expectRight :: (Show e) => Either e a -> a
expectRight = either (error . ("Invalid test fixture: " ++) . show) id

testProductId :: ProductId
testProductId = expectRight (mkId 1)

otherProductId :: ProductId
otherProductId = expectRight (mkId 2)

testOrderItem :: OrderItem
testOrderItem = expectRight (mkOrderItem testProductId 5)

otherOrderItem :: OrderItem
otherOrderItem = expectRight (mkOrderItem otherProductId 2)

spec :: Spec
spec = do
  describe "mkOrderItem" $ do
    it "creates a valid OrderItem" $ do
      let item = expectRight (mkOrderItem testProductId 5)
      orderProduct item `shouldBe` testProductId

    it "rejects a non-positive qty" $ do
      mkOrderItem testProductId 0 `shouldBe` Left InvalidQuantity

  describe "mkOrder" $ do
    it "creates an Order with a single item" $ do
      fmap orderItems (mkOrder [testOrderItem])
        `shouldBe` Right (testOrderItem :| [])

    it "keeps multiple items in order" $ do
      fmap orderItems (mkOrder [testOrderItem, otherOrderItem])
        `shouldBe` Right (testOrderItem :| [otherOrderItem])

    it "rejects an empty order" $ do
      mkOrder [] `shouldBe` Left EmptyOrder
