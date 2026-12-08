module Domain.InventoryTest (spec) where

import Data.Either (isLeft, isRight)
import Domain.Inventory
import Domain.Id.Internal (mkId)
import Domain.Product (ProductId)
import Test.Hspec

expectRight :: (Show e) => Either e a -> a
expectRight = either (error . ("Invalid test fixture: " ++) . show) id

testProductId :: ProductId
testProductId = expectRight (mkId 1)

otherProductId :: ProductId
otherProductId = expectRight (mkId 2)

spec :: Spec
spec = do
  describe "mkStock" $ do
    it "accepts non-negative counts" $
      fmap stockToList (mkStock [(testProductId, 5)])
        `shouldBe` Right [(testProductId, 5)]

    it "rejects a negative count" $
      mkStock [(testProductId, (-1))]
        `shouldBe` Left (NegativeStock testProductId (-1))

    it "sums repeated product entries" $
      fmap stockToList (mkStock [(testProductId, 2), (testProductId, 3)])
        `shouldBe` Right [(testProductId, 5)]

    it "omits zero counts" $
      fmap stockToList (mkStock [(testProductId, 0), (otherProductId, 4)])
        `shouldBe` Right [(otherProductId, 4)]

    it "rejects a total that overflows Int" $
      mkStock [(testProductId, maxBound), (testProductId, 1)]
        `shouldBe` Left
          (StockTotalOverflow testProductId (toInteger (maxBound :: Int) + 1))

  describe "stockOf" $ do
    it "returns 0 for a product with no stock" $
      stockOf testProductId (expectRight (mkStock [])) `shouldBe` 0

    it "returns the stored count" $
      stockOf testProductId (expectRight (mkStock [(testProductId, 5)]))
        `shouldBe` 5

  describe "mkInventoryId" $ do
    it "accepts a positive id" $
      mkInventoryId 1 `shouldSatisfy` isRight

    it "rejects non-positive ids" $ do
      mkInventoryId 0 `shouldSatisfy` isLeft
      mkInventoryId (-1) `shouldSatisfy` isLeft
