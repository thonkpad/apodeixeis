module Domain.ProductTest (spec) where

import Domain.Product
import Test.Hspec

spec :: Spec
spec = do
  describe "mkProductId" $ do
    it "can't be zero" $ do
      mkProductId 0 `shouldBe` Left (InvalidProductId 0)

    it "can't be negative" $ do
      let neg = (-1)
      mkProductId neg `shouldBe` Left (InvalidProductId neg)
