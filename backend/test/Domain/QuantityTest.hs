module Domain.QuantityTest (spec) where

import Domain.Quantity
import Test.Hspec

spec :: Spec
spec = do
  describe "mkQuantity" $ do
    it "accepts positive values" $
      fmap quantityToInt (mkQuantity 5) `shouldBe` Right 5

    it "rejects zero" $
      mkQuantity 0 `shouldBe` Left (NonPositiveQuantity 0)

    it "rejects negative values" $
      mkQuantity (-5) `shouldBe` Left (NonPositiveQuantity (-5))

  describe "quantityToInt" $ do
    it "returns the underlying value" $
      either (error . show) quantityToInt (mkQuantity 7) `shouldBe` 7
