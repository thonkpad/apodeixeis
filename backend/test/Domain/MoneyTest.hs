module Domain.MoneyTest (spec) where

import Domain.Money
import Domain.Quantity (mkQuantity)
import Test.Hspec

expectRight :: (Show e) => Either e a -> a
expectRight = either (error . ("Invalid test fixture: " ++) . show) id

spec :: Spec
spec = do
  describe "mkMoneyFromCentavos" $ do
    it "preserves the centavo amount" $ do
      fmap centavos (mkMoneyFromCentavos 2499)
        `shouldBe` Right 2499

    it "rejects negative values" $ do
      mkMoneyFromCentavos (-1)
        `shouldBe` Left NegativeMoney

  describe "mkMoneyFromPesos" $ do
    it "converts whole pesos to centavos" $ do
      fmap centavos (mkMoneyFromPesos 24)
        `shouldBe` Right 2400

    it "rejects negative values" $ do
      mkMoneyFromPesos (-1)
        `shouldBe` Left NegativeMoney

  describe "scaleMoney" $ do
    it "multiplies by a quantity" $ do
      let money = expectRight (mkMoneyFromCentavos 2499)
          quantity = expectRight (mkQuantity 3)
      centavos (scaleMoney quantity money) `shouldBe` 7497
