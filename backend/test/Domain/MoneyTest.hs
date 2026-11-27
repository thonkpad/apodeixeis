module Domain.MoneyTest (spec) where

import Domain.Money
import Test.Hspec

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
      case mkMoneyFromCentavos 2499 of
        Left err -> expectationFailure (show err)
        Right money ->
          centavos (scaleMoney 3 money) `shouldBe` 7497
