{-# LANGUAGE OverloadedStrings #-}

module Domain.DiscountTest (spec) where

import Domain.Discount
import Domain.Money (Money, centavos, mkMoneyFromCentavos, mkMoneyFromPesos)
import Domain.Percent (PercentError (..), mkPercent, percentToInt)
import Test.Hspec

expectRight :: (Show e) => Either e a -> a
expectRight = either (error . ("Invalid test fixture: " ++) . show) id

pesos :: Integer -> Money
pesos = expectRight . mkMoneyFromPesos

centavosOf :: Integer -> Money
centavosOf = expectRight . mkMoneyFromCentavos

percentOff :: Int -> Discount
percentOff n = Discount (PercentOff (expectRight (mkPercent n))) (Promo "test")

amountOff :: Money -> Discount
amountOff m = Discount (AmountOff m) (Promo "test")

spec :: Spec
spec = do
  describe "mkPercent" $ do
    it "accepts 1 and 100" $ do
      percentToInt <$> mkPercent 1 `shouldBe` Right 1
      percentToInt <$> mkPercent 100 `shouldBe` Right 100

    it "rejects 0" $ do
      percentToInt <$> mkPercent 0 `shouldBe` Left (InvalidPercent 0)

    it "rejects values above 100" $ do
      percentToInt <$> mkPercent 101 `shouldBe` Left (InvalidPercent 101)

    it "rejects negative values" $ do
      percentToInt <$> mkPercent (-10) `shouldBe` Left (InvalidPercent (-10))

  describe "mkIdNumber" $ do
    it "trims surrounding whitespace" $ do
      unIdNumber <$> mkIdNumber "  12-3456  " `shouldBe` Right "12-3456"

    it "rejects an empty string" $ do
      unIdNumber <$> mkIdNumber "" `shouldBe` Left EmptyIdNumber

    it "rejects whitespace only" $ do
      unIdNumber <$> mkIdNumber "   " `shouldBe` Left EmptyIdNumber

  describe "discountAmount" $ do
    it "takes a percentage of the subtotal" $ do
      discountAmount (percentOff 20) (pesos 425) `shouldBe` Right (pesos 85)

    it "rounds half a centavo up" $ do
      -- 20% of 33.33 is 6.666, and 15% of 0.10 is 0.015
      discountAmount (percentOff 20) (centavosOf 3333) `shouldBe` Right (centavosOf 667)
      discountAmount (percentOff 15) (centavosOf 10) `shouldBe` Right (centavosOf 2)

    it "rounds below half a centavo down" $ do
      -- 10% of 0.04 is 0.004
      discountAmount (percentOff 10) (centavosOf 4) `shouldBe` Right (centavosOf 0)

    it "takes the whole subtotal at 100%" $ do
      discountAmount (percentOff 100) (pesos 425) `shouldBe` Right (pesos 425)

    it "returns a fixed amount unchanged" $ do
      discountAmount (amountOff (pesos 50)) (pesos 425) `shouldBe` Right (pesos 50)

    it "rejects a fixed amount larger than the subtotal" $ do
      discountAmount (amountOff (centavosOf 42501)) (pesos 425)
        `shouldBe` Left (DiscountExceedsSubtotal (pesos 425) (centavosOf 42501))

    it "ignores the reason when calculating" $ do
      let ref = expectRight (mkIdNumber "SC-001")
          senior = Discount (PercentOff (expectRight (mkPercent 20))) (SeniorCitizen ref)
      discountAmount senior (pesos 425) `shouldBe` Right (pesos 85)

  describe "applyDiscount" $ do
    it "subtracts a percentage discount" $ do
      applyDiscount (percentOff 20) (pesos 425) `shouldBe` Right (pesos 340)

    it "subtracts a fixed discount" $ do
      applyDiscount (amountOff (pesos 50)) (pesos 425) `shouldBe` Right (pesos 375)

    it "allows a fixed discount equal to the subtotal" $ do
      centavos <$> applyDiscount (amountOff (pesos 425)) (pesos 425) `shouldBe` Right 0

    it "reaches zero at 100%" $ do
      centavos <$> applyDiscount (percentOff 100) (pesos 425) `shouldBe` Right 0

    it "rejects a fixed amount larger than the subtotal" $ do
      applyDiscount (amountOff (centavosOf 42501)) (pesos 425)
        `shouldBe` Left (DiscountExceedsSubtotal (pesos 425) (centavosOf 42501))

    it "equals the subtotal minus discountAmount" $ do
      let subtotal = centavosOf 3333
          d = percentOff 20
      (centavos <$> applyDiscount d subtotal)
        `shouldBe` ((centavos subtotal -) . centavos <$> discountAmount d subtotal)
