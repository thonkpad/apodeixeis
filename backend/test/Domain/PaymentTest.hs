{-# LANGUAGE OverloadedStrings #-}

module Domain.PaymentTest (spec) where

import Data.Time (UTCTime (..), fromGregorian, secondsToDiffTime)
import Domain.Discount (Discount (..), DiscountAmount (..), DiscountReason (..))
import Domain.Id.Internal (mkId)
import Domain.Money (Money, centavos, mkMoneyFromCentavos, mkMoneyFromPesos)
import Domain.Payment
import Domain.Percent (mkPercent)
import Domain.Receipt (Receipt, mkReceipt, mkReceiptItem)
import Test.Hspec

expectRight :: (Show e) => Either e a -> a
expectRight = either (error . ("Invalid test fixture: " ++) . show) id

pesos :: Integer -> Money
pesos = expectRight . mkMoneyFromPesos

-- | A receipt whose subtotal is 425 pesos (3 x 75 + 1 x 200).
receiptWith :: Maybe Discount -> Receipt
receiptWith discount =
  expectRight $
    mkReceipt
      (expectRight (mkId 1))
      [ expectRight (mkReceiptItem "kape" (pesos 75) 3),
        expectRight (mkReceiptItem "ensaymada" (pesos 200) 1)
      ]
      discount
      (UTCTime (fromGregorian 2025 12 1) (secondsToDiffTime 12 * 60 * 60))

-- | A receipt with no discount, so its total is 425 pesos.
testReceipt :: Receipt
testReceipt = receiptWith Nothing

spec :: Spec
spec = do
  describe "mkGCashRef" $ do
    it "accepts 13 digits" $ do
      unGCashRef <$> mkGCashRef "1234567890123"
        `shouldBe` Right "1234567890123"

    it "removes whitespace" $ do
      unGCashRef <$> mkGCashRef " 1234 567 890123 "
        `shouldBe` Right "1234567890123"

    it "rejects 12 digits" $ do
      unGCashRef <$> mkGCashRef "123456789012"
        `shouldBe` Left (InvalidGCashRef "123456789012")

    it "rejects 14 digits" $ do
      unGCashRef <$> mkGCashRef "12345678901234"
        `shouldBe` Left (InvalidGCashRef "12345678901234")

    it "rejects non-digits" $ do
      unGCashRef <$> mkGCashRef "123456789012a"
        `shouldBe` Left (InvalidGCashRef "123456789012a")

    it "rejects an empty string" $ do
      unGCashRef <$> mkGCashRef ""
        `shouldBe` Left (InvalidGCashRef "")

  describe "payCash" $ do
    it "gives change when more than the total is tendered" $ do
      case payCash testReceipt (pesos 500) of
        Right (CashPayment tendered change) -> do
          tendered `shouldBe` pesos 500
          change `shouldBe` pesos 75
        other -> expectationFailure (show other)

    it "gives no change for the exact total" $ do
      case payCash testReceipt (pesos 425) of
        Right (CashPayment tendered change) -> do
          tendered `shouldBe` pesos 425
          centavos change `shouldBe` 0
        other -> expectationFailure (show other)

    it "rejects cash one centavo short" $ do
      let short = expectRight (mkMoneyFromCentavos 42499)
      payCash testReceipt short
        `shouldBe` Left (InsufficientCash (pesos 425) short)

    it "checks cash against the discounted total" $ do
      -- 20% off 425 is 340 due
      let discount = Discount (PercentOff (expectRight (mkPercent 20))) (Promo "test")
          receipt = receiptWith (Just discount)
      case payCash receipt (pesos 400) of
        Right (CashPayment _ change) -> change `shouldBe` pesos 60
        other -> expectationFailure (show other)
      payCash receipt (pesos 339)
        `shouldBe` Left (InsufficientCash (pesos 340) (pesos 339))

    it "rejects zero cash" $ do
      payCash testReceipt (pesos 0)
        `shouldBe` Left (InsufficientCash (pesos 425) (pesos 0))

  describe "payGCash" $ do
    it "records the reference number" $ do
      let ref = expectRight (mkGCashRef "1234567890123")
      case payGCash ref of
        GCashPayment r -> r `shouldBe` ref
        other -> expectationFailure (show other)
