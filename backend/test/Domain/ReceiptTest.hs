{-# LANGUAGE OverloadedStrings #-}

module Domain.ReceiptTest (spec) where

import Domain.Money (Money, mkMoneyFromPesos)
import Domain.Receipt
import Test.Hspec

expectRight :: (Show e) => Either e a -> a
expectRight = either (error . ("Invalid test fixture: " ++) . show) id

testMoney :: Money
testMoney = expectRight $ mkMoneyFromPesos 67

spec :: Spec
spec = do
  describe "mkReceiptItem" $ do
    it "creates a valid ReceiptItem" $ do
      case mkReceiptItem "algo" testMoney 25 of
        Left err -> expectationFailure (show err)
        Right item -> do
          receiptProductName item `shouldBe` "algo"
          receiptUnitPrice item `shouldBe` testMoney
          receiptQuantity item `shouldBe` 25
