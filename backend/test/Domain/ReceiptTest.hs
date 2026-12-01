{-# LANGUAGE OverloadedStrings #-}

module Domain.ReceiptTest (spec) where

import Data.Either
import Domain.Money (Money, mkMoneyFromPesos)
import Domain.Order (OrderError (..))
import Domain.Product (ProductError (..))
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

    it "rejects a blank product name" $ do
      mkReceiptItem "   " testMoney 25
        `shouldBe` Left (ReceiptProductError EmptyProductName)

    it "rejects a zero quantity" $ do
      mkReceiptItem "algo" testMoney 0
        `shouldBe` Left (ReceiptOrderError InvalidQuantity)

    it "rejects a negative quantity" $ do
      mkReceiptItem "algo" testMoney (-1)
        `shouldBe` Left (ReceiptOrderError InvalidQuantity)

  describe "mkReceiptId" $ do
    it "creates a valid ReceiptId" $ do
      mkReceiptId 1 `shouldSatisfy` isRight

    it "rejects a negative int" $ do
      mkReceiptId (-1) `shouldBe` Left (InvalidReceiptId (-1))
