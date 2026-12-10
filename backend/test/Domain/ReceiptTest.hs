{-# LANGUAGE OverloadedStrings #-}

module Domain.ReceiptTest (spec) where

import Data.List.NonEmpty qualified as NE
import Data.Time (UTCTime (..), fromGregorian, secondsToDiffTime)
import Domain.Discount
  ( Discount (..),
    DiscountAmount (..),
    DiscountError (..),
    DiscountReason (..),
  )
import Domain.Id.Internal (mkId)
import Domain.Money (Money, centavos, mkMoneyFromPesos)
import Domain.Percent (mkPercent)
import Domain.Order (OrderId)
import Domain.Product (ProductError (..))
import Domain.Quantity (QuantityError (..), quantityToInt)
import Domain.Receipt
import Test.Hspec

expectRight :: (Show e) => Either e a -> a
expectRight = either (error . ("Invalid test fixture: " ++) . show) id

testMoney, testMoney1, testMoney2 :: Money
testMoney = expectRight $ mkMoneyFromPesos 67
testMoney1 = expectRight $ mkMoneyFromPesos 69
testMoney2 = expectRight $ mkMoneyFromPesos 420

testOrderId :: OrderId
testOrderId = expectRight (mkId 1)

testTime :: UTCTime
testTime =
  UTCTime (fromGregorian 2025 12 1) (secondsToDiffTime 12 * 60 * 60)

testReceiptItemList :: [ReceiptItem]
testReceiptItemList =
  map
    expectRight
    [ mkReceiptItem "cosa" testMoney1 5,
      mkReceiptItem "mas" testMoney2 10
    ]

spec :: Spec
spec = do
  describe "mkReceiptItem" $ do
    it "creates a valid ReceiptItem" $ do
      case mkReceiptItem "algo" testMoney 25 of
        Left err -> expectationFailure (show err)
        Right item -> do
          receiptProductName item `shouldBe` "algo"
          receiptUnitPrice item `shouldBe` testMoney
          quantityToInt (receiptQuantity item) `shouldBe` 25

    it "rejects a blank product name" $ do
      mkReceiptItem "   " testMoney 25
        `shouldBe` Left (ReceiptProductError EmptyProductName)

    it "rejects a zero quantity" $ do
      mkReceiptItem "algo" testMoney 0
        `shouldBe` Left (ReceiptQuantityError (NonPositiveQuantity 0))

    it "rejects a negative quantity" $ do
      mkReceiptItem "algo" testMoney (-1)
        `shouldBe` Left (ReceiptQuantityError (NonPositiveQuantity (-1)))

  describe "mkReceipt" $ do
    it "creates a correct receipt" $ do
      case mkReceipt testOrderId testReceiptItemList Nothing testTime of
        Left err -> expectationFailure (show err)
        Right receipt -> do
          receiptOrder receipt `shouldBe` testOrderId
          receiptItems receipt `shouldBe` NE.fromList testReceiptItemList
          receiptDate receipt `shouldBe` testTime
          receiptDiscount receipt `shouldBe` Nothing
          centavos (receiptSubtotal receipt) `shouldBe` 454500
          centavos (receiptDiscountAmount receipt) `shouldBe` 0
          centavos (receiptTotal receipt) `shouldBe` 454500

    it "rejects an empty item list" $ do
      mkReceipt testOrderId [] Nothing testTime `shouldBe` Left EmptyReceipt

    it "applies a percentage discount" $ do
      let discount =
            Discount
              (PercentOff (expectRight (mkPercent 20)))
              (Promo "holiday")
      case mkReceipt testOrderId testReceiptItemList (Just discount) testTime of
        Left err -> expectationFailure (show err)
        Right receipt -> do
          receiptDiscount receipt `shouldBe` Just discount
          centavos (receiptSubtotal receipt) `shouldBe` 454500
          centavos (receiptDiscountAmount receipt) `shouldBe` 90900
          centavos (receiptTotal receipt) `shouldBe` 363600

    it "applies a fixed discount" $ do
      let discount = Discount (AmountOff testMoney) (Manual "regular")
      case mkReceipt testOrderId testReceiptItemList (Just discount) testTime of
        Left err -> expectationFailure (show err)
        Right receipt -> do
          receiptDiscountAmount receipt `shouldBe` testMoney
          centavos (receiptTotal receipt) `shouldBe` 454500 - 6700

    it "rejects a discount larger than the subtotal" $ do
      let items = [expectRight (mkReceiptItem "algo" testMoney 1)]
          discount = Discount (AmountOff testMoney1) (Manual "too much")
      mkReceipt testOrderId items (Just discount) testTime
        `shouldBe` Left
          (ReceiptDiscountError (DiscountExceedsSubtotal testMoney testMoney1))
