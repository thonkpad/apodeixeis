{-# LANGUAGE OverloadedStrings #-}

module Domain.ProductTest (spec) where

import Data.Either (isLeft, isRight)
import Domain.Money (mkMoneyFromPesos)
import Domain.Product
import Test.Hspec

spec :: Spec
spec = do
  describe "mkProductId" $ do
    it "can't be zero" $ do
      mkProductId 0 `shouldBe` Left (InvalidProductId 0)

    it "can't be negative" $ do
      let neg = (-67)
      mkProductId neg `shouldBe` Left (InvalidProductId neg)

  describe "unProductId" $ do
    it "reverts to raw int" $
      case mkProductId 67 of
        Left err -> expectationFailure (show err)
        Right pid -> unProductId pid `shouldBe` 67

  describe "mkProduct" $ do
    it "creates a valid product" $
      case mkMoneyFromPesos 27 of
        Left err -> expectationFailure (show err)
        Right price ->
          mkProduct 5 "bread" price `shouldSatisfy` isRight

  describe "validateName" $ do
    it "checks for empty strings" $ do
      validateName "" `shouldSatisfy` isLeft

    it "trims extra whitespaces" $ do
      validateName " emily  " `shouldBe` Right "emily"
