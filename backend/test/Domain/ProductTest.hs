{-# LANGUAGE OverloadedStrings #-}

module Domain.ProductTest (spec) where

import Data.Either (isLeft)
import Domain.Money (Money, mkMoneyFromPesos)
import Domain.Product
import Test.Hspec

expectRight :: (Show e) => Either e a -> a
expectRight = either (error . ("Invalid test fixture: " ++) . show) id

testPrice :: Money
testPrice = expectRight (mkMoneyFromPesos 27)

spec :: Spec
spec = do
  describe "mkProduct" $ do
    it "creates a product with a trimmed name and the given price" $ do
      let prod = expectRight (mkProduct "  bread " testPrice)
      productName prod `shouldBe` "bread"
      productPrice prod `shouldBe` testPrice

    it "rejects an empty name" $
      mkProduct "   " testPrice `shouldBe` Left EmptyProductName

  describe "validateName" $ do
    it "checks for empty strings" $ do
      validateName "" `shouldSatisfy` isLeft

    it "trims extra whitespaces" $ do
      validateName " emily  " `shouldBe` Right "emily"
