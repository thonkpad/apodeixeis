module Domain.IdTest (spec) where

import Domain.Id.Internal
import Test.Hspec

-- Ids are labelled with the type they identify; '()' stands in for any
-- entity here.
mkUnitId :: Int -> Either IdError (Id ())
mkUnitId = mkId

spec :: Spec
spec = do
  describe "mkId" $ do
    it "accepts a positive value" $
      fmap unId (mkUnitId 1) `shouldBe` Right 1

    it "rejects zero" $
      mkUnitId 0 `shouldBe` Left (NonPositiveId 0)

    it "rejects negative values" $
      mkUnitId (-5) `shouldBe` Left (NonPositiveId (-5))

  describe "unId" $
    it "returns the raw value" $
      fmap unId (mkUnitId 67) `shouldBe` Right 67
