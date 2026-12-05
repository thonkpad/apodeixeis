{-# LANGUAGE OverloadedStrings #-}

module Db.ConnectionTest (spec) where

import Database.PostgreSQL.Simple (Only (..), query_)
import Db.Connection (withConnection, withDbPool)
import Test.Hspec

spec :: Spec
spec =
  it "connects to PostgreSQL and runs a query" $
    withDbPool $ \pool ->
      withConnection pool $ \conn -> do
        result <- query_ conn "SELECT 1" :: IO [Only Int]
        result `shouldBe` [Only 1]
