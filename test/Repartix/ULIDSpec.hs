module Repartix.ULIDSpec (
  spec,
) where

import Data.Time (UTCTime (..), fromGregorian)
import Protolude
import Test.Hspec

import Repartix.ULID (ulidsDeTest)

spec :: Spec
spec =
  describe "ulidsDeTest" $ do
    it "da los mismos ULIDs, en orden, en cada corrida" $ do
      let inicio = UTCTime (fromGregorian 2026 1 1) 0
      uno <- ulidsDeTest inicio >>= replicateM 3
      otro <- ulidsDeTest inicio >>= replicateM 3
      uno `shouldBe` otro
      zip uno (drop 1 uno) `shouldSatisfy` all (uncurry (<))
