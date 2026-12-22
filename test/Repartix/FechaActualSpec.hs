module Repartix.FechaActualSpec (
  spec,
) where

import Data.Time (UTCTime (..), addUTCTime, fromGregorian)
import Protolude
import Test.Hspec

import Repartix.FechaActual (fechasDeTest)

spec :: Spec
spec =
  describe "fechasDeTest" $
    it "avanza un segundo cada vez que se le pide la fecha" $ do
      let inicio = UTCTime (fromGregorian 2026 1 1) 0
      fechas <- fechasDeTest inicio >>= replicateM 3
      fechas `shouldBe` [inicio, addUTCTime 1 inicio, addUTCTime 2 inicio]
