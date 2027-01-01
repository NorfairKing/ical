{-# LANGUAGE OverloadedStrings #-}

module ICal.EveryProperty.GenSpec (spec) where

import Conformance.TestUtils
import qualified Data.DList as DList
import Data.List ((\\))
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.Text as T
import ICal
import ICal.EveryProperty.Gen
import Test.QuickCheck
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "specifiedParameters" $ do
    it "has exactly the properties in knownPropertyNames" $
      M.keysSet specifiedParameters `shouldBe` knownPropertyNames

    it "has exactly VALUE and the parameters in knownParameterParsers" $
      -- The parsers do not include VALUE, because it belongs to the value.
      S.unions (M.elems specifiedParameters) `shouldBe` S.insert "VALUE" (M.keysSet knownParameterParsers)

  -- One calendar already has every property, in many components.
  modifyMaxSuccess (`div` 10) $
    describe "genFullCalendar" $ do
      it "generates valid calendars" $
        forAllBlind genFullCalendar shouldBeValid

      it "renders to exactly the specified properties and parameters" $
        forAllBlind genFullCalendar $ \calendar -> do
          let contentLines = DList.toList $ uncurry renderGeneralComponent $ namedComponentB calendar
          let rendered =
                M.fromListWith
                  S.union
                  [ (contentLineName contentLine, M.keysSet (contentLineValueParams (contentLineValue contentLine)))
                  | contentLine <- contentLines
                  ]
          -- Rendering omits CALSCALE, of which the only value is the default.
          let expected = M.insert "X-OTHER" (S.singleton "X-PARAMETER") $ M.delete "CALSCALE" specifiedParameters
          -- Only the properties that differ, because there are many.
          (M.toList expected \\ M.toList rendered, M.toList rendered \\ M.toList expected) `shouldBe` ([], [])

      it "parses strictly to the same calendar after rendering" $
        forAllBlind genFullCalendar $ \calendar -> do
          let rendered = renderVCalendar calendar
          parsed <- shouldConformStrict $ parseVCalendar rendered
          -- The lines that are lost are easier to read than two calendars.
          T.lines rendered \\ T.lines (renderVCalendar parsed) `shouldBe` []
          parsed `shouldBe` calendar
