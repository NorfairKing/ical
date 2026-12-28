{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module ICal.Component.ClassSpec (spec) where

import Conformance
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as M
import ICal.Component.Class
import ICal.ContentLine
import ICal.Property
import Test.Syd

spec :: Spec
spec = do
  describe "optionalPropertyP" $
    it "says why it omits a property that does not parse" $ do
      let value = mkSimpleContentLineValue "a"
      runConformLenient (optionalPropertyP @GeographicPosition (M.singleton "GEO" (value :| [])))
        `shouldBe` Right
          ( Nothing,
            Notes
              { notesFixableErrors = [CalendarParseFixableErrorUnparsablePropertyOmitted (ContentLine "GEO" value) (Left (PropertyParseErrorUnReadableGeographicPosition "a"))],
                notesWarnings = []
              }
          )
  describe "listOfPropertiesP" $
    it "says why it omits a property that does not parse" $ do
      let value = mkSimpleContentLineValue "x.0;Success"
      runConformLenient (listOfPropertiesP @RequestStatus (M.singleton "REQUEST-STATUS" (value :| [])))
        `shouldBe` Right
          ( [],
            Notes
              { notesFixableErrors = [CalendarParseFixableErrorUnparsablePropertyOmitted (ContentLine "REQUEST-STATUS" value) (Left (PropertyParseErrorUnReadableStatusCode "x.0;Success"))],
                notesWarnings = []
              }
          )
