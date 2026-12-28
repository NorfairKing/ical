{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module ICal.PropertyType.TimeSpec (spec) where

import Conformance
import qualified Data.Map.Strict as M
import ICal.ContentLine
import ICal.PropertyType.Gen
import ICal.PropertyType.Time
import ICal.WholeTime
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "Time" $ do
    genValidSpec @Time
    propertyTypeSpec @Time

  describe "timeP" $ do
    propertyTypeExampleSpec
      (mkSimpleContentLineValue "230000")
      (TimeFloating $ WholeTimeOfDay 23 00 00)
    propertyTypeExampleSpec
      (mkSimpleContentLineValue "070000Z")
      (TimeUTC $ WholeTimeOfDay 07 00 00)
    propertyTypeExampleSpec
      ( ContentLineValue
          { contentLineValueParams = M.singleton "TZID" ["America/New_York"],
            contentLineValueRaw = "083000"
          }
      )
      (TimeZoned "America/New_York" (WholeTimeOfDay 08 30 00))

    it "fails to parse this counterexample from the spec" $
      case runConformStrict $ timeP (mkSimpleContentLineValue "230000-0800") of
        Left _ -> pure ()
        Right time -> expectationFailure $ unwords ["Should have failed to parse, but parsed:", show time]
