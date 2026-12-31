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
    -- [section 3.3.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.12)
    --
    -- @
    -- For
    -- example, 11:00 PM:
    --
    --  230000
    -- @
    propertyTypeExampleSpec
      (mkSimpleContentLineValue "230000")
      (TimeFloating $ WholeTimeOfDay 23 00 00)
    -- [section 3.3.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.12)
    --
    -- @
    -- For example, the following represents 07:00 AM UTC:
    --
    -- 070000Z
    -- @
    propertyTypeExampleSpec
      (mkSimpleContentLineValue "070000Z")
      (TimeUTC $ WholeTimeOfDay 07 00 00)
    -- [section 3.3.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.12)
    --
    -- @
    -- Example:  The following represents 8:30 AM in New York in winter,
    --    five hours behind UTC, in each of the three formats:
    --
    --     083000
    --     133000Z
    --     TZID=America/New_York:083000
    -- @
    propertyTypeExampleSpec
      (mkSimpleContentLineValue "083000")
      (TimeFloating $ WholeTimeOfDay 08 30 00)
    propertyTypeExampleSpec
      (mkSimpleContentLineValue "133000Z")
      (TimeUTC $ WholeTimeOfDay 13 30 00)
    propertyTypeExampleSpec
      ( ContentLineValue
          { contentLineValueParams = M.singleton "TZID" ["America/New_York"],
            contentLineValueRaw = "083000"
          }
      )
      (TimeZoned "America/New_York" (WholeTimeOfDay 08 30 00))

    -- [section 3.3.12](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.12)
    --
    -- @
    -- For example,
    -- the following is not valid for a time value:
    --
    --  230000-0800        ;Invalid time format
    -- @
    it "fails to parse this counterexample from the spec" $
      case runConformStrict $ timeP (mkSimpleContentLineValue "230000-0800") of
        Left _ -> pure ()
        Right time -> expectationFailure $ unwords ["Should have failed to parse, but parsed:", show time]
