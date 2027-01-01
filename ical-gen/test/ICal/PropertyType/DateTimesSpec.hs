{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module ICal.PropertyType.DateTimesSpec (spec) where

import Conformance
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as M
import Data.Set.NonEmpty (NESet)
import qualified Data.Set.NonEmpty as NES
import Data.Time (fromGregorian)
import Data.Void
import ICal.ContentLine
import ICal.PropertyType.Class
import ICal.PropertyType.DateTime
import ICal.PropertyType.DateTimes
import ICal.PropertyType.Gen
import ICal.WholeTime
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "DateTimes" $ do
    genValidSpec @DateTimes
    propertyTypeSpec @DateTimes
    propertyTypeRefusesSpec @DateTimes
      ContentLineValue
        { contentLineValueParams = M.singleton "TZID" (pure (pure "America/New_York")),
          contentLineValueRaw = "20200101"
        }
      (PropertyTypeParseErrorTimeStr "%0Y%m%dT%H%M%S" "20200101")
    propertyTypeRefusesSpec @DateTimes
      ContentLineValue
        { contentLineValueParams = M.singleton "TZID" (pure (pure "America/New_York")),
          contentLineValueRaw = "20200101T000000Z,20200102T000000"
        }
      (PropertyTypeParseErrorTimeStr "%0Y%m%dT%H%M%S" "20200101T000000Z")
    propertyTypeRefusesSpec @DateTimes
      ContentLineValue
        { contentLineValueParams = M.singleton "TZID" (pure (pure "America/New_York")),
          contentLineValueRaw = "20200101T000000,20200102T000000Z"
        }
      (PropertyTypeParseErrorTimeStr "%0Y%m%dT%H%M%SZ" "20200101T000000")
    -- [check:tag PropertyTypeParseErrorEmptyList] Make sure that this still reaches the error.
    propertyTypeRefusesSpec @DateTimes (mkSimpleContentLineValue "") PropertyTypeParseErrorEmptyList

  describe "parseDateTimesUTC" $ do
    it "refuses an empty list" $
      runConformStrict (parseDateTimesUTC "" :: Conform PropertyTypeParseError PropertyTypeFixableError Void (NESet WholeUTCTime))
        `shouldBe` Left (Left PropertyTypeParseErrorEmptyList)
    it "repairs only the values with a second 60 that is not a leap second, when parsing leniently" $
      runConformLenient (parseDateTimesUTC "20200101T120060Z,20200101T235960Z,20200102T000000Z" :: Conform PropertyTypeParseError PropertyTypeFixableError Void (NESet WholeUTCTime))
        `shouldBe` Right
          ( NES.fromList
              ( WholeUTCTime (fromGregorian 2020 01 01) 43259
                  :| [ WholeUTCTime (fromGregorian 2020 01 01) 86400,
                       WholeUTCTime (fromGregorian 2020 01 02) 0
                     ]
              ),
            Notes
              { notesFixableErrors = [PropertyTypeFixableErrorNotLeapSecond "20200101T120060Z"],
                notesWarnings = []
              }
          )

  describe "dateTimeP" $ do
    it "can parse any single datetime as a datetimes set of one element" $
      forAllValid $ \dateTime ->
        let clv = propertyTypeB (dateTime :: DateTime)
         in case runConformStrict (propertyTypeP clv) of
              Left err -> expectationFailure (show err)
              Right dateTimes -> shouldBeValid (dateTimes :: DateTimes)
