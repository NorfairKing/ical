{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module ICal.PropertyType.DateTimesSpec (spec) where

import Conformance
import Control.Monad
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as M
import qualified Data.Set.NonEmpty as NES
import Data.Time (fromGregorian)
import ICal.ContentLine
import ICal.Parameter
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
    -- [check:tag PropertyTypeFixableErrorUTCValueOmitted] Make sure that this still reaches the error.
    it "omits the values in UTC, and not the TZID, from a list with values in a time zone, when parsing leniently" $
      runConformLenient
        ( dateTimesP
            ContentLineValue
              { contentLineValueParams = M.singleton "TZID" (pure (pure "America/New_York")),
                contentLineValueRaw = "20200102T000000Z,20200101T000000,20200103T000000z"
              }
        )
        `shouldBe` Right
          ( DateTimes (NES.singleton (DateTimeZoned "America/New_York" (WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 0 0 0)))),
            Notes
              { notesFixableErrors =
                  [ PropertyTypeFixableErrorUTCValueOmitted "20200102T000000Z",
                    PropertyTypeFixableErrorUTCValueOmitted "20200103T000000Z"
                  ],
                notesWarnings = []
              }
          )
    -- [check:tag PropertyTypeParseErrorEmptyList] Make sure that this still reaches the error.
    propertyTypeRefusesSpec @DateTimes (mkSimpleContentLineValue "") PropertyTypeParseErrorEmptyList

    let localTime = WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 0 0 0)
    let utcTime = WholeUTCTime (fromGregorian 2020 01 01) 0
    it "parses a floating date-time and one in UTC in one list, in any order" $
      forM_ ["20200101T000000,20200101T000000Z", "20200101T000000Z,20200101T000000"] $ \raw ->
        runConformStrict (dateTimesP (mkSimpleContentLineValue raw))
          `shouldBe` Right (DateTimes (NES.fromList (DateTimeFloating localTime :| [DateTimeUTC utcTime])))
    it "renders a floating date-time and one in UTC in one list" $
      dateTimesB (DateTimes (NES.fromList (DateTimeFloating localTime :| [DateTimeUTC utcTime])))
        `shouldBe` mkSimpleContentLineValue "20200101T000000,20200101T000000Z"
    it "is not valid with date-times in two time zones" $
      shouldBeInvalid (DateTimes (NES.fromList (DateTimeZoned "A" localTime :| [DateTimeZoned "B" localTime])))
    it "is not valid with a TZID for only some of the date-times" $ do
      shouldBeInvalid (DateTimes (NES.fromList (DateTimeZoned "A" localTime :| [DateTimeUTC utcTime])))
      shouldBeInvalid (DateTimes (NES.fromList (DateTimeZoned "A" localTime :| [DateTimeFloating localTime])))
    it "repairs only the values with a second 60 that is not a leap second, when parsing leniently" $
      runConformLenient (dateTimesP (mkSimpleContentLineValue "20200101T120060Z,20200101T235960Z,20200102T000000Z,20200102T000000"))
        `shouldBe` Right
          ( DateTimes
              ( NES.fromList
                  ( DateTimeUTC (WholeUTCTime (fromGregorian 2020 01 01) 43259)
                      :| [ DateTimeUTC (WholeUTCTime (fromGregorian 2020 01 01) 86400),
                           DateTimeUTC (WholeUTCTime (fromGregorian 2020 01 02) 0),
                           DateTimeFloating (WholeLocalTime (fromGregorian 2020 01 02) (WholeTimeOfDay 0 0 0))
                         ]
                  )
              ),
            Notes
              { notesFixableErrors = [PropertyTypeFixableErrorNotLeapSecond "20200101T120060Z"],
                notesWarnings = []
              }
          )
    it "applies a TZID that occurs twice to the whole list" $
      runConformStrict
        ( dateTimesP
            ContentLineValue
              { contentLineValueParams = M.singleton "TZID" (pure "A" :| [pure "A"]),
                contentLineValueRaw = "20200101T000000,20200101T000001"
              }
        )
        `shouldBe` Right (DateTimes (NES.fromList (DateTimeZoned "A" localTime :| [DateTimeZoned "A" (WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 0 0 1))])))
    it "reports a TZID that contradicts itself once for the whole list" $
      runConformLenient
        ( dateTimesP
            ContentLineValue
              { contentLineValueParams = M.singleton "TZID" (pure "A" :| [pure "B"]),
                contentLineValueRaw = "20200101T000000,20200101T000001"
              }
        )
        `shouldBe` Right
          ( DateTimes (NES.fromList (DateTimeZoned "B" localTime :| [DateTimeZoned "B" (WholeLocalTime (fromGregorian 2020 01 01) (WholeTimeOfDay 0 0 1))])),
            Notes
              { notesFixableErrors = [PropertyTypeFixableErrorParameter (ParameterParseFixableErrorConflictingOccurrences "TZID" (pure "A" :| [pure "B"]))],
                notesWarnings = []
              }
          )
    it "omits the TZID of a list in UTC once, when parsing leniently" $
      runConformLenient
        ( dateTimesP
            ContentLineValue
              { contentLineValueParams = M.singleton "TZID" (pure (pure "America/New_York")),
                contentLineValueRaw = "20200101T000000Z,20200101T000001Z"
              }
        )
        `shouldBe` Right
          ( DateTimes (NES.fromList (DateTimeUTC utcTime :| [DateTimeUTC (WholeUTCTime (fromGregorian 2020 01 01) 1)])),
            Notes
              { notesFixableErrors = [PropertyTypeFixableErrorParameterOmitted "TZID" (pure "America/New_York")],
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
