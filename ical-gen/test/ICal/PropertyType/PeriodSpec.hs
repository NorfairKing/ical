{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module ICal.PropertyType.PeriodSpec (spec) where

import Conformance
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as M
import Data.Time
import ICal.ContentLine
import ICal.Parameter
import ICal.PropertyType.Class
import ICal.PropertyType.Duration
import ICal.PropertyType.Gen
import ICal.PropertyType.Period
import ICal.PropertyType.Time
import ICal.WholeTime
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  genValidSpec @Period
  propertyTypeSpec @Period
  -- [check:tag PropertyTypeParseErrorUnparseablePeriod] Make sure that this still reaches the error.
  propertyTypeRefusesSpec @Period (mkSimpleContentLineValue "19970101T180000Z") (PropertyTypeParseErrorUnparseablePeriod "19970101T180000Z")
  propertyTypeRefusesSpec @Period (mkSimpleContentLineValue "19970101T180000Z/PT0S") (PropertyTypeParseErrorUnparseablePeriod "19970101T180000Z/PT0S")
  genValidSpec @UTCPeriod
  propertyTypeSpec @UTCPeriod
  propertyTypeRefusesSpec @UTCPeriod (mkSimpleContentLineValue "19970101T180000Z") (PropertyTypeParseErrorUnparseablePeriod "19970101T180000Z")
  it "omits the TZID of a period in UTC that is parsed on its own, when parsing leniently" $ do
    let withTimeZone =
          ContentLineValue
            { contentLineValueParams = M.singleton "TZID" (("America/New_York" :| []) :| []),
              contentLineValueRaw = "19970101T180000Z/PT1H"
            }
    let start = WholeUTCTime (fromGregorian 1997 01 01) 64800
    let oneHour = DurationTime (DurTime SignPositive 1 0 0)
    let notes =
          Notes
            { notesFixableErrors = [PropertyTypeFixableErrorParameterOmitted "TZID" ("America/New_York" :| [])],
              notesWarnings = []
            }
    runConformLenient (propertyTypeP withTimeZone) `shouldBe` Right (UTCPeriodStartDuration start oneHour, notes)
    runConformLenient (propertyTypeP withTimeZone) `shouldBe` Right (PeriodUTC (UTCPeriodStartDuration start oneHour), notes)
  genValidSpec @LocalPeriod
  describe "a start that is not before the end" $ do
    propertyTypeRefusesSpec @Period (mkSimpleContentLineValue "19970101T180000Z/19970101T180000Z") (PropertyTypeParseErrorUnparseablePeriod "19970101T180000Z/19970101T180000Z")
    propertyTypeRefusesSpec @Period (mkSimpleContentLineValue "19970101T180000/19970101T180000") (PropertyTypeParseErrorUnparseablePeriod "19970101T180000/19970101T180000")
    propertyTypeRefusesSpec @Period (mkSimpleContentLineValue "19970101T180000/PT0S") (PropertyTypeParseErrorUnparseablePeriod "19970101T180000/PT0S")
  describe "a start and an end in different forms" $ do
    propertyTypeRefusesSpec @Period (mkSimpleContentLineValue "19970101T180000Z/19970102T070000") (PropertyTypeParseErrorUnparseablePeriod "19970101T180000Z/19970102T070000")
    propertyTypeRefusesSpec @Period (mkSimpleContentLineValue "19970101T180000/19970102T070000Z") (PropertyTypeParseErrorUnparseablePeriod "19970101T180000/19970102T070000Z")
  describe "whitespace around the end" $ do
    it "stops strict parsing at the whitespace around a duration" $
      runConformStrict (propertyTypeP @Period (mkSimpleContentLineValue "20200102T100000Z/PT3H "))
        `shouldBe` Left
          ( Right
              Notes
                { notesFixableErrors = [PropertyTypeFixableErrorWhitespaceAroundValue "PT3H "],
                  notesWarnings = []
                }
          )
    it "stops strict parsing at the whitespace around an end" $
      runConformStrict (propertyTypeP @Period (mkSimpleContentLineValue "20200102T100000/20200102T110000 "))
        `shouldBe` Left
          ( Right
              Notes
                { notesFixableErrors = [PropertyTypeFixableErrorWhitespaceAroundValue "20200102T110000 "],
                  notesWarnings = []
                }
          )
  describe "a second 60 that is not a leap second" $ do
    it "stops strict parsing at the second 60 of the start" $
      runConformStrict (propertyTypeP @Period (mkSimpleContentLineValue "20200102T120060Z/PT3H"))
        `shouldBe` Left
          ( Right
              Notes
                { notesFixableErrors = [PropertyTypeFixableErrorNotLeapSecond "20200102T120060Z"],
                  notesWarnings = []
                }
          )
    it "stops strict parsing at the second 60 of the end" $
      runConformStrict (propertyTypeP @Period (mkSimpleContentLineValue "20200102T100000Z/20200102T120060Z"))
        `shouldBe` Left
          ( Right
              Notes
                { notesFixableErrors = [PropertyTypeFixableErrorNotLeapSecond "20200102T120060Z"],
                  notesWarnings = []
                }
          )
  -- [section 3.3.4](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.4)
  --
  -- @
  --     date-fullyear      = 4DIGIT
  -- @
  it "is not valid with an end in a year that four digits cannot write" $
    shouldBeInvalid $
      UTCPeriodStartEnd
        (WholeUTCTime (fromGregorian 2000 1 1) 0)
        (WholeUTCTime (fromGregorian 10000 1 1) 0)
  -- period-start = date-time "/" dur-value
  -- ; period of time consisting of a start and positive duration
  it "is not valid with a zero duration" $
    shouldBeInvalid $
      UTCPeriodStartDuration
        (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1997 01 01) (WholeTimeOfDay 18 00 00)))
        ( DurationWeek
            DurWeek
              { durWeekSign = SignPositive,
                durWeekWeek = 0
              }
        )
  -- From the spec:
  -- [section 3.3.9](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.9)
  --
  -- @
  -- Example:  The period starting at 18:00:00 UTC, on January 1, 1997 and
  --    ending at 07:00:00 UTC on January 2, 1997 would be:
  --
  --     19970101T180000Z/19970102T070000Z
  -- @
  let ex1 =
        PeriodUTC $
          UTCPeriodStartEnd
            (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1997 01 01) (WholeTimeOfDay 18 00 00)))
            (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1997 01 02) (WholeTimeOfDay 07 00 00)))

  propertyTypeExampleSpec
    (mkSimpleContentLineValue "19970101T180000Z/19970102T070000Z")
    ex1
  propertyTypeParseExampleSpec
    ( ContentLineValue
        { contentLineValueParams = M.singleton "VALUE" [["PERIOD"]],
          contentLineValueRaw = "19970101T180000Z/19970102T070000Z"
        }
    )
    ex1

  let fiveAndAHalfHours =
        DurationTime
          DurTime
            { durTimeSign = SignPositive,
              durTimeHour = 5,
              durTimeMinute = 30,
              durTimeSecond = 0
            }
  let ex2 =
        PeriodUTC $
          UTCPeriodStartDuration
            (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1997 01 01) (WholeTimeOfDay 18 00 00)))
            fiveAndAHalfHours
  propertyTypeExampleSpec
    (mkSimpleContentLineValue "19970101T180000Z/PT5H30M")
    ex2
  propertyTypeParseExampleSpec
    ( ContentLineValue
        { contentLineValueParams = M.singleton "VALUE" [["PERIOD"]],
          contentLineValueRaw = "19970101T180000Z/PT5H30M"
        }
    )
    ex2
  -- [section 3.3.9](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.9)
  --
  -- @
  -- The period start at 18:00:00 on January 1, 1997 and lasting 5
  -- hours and 30 minutes would be:
  --
  --  19970101T180000Z/PT5H30M
  --
  -- No additional content value encoding (i.e., BACKSLASH character
  -- encoding, see Section 3.3.11) is defined for this value type.
  -- @
  --
  -- [Erratum 7332](https://www.rfc-editor.org/errata/eid7332)
  --
  -- @
  -- It should say:
  --
  -- The period start at 18:00:00 on January 1, 1997 and lasting 5
  -- hours and 30 minutes would be:
  --
  -- 19970101T180000/PT5H30M
  -- @
  let localStart = WholeLocalTime (fromGregorian 1997 01 01) (WholeTimeOfDay 18 00 00)
  let localEnd = WholeLocalTime (fromGregorian 1997 01 02) (WholeTimeOfDay 07 00 00)
  propertyTypeExampleSpec
    (mkSimpleContentLineValue "19970101T180000/PT5H30M")
    (PeriodFloating (LocalPeriodStartDuration localStart fiveAndAHalfHours))
  propertyTypeExampleSpec
    (mkSimpleContentLineValue "19970101T180000/19970102T070000")
    (PeriodFloating (LocalPeriodStartEnd localStart localEnd))
  let inNewYork :: ContentLineValue -> ContentLineValue
      inNewYork = insertParam (TimeZoneIdentifierParam "America/New_York")
  propertyTypeExampleSpec
    (inNewYork (mkSimpleContentLineValue "19970101T180000/PT5H30M"))
    (PeriodZoned "America/New_York" (LocalPeriodStartDuration localStart fiveAndAHalfHours))
  propertyTypeExampleSpec
    (inNewYork (mkSimpleContentLineValue "19970101T180000/19970102T070000"))
    (PeriodZoned "America/New_York" (LocalPeriodStartEnd localStart localEnd))

  describe "isUTCPeriod" $ do
    it "is true for a period in UTC" $
      isUTCPeriod ex1 `shouldBe` True
    it "is false for a floating period" $
      isUTCPeriod (PeriodFloating (LocalPeriodStartEnd localStart localEnd)) `shouldBe` False
    it "is false for a period in a time zone" $
      isUTCPeriod (PeriodZoned "America/New_York" (LocalPeriodStartEnd localStart localEnd)) `shouldBe` False

  describe "periodTimesInTimeZones" $ do
    it "gives the start and the end of a period in a time zone" $
      periodTimesInTimeZones (PeriodZoned "A" (LocalPeriodStartEnd localStart localEnd))
        `shouldBe` [TimeInTimeZoneDateTime "A" localStart, TimeInTimeZoneDateTime "A" localEnd]
    it "gives the start of a period with a duration in a time zone" $
      periodTimesInTimeZones (PeriodZoned "A" (LocalPeriodStartDuration localStart fiveAndAHalfHours))
        `shouldBe` [TimeInTimeZoneDateTime "A" localStart]
    it "gives nothing for a floating period" $
      periodTimesInTimeZones (PeriodFloating (LocalPeriodStartEnd localStart localEnd)) `shouldBe` []
    it "gives nothing for a period in UTC" $
      periodTimesInTimeZones ex1 `shouldBe` []
