{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module ICal.Interop.AvoidSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Time as Time
import ICal
import ICal.Component.Gen (withTimeZonesFor)
import ICal.Gen ()
import ICal.Interop.Avoid
import Test.QuickCheck (forAll)
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "withoutYearZero" $ do
    it "moves a day in the year 0 to the first day of the year 1" $
      withoutYearZero (Date (Time.fromGregorian 0 12 31)) `shouldBe` Date (Time.fromGregorian 1 1 1)

    it "keeps the time of a date-time" $
      withoutYearZero (DateTimeUTC (WholeUTCTime (Time.fromGregorian 0 1 1) 3600))
        `shouldBe` DateTimeUTC (WholeUTCTime (Time.fromGregorian 1 1 1) 3600)

    it "keeps a period that no longer ends after its start valid" $
      withoutYearZero
        ( UTCPeriodStartEnd
            (WholeUTCTime (Time.fromGregorian 0 1 1) 3600)
            (WholeUTCTime (Time.fromGregorian 0 1 2) 0)
        )
        `shouldBe` UTCPeriodStartDuration
          (WholeUTCTime (Time.fromGregorian 1 1 1) 3600)
          ( DurationTime
              DurTime
                { durTimeSign = SignPositive,
                  durTimeHour = 0,
                  durTimeMinute = 0,
                  durTimeSecond = 1
                }
          )

    it "keeps a local period that no longer ends after its start valid" $
      withoutYearZero
        ( LocalPeriodStartEnd
            (WholeLocalTime (Time.fromGregorian 0 1 1) (WholeTimeOfDay 1 0 0))
            (WholeLocalTime (Time.fromGregorian 0 1 2) wholeMidnight)
        )
        `shouldBe` LocalPeriodStartDuration
          (WholeLocalTime (Time.fromGregorian 1 1 1) (WholeTimeOfDay 1 0 0))
          ( DurationTime
              DurTime
                { durTimeSign = SignPositive,
                  durTimeHour = 0,
                  durTimeMinute = 0,
                  durTimeSecond = 1
                }
          )

    it "produces valid calendars" $
      producesValid (withoutYearZero @Calendar)

  describe "withoutGregorianCutover" $ do
    it "keeps the last day before the cutover" $
      withoutGregorianCutover (Date (Time.fromGregorian 1582 10 4)) `shouldBe` Date (Time.fromGregorian 1582 10 4)

    it "moves a skipped day to the first day after the cutover" $
      withoutGregorianCutover (Date (Time.fromGregorian 1582 10 5)) `shouldBe` Date (Time.fromGregorian 1582 10 15)

    it "produces valid calendars" $
      producesValid (withoutGregorianCutover @Calendar)

  describe "withPlainTimeZoneIdentifiers" $ do
    let start = WholeLocalTime (Time.fromGregorian 2020 1 1) (WholeTimeOfDay 0 0 0)
    let withTimeZone identifier param =
          (makeCalendar (ProductIdentifier "x"))
            { calendarTimeZones =
                [ makeTimeZone
                    (TimeZoneIdentifier identifier)
                    (S.singleton (TimeZoneObservanceStandard (Standard (makeObservance start (TimeZoneOffsetFrom (UTCOffset 0)) (TimeZoneOffsetTo (UTCOffset 0))))))
                ],
              calendarEvents =
                [ (makeEvent (UID "0") (DateTimeStamp (WholeUTCTime (Time.fromGregorian 2020 1 1) 0)))
                    { eventDateTimeStart = Just (DateTimeStartDateTime (DateTimeZoned (TimeZoneIdentifierParam (ParamValueUnquoted param)) start))
                    }
                ]
            }

    it "keeps a parameter value that differs in case referring to its time zone" $
      withPlainTimeZoneIdentifiers (T.all (/= '^')) (withTimeZone "a^b" "A^B")
        `shouldBe` withTimeZone "tz1" "tz1"

    it "keeps an identifier and what refers to it as they are" $
      withPlainTimeZoneIdentifiers (T.all (/= '^')) (withTimeZone "ab" "AB")
        `shouldBe` withTimeZone "ab" "AB"

    it "replaces an identifier when a parameter value that refers to it cannot be kept" $
      withPlainTimeZoneIdentifiers (T.all (/= 'B')) (withTimeZone "ab" "AB")
        `shouldBe` withTimeZone "tz1" "tz1"

    it "does not replace an identifier by one that another time zone has" $ do
      let timeZonesOf identifier = calendarTimeZones (withTimeZone identifier "x")
      let withTimeZones identifiers = (makeCalendar (ProductIdentifier "x")) {calendarTimeZones = concatMap timeZonesOf identifiers}
      withPlainTimeZoneIdentifiers (T.all (/= '^')) (withTimeZones ["TZ1", "^"])
        `shouldBe` withTimeZones ["TZ1", "tz2"]

    it "produces valid calendars" $
      forAllValid $ \generated ->
        forAll (withTimeZonesFor generated) $ \calendar ->
          shouldBeValid (withPlainTimeZoneIdentifiers (const False) calendar)

  describe "mapReferencedTimeZones" $
    it "changes a time zone that a quoted parameter value refers to, and no other" $ do
      let start = WholeLocalTime (Time.fromGregorian 2020 1 1) (WholeTimeOfDay 0 0 0)
      let timeZone identifier =
            makeTimeZone
              (TimeZoneIdentifier identifier)
              (S.singleton (TimeZoneObservanceStandard (Standard (makeObservance start (TimeZoneOffsetFrom (UTCOffset 0)) (TimeZoneOffsetTo (UTCOffset 0))))))
      let withTimeZones timeZones =
            (makeCalendar (ProductIdentifier "x"))
              { calendarTimeZones = timeZones,
                calendarEvents =
                  [ (makeEvent (UID "0") (DateTimeStamp (WholeUTCTime (Time.fromGregorian 2020 1 1) 0)))
                      { eventDateTimeStart = Just (DateTimeStartDateTime (DateTimeZoned (TimeZoneIdentifierParam (ParamValueQuoted "a")) start))
                      }
                  ]
              }
      let change tz = tz {timeZoneURL = Just (TimeZoneURL "https://example.com")}
      mapReferencedTimeZones change (withTimeZones [timeZone "a", timeZone "b"])
        `shouldBe` withTimeZones [change (timeZone "a"), timeZone "b"]

  describe "withoutBackslashesBeforeSeparators" $
    it "removes the backslashes that a separator follows" $ do
      withoutBackslashesBeforeSeparators
        ( (makeCalendar (ProductIdentifier "x"))
            { calendarCategories = S.singleton (makeCategories ("a\\\\" :| ["b\\"]))
            }
        )
        `shouldBe` (makeCalendar (ProductIdentifier "x"))
          { calendarCategories = S.singleton (makeCategories ("a" :| ["b\\"]))
          }

  describe "withoutWholeDaysOfHours" $ do
    let hours h =
          DurationTime
            DurTime
              { durTimeSign = SignPositive,
                durTimeHour = h,
                durTimeMinute = 0,
                durTimeSecond = 0
              }
    it "drops whole days of hours" $
      withoutWholeDaysOfHours (hours 25) `shouldBe` hours 1

    it "keeps a duration of exactly one day of hours positive" $
      withoutWholeDaysOfHours (hours 24) `shouldBe` hours 1

    it "keeps a zero duration" $
      withoutWholeDaysOfHours (hours 0) `shouldBe` hours 0
