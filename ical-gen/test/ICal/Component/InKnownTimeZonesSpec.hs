{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}

module ICal.Component.InKnownTimeZonesSpec (spec) where

import Conformance
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Time (fromGregorian)
import ICal
import ICal.Component.Gen ()
import ICal.Component.InKnownTimeZones
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  let knownAtOffset :: UTCOffset -> TimeZone
      knownAtOffset offset =
        let observance =
              makeObservance
                (WholeLocalTime (fromGregorian 1970 1 1) wholeMidnight)
                (TimeZoneOffsetFrom offset)
                (TimeZoneOffsetTo offset)
         in makeTimeZone (TimeZoneIdentifier "Known") [TimeZoneObservanceStandard (Standard observance)]
  describe "otherPropertiesInKnownTimeZonesP" $
    it "makes only the values in a time zone without a VTIMEZONE floating" $ do
      let time = WholeTimeOfDay 10 0 0
      let localTime = WholeLocalTime (fromGregorian 2020 1 2) time
      let property value =
            OtherProperty
              { otherPropertyValue = value,
                otherPropertyParameters = M.empty
              }
      let dateTimes zoned = property (OtherPropertyValueDateTime zoned)
      let localPeriod = LocalPeriodStartDuration localTime (DurationWeek (DurWeek SignPositive 1))
      let period zoned = property (OtherPropertyValuePeriod zoned)
      let times zoned = property (OtherPropertyValueTime zoned)
      runConformLenient
        ( otherPropertiesInKnownTimeZonesP
            [knownAtOffset (UTCOffset 0)]
            ( M.fromList
                [ ("X-DATE-TIME", dateTimes (DateTimeZoned "Known" localTime) :| [dateTimes (DateTimeZoned "One" localTime)]),
                  ("X-PERIOD", period (PeriodZoned "Known" localPeriod) :| [period (PeriodZoned "Three" localPeriod)]),
                  ("X-TIME", times (TimeZoned "Known" time) :| [times (TimeZoned "Two" time)])
                ]
            )
        )
        `shouldBe` Right
          ( M.fromList
              [ ("X-DATE-TIME", dateTimes (DateTimeZoned "Known" localTime) :| [dateTimes (DateTimeFloating localTime)]),
                ("X-PERIOD", period (PeriodZoned "Known" localPeriod) :| [period (PeriodFloating localPeriod)]),
                ("X-TIME", times (TimeZoned "Known" time) :| [times (TimeFloating time)])
              ],
            Notes
              { notesFixableErrors =
                  [ CalendarParseFixableErrorTimeZoneIdentifierWithoutTimeZone "One",
                    CalendarParseFixableErrorTimeZoneIdentifierWithoutTimeZone "Three",
                    CalendarParseFixableErrorTimeZoneIdentifierWithoutTimeZone "Two"
                  ],
                notesWarnings = []
              }
          )

  describe "dateTimeInKnownTimeZonesP" $ do
    let timeZone = knownAtOffset (UTCOffset (-18000))
    let at = DateTimeZoned "Known" . WholeLocalTime (fromGregorian 2020 1 1)
    it "keeps a second 60 that is a leap second at an offset of the time zone" $
      runConformLenient (dateTimeInKnownTimeZonesP [timeZone] (at (WholeTimeOfDay 18 59 60)))
        `shouldBe` Right (at (WholeTimeOfDay 18 59 60), mempty)
    it "reads any other second 60 as the second 59" $
      runConformLenient (dateTimeInKnownTimeZonesP [timeZone] (at (WholeTimeOfDay 23 59 60)))
        `shouldBe` Right
          ( at (WholeTimeOfDay 23 59 59),
            Notes
              { notesFixableErrors = [CalendarParseFixableErrorNotLeapSecond "Known" (WholeLocalTime (fromGregorian 2020 1 1) (WholeTimeOfDay 23 59 60))],
                notesWarnings = []
              }
          )
    it "keeps a floating second 60, which has no offset" $ do
      let dateTime = DateTimeFloating (WholeLocalTime (fromGregorian 2020 1 1) (WholeTimeOfDay 12 0 60))
      runConformLenient (dateTimeInKnownTimeZonesP [timeZone] dateTime) `shouldBe` Right (dateTime, mempty)

  describe "timeZoneAllowsLocalTime" $
    it "allows a second 60 at 23:59:60 in UTC at any of the offsets" $ do
      let observance =
            makeObservance
              (WholeLocalTime (fromGregorian 2020 1 1) wholeMidnight)
              (TimeZoneOffsetFrom (UTCOffset (-14400)))
              (TimeZoneOffsetTo (UTCOffset (-18000)))
      let timeZone = makeTimeZone (TimeZoneIdentifier "America/New_York") [TimeZoneObservanceStandard (Standard observance)]
      [hour | hour <- [0 .. 23], timeZoneAllowsLocalTime timeZone (WholeLocalTime (fromGregorian 2020 6 30) (WholeTimeOfDay hour 59 60))]
        `shouldBe` [18, 19]

  -- Only few components have a time zone in one field that is in no other field,
  -- and only those show that each field counts.
  modifyMaxSuccess (* 5) $ do
    describe "alarmTimesInTimeZones" $
      it "collects exactly the time zones that parsing reports when the calendar has no VTIMEZONE" $
        forAllValid $ \alarm ->
          fmap
            (\(_, notes) -> S.fromList [tzid | CalendarParseFixableErrorTimeZoneIdentifierWithoutTimeZone tzid <- notesFixableErrors notes])
            (runConformLenient (alarmInKnownTimeZonesP [] alarm))
            `shouldBe` Right (S.map timeInTimeZoneIdentifierParam (alarmTimesInTimeZones alarm))

    describe "eventTimesInTimeZones" $
      it "collects exactly the time zones that parsing reports when the calendar has no VTIMEZONE" $
        forAllValid $ \event ->
          fmap
            (\(_, notes) -> S.fromList [tzid | CalendarParseFixableErrorTimeZoneIdentifierWithoutTimeZone tzid <- notesFixableErrors notes])
            (runConformLenient (eventInKnownTimeZonesP [] event))
            `shouldBe` Right (S.map timeInTimeZoneIdentifierParam (eventTimesInTimeZones event))

    describe "todoTimesInTimeZones" $
      it "collects exactly the time zones that parsing reports when the calendar has no VTIMEZONE" $
        forAllValid $ \todo ->
          fmap
            (\(_, notes) -> S.fromList [tzid | CalendarParseFixableErrorTimeZoneIdentifierWithoutTimeZone tzid <- notesFixableErrors notes])
            (runConformLenient (todoInKnownTimeZonesP [] todo))
            `shouldBe` Right (S.map timeInTimeZoneIdentifierParam (todoTimesInTimeZones todo))

    describe "journalTimesInTimeZones" $
      it "collects exactly the time zones that parsing reports when the calendar has no VTIMEZONE" $
        forAllValid $ \journal ->
          fmap
            (\(_, notes) -> S.fromList [tzid | CalendarParseFixableErrorTimeZoneIdentifierWithoutTimeZone tzid <- notesFixableErrors notes])
            (runConformLenient (journalInKnownTimeZonesP [] journal))
            `shouldBe` Right (S.map timeInTimeZoneIdentifierParam (journalTimesInTimeZones journal))

    describe "freeBusyTimesInTimeZones" $
      it "collects exactly the time zones that parsing reports when the calendar has no VTIMEZONE" $
        forAllValid $ \freeBusy ->
          fmap
            (\(_, notes) -> S.fromList [tzid | CalendarParseFixableErrorTimeZoneIdentifierWithoutTimeZone tzid <- notesFixableErrors notes])
            (runConformLenient (freeBusyInKnownTimeZonesP [] freeBusy))
            `shouldBe` Right (S.map timeInTimeZoneIdentifierParam (freeBusyTimesInTimeZones freeBusy))

    describe "timeZoneTimesInTimeZones" $
      it "collects exactly the time zones that parsing reports when the calendar has no VTIMEZONE" $
        forAllValid $ \timeZone ->
          fmap
            (\(_, notes) -> S.fromList [tzid | CalendarParseFixableErrorTimeZoneIdentifierWithoutTimeZone tzid <- notesFixableErrors notes])
            (runConformLenient (timeZoneInKnownTimeZonesP [] timeZone))
            `shouldBe` Right (S.map timeInTimeZoneIdentifierParam (timeZoneTimesInTimeZones timeZone))

    describe "calendarTimeZoneIdentifierParams" $
      it "collects exactly the time zones of the parts of a calendar" $
        forAllValid $ \calendar ->
          fmap
            (\(_, notes) -> S.fromList [tzid | CalendarParseFixableErrorTimeZoneIdentifierWithoutTimeZone tzid <- notesFixableErrors notes])
            ( runConformLenient $ do
                mapM_ (eventInKnownTimeZonesP []) (calendarEvents calendar)
                mapM_ (todoInKnownTimeZonesP []) (calendarTodos calendar)
                mapM_ (journalInKnownTimeZonesP []) (calendarJournals calendar)
                mapM_ (freeBusyInKnownTimeZonesP []) (calendarFreeBusys calendar)
                mapM_ (timeZoneInKnownTimeZonesP []) (calendarTimeZones calendar)
                otherPropertiesInKnownTimeZonesP [] (calendarOtherProperties calendar)
            )
            `shouldBe` Right (calendarTimeZoneIdentifierParams calendar)
