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
  describe "otherPropertiesInKnownTimeZonesP" $
    it "makes only the values in a time zone without a VTIMEZONE floating, and reports that once per property" $ do
      let time = WholeTimeOfDay 10 0 0
      let localTime = WholeLocalTime (fromGregorian 2020 1 2) time
      let property value =
            OtherProperty
              { otherPropertyValue = value,
                otherPropertyParameters = M.empty
              }
      let dateTimes zoned = property (OtherPropertyValueDateTime (zoned :| [zoned]))
      let localPeriod = LocalPeriodStartDuration localTime (DurationWeek (DurWeek SignPositive 1))
      let periods zoned = property (OtherPropertyValuePeriod (zoned :| [zoned]))
      let times zoned = property (OtherPropertyValueTime (zoned :| [zoned]))
      runConformLenient
        ( otherPropertiesInKnownTimeZonesP
            [TimeZoneIdentifier "Known"]
            ( M.fromList
                [ ("X-DATE-TIME", dateTimes (DateTimeZoned "Known" localTime) :| [dateTimes (DateTimeZoned "One" localTime)]),
                  ("X-PERIOD", periods (PeriodZoned "Known" localPeriod) :| [periods (PeriodZoned "Three" localPeriod)]),
                  ("X-TIME", times (TimeZoned "Known" time) :| [times (TimeZoned "Two" time)])
                ]
            )
        )
        `shouldBe` Right
          ( M.fromList
              [ ("X-DATE-TIME", dateTimes (DateTimeZoned "Known" localTime) :| [dateTimes (DateTimeFloating localTime)]),
                ("X-PERIOD", periods (PeriodZoned "Known" localPeriod) :| [periods (PeriodFloating localPeriod)]),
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

  -- Only few components have a time zone in one field that is in no other field,
  -- and only those show that each field counts.
  modifyMaxSuccess (* 5) $ do
    describe "alarmTimeZoneIdentifierParams" $
      it "collects exactly the time zones that parsing reports when the calendar has no VTIMEZONE" $
        forAllValid $ \alarm ->
          fmap
            (\(_, notes) -> S.fromList [tzid | CalendarParseFixableErrorTimeZoneIdentifierWithoutTimeZone tzid <- notesFixableErrors notes])
            (runConformLenient (alarmInKnownTimeZonesP [] alarm))
            `shouldBe` Right (alarmTimeZoneIdentifierParams alarm)

    describe "eventTimeZoneIdentifierParams" $
      it "collects exactly the time zones that parsing reports when the calendar has no VTIMEZONE" $
        forAllValid $ \event ->
          fmap
            (\(_, notes) -> S.fromList [tzid | CalendarParseFixableErrorTimeZoneIdentifierWithoutTimeZone tzid <- notesFixableErrors notes])
            (runConformLenient (eventInKnownTimeZonesP [] event))
            `shouldBe` Right (eventTimeZoneIdentifierParams event)

    describe "todoTimeZoneIdentifierParams" $
      it "collects exactly the time zones that parsing reports when the calendar has no VTIMEZONE" $
        forAllValid $ \todo ->
          fmap
            (\(_, notes) -> S.fromList [tzid | CalendarParseFixableErrorTimeZoneIdentifierWithoutTimeZone tzid <- notesFixableErrors notes])
            (runConformLenient (todoInKnownTimeZonesP [] todo))
            `shouldBe` Right (todoTimeZoneIdentifierParams todo)

    describe "journalTimeZoneIdentifierParams" $
      it "collects exactly the time zones that parsing reports when the calendar has no VTIMEZONE" $
        forAllValid $ \journal ->
          fmap
            (\(_, notes) -> S.fromList [tzid | CalendarParseFixableErrorTimeZoneIdentifierWithoutTimeZone tzid <- notesFixableErrors notes])
            (runConformLenient (journalInKnownTimeZonesP [] journal))
            `shouldBe` Right (journalTimeZoneIdentifierParams journal)

    describe "freeBusyTimeZoneIdentifierParams" $
      it "collects exactly the time zones that parsing reports when the calendar has no VTIMEZONE" $
        forAllValid $ \freeBusy ->
          fmap
            (\(_, notes) -> S.fromList [tzid | CalendarParseFixableErrorTimeZoneIdentifierWithoutTimeZone tzid <- notesFixableErrors notes])
            (runConformLenient (freeBusyInKnownTimeZonesP [] freeBusy))
            `shouldBe` Right (freeBusyTimeZoneIdentifierParams freeBusy)

    describe "timeZoneTimeZoneIdentifierParams" $
      it "collects exactly the time zones that parsing reports when the calendar has no VTIMEZONE" $
        forAllValid $ \timeZone ->
          fmap
            (\(_, notes) -> S.fromList [tzid | CalendarParseFixableErrorTimeZoneIdentifierWithoutTimeZone tzid <- notesFixableErrors notes])
            (runConformLenient (timeZoneInKnownTimeZonesP [] timeZone))
            `shouldBe` Right (timeZoneTimeZoneIdentifierParams timeZone)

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
