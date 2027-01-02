{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module ICal.Component.TimeZoneSpec (spec) where

import Conformance
import Conformance.TestUtils
import qualified Data.ByteString as SB
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.Set.NonEmpty as NES
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (DayOfWeek (..), fromGregorian)
import ICal
import ICal.Component.Gen
import ICal.PropertyType.Gen (genLocalTimeAtOneOf)
import Path
import Test.QuickCheck (forAll)
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "Observance" $ do
    genValidSpec @Observance
    -- "RDATE" in this usage MUST be specified as a date with local time value
    it "is not valid with an RDATE in UTC" $
      shouldBeInvalid $
        ( makeObservance
            (WholeLocalTime (fromGregorian 1967 10 29) (WholeTimeOfDay 2 0 0))
            (TimeZoneOffsetFrom (UTCOffset (-14400)))
            (TimeZoneOffsetTo (UTCOffset (-18000)))
        )
          { observanceRecurrenceDateTimes =
              S.singleton $
                RecurrenceDateTimes $
                  DateTimes $
                    NES.singleton $
                      DateTimeUTC $
                        WholeUTCTime (fromGregorian 1987 10 25) 21600
          }
    it "is not valid with an RDATE with both a local time and a time in UTC" $
      shouldBeInvalid $
        ( makeObservance
            (WholeLocalTime (fromGregorian 1967 10 29) (WholeTimeOfDay 2 0 0))
            (TimeZoneOffsetFrom (UTCOffset (-14400)))
            (TimeZoneOffsetTo (UTCOffset (-18000)))
        )
          { observanceRecurrenceDateTimes =
              S.singleton $
                RecurrenceDateTimes $
                  DateTimes $
                    NES.fromList
                      ( DateTimeFloating (WholeLocalTime (fromGregorian 1987 10 25) (WholeTimeOfDay 2 0 0))
                          :| [DateTimeUTC (WholeUTCTime (fromGregorian 1988 10 30) 21600)]
                      )
          }

    -- [section 3.3.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.5)
    --
    -- @
    -- A time value MUST only specify the second 60 when specifying a
    -- positive leap second.
    -- @
    describe "with a second 60" $ do
      let observanceWith :: WholeLocalTime -> WholeLocalTime -> Observance
          observanceWith start rdate =
            (makeObservance start (TimeZoneOffsetFrom (UTCOffset (-18000))) (TimeZoneOffsetTo (UTCOffset (-14400))))
              { observanceRecurrenceDateTimes = S.singleton (RecurrenceDateTimes (DateTimes (NES.singleton (DateTimeFloating rdate))))
              }
      let withoutSecond60 = WholeLocalTime (fromGregorian 2007 3 11) (WholeTimeOfDay 2 0 0)
      let leapSecondBeforeOnset = WholeLocalTime (fromGregorian 2008 12 31) (WholeTimeOfDay 18 59 60)
      let leapSecondAfterOnset = WholeLocalTime (fromGregorian 2008 12 31) (WholeTimeOfDay 19 59 60)
      it "is valid if its DTSTART and RDATE are leap seconds at its TZOFFSETFROM" $
        shouldBeValid $
          observanceWith leapSecondBeforeOnset leapSecondBeforeOnset
      it "is not valid if its DTSTART is only a leap second at its TZOFFSETTO" $
        shouldBeInvalid $
          observanceWith leapSecondAfterOnset withoutSecond60
      it "is not valid if its RDATE is only a leap second at its TZOFFSETTO" $
        shouldBeInvalid $
          observanceWith withoutSecond60 leapSecondAfterOnset

  describe "Standard" $ do
    genValidSpec @Standard
    componentSpec @Standard
    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- In the case of the "STANDARD" and "DAYLIGHT"
    -- sub-components the UNTIL rule part MUST always be specified as a
    -- date with UTC time.
    -- @
    it "refuses a floating UNTIL, when parsing strictly" $ do
      let rendered =
            T.concat
              [ "BEGIN:STANDARD\r\n",
                "DTSTART:19701025T030000\r\n",
                "RRULE:FREQ=YEARLY;UNTIL=19961027T030000;BYDAY=-1SU;BYMONTH=10\r\n",
                "TZOFFSETFROM:+0200\r\n",
                "TZOFFSETTO:+0100\r\n",
                "END:STANDARD\r\n"
              ]
      case runConformStrict (parseComponentFromText @Standard rendered) of
        Left _ -> pure ()
        Right standard -> expectationFailure $ show standard
    it "converts a floating UNTIL to UTC by TZOFFSETFROM, when parsing leniently" $ do
      expected <-
        shouldConformStrict $
          parseComponentFromText @Standard $
            T.concat
              [ "BEGIN:STANDARD\r\n",
                "DTSTART:19701025T030000\r\n",
                "RRULE:FREQ=YEARLY;UNTIL=19961027T010000Z;BYDAY=-1SU;BYMONTH=10\r\n",
                "TZOFFSETFROM:+0200\r\n",
                "TZOFFSETTO:+0100\r\n",
                "END:STANDARD\r\n"
              ]
      standard <-
        shouldConformLenient $
          parseComponentFromText @Standard $
            T.concat
              [ "BEGIN:STANDARD\r\n",
                "DTSTART:19701025T030000\r\n",
                "RRULE:FREQ=YEARLY;UNTIL=19961027T030000;BYDAY=-1SU;BYMONTH=10\r\n",
                "TZOFFSETFROM:+0200\r\n",
                "TZOFFSETTO:+0100\r\n",
                "END:STANDARD\r\n"
              ]
      standard `shouldBe` expected

    describe "with a second 60" $ do
      let standardWith :: T.Text -> T.Text -> T.Text
          standardWith start rdate =
            T.concat
              [ "BEGIN:STANDARD\r\n",
                T.concat ["DTSTART:", start, "\r\n"],
                T.concat ["RDATE:", rdate, "\r\n"],
                "TZOFFSETFROM:-0500\r\n",
                "TZOFFSETTO:-0400\r\n",
                "END:STANDARD\r\n"
              ]
      it "refuses a DTSTART that is not a leap second, when parsing strictly" $
        runConformStrict (parseComponentFromText @Standard (standardWith "20070311T020060" "20080311T020000"))
          `shouldBe` Left
            ( Right
                Notes
                  { notesFixableErrors = [ICalParseFixableErrorCalendar (CalendarParseFixableErrorOnsetNotLeapSecond (TimeZoneOffsetFrom (UTCOffset (-18000))) (WholeLocalTime (fromGregorian 2007 3 11) (WholeTimeOfDay 2 0 60)))],
                    notesWarnings = []
                  }
            )
      it "refuses an RDATE that is not a leap second, when parsing strictly" $
        runConformStrict (parseComponentFromText @Standard (standardWith "20070311T020000" "20080311T020000,20080311T020060"))
          `shouldBe` Left
            ( Right
                Notes
                  { notesFixableErrors = [ICalParseFixableErrorCalendar (CalendarParseFixableErrorOnsetNotLeapSecond (TimeZoneOffsetFrom (UTCOffset (-18000))) (WholeLocalTime (fromGregorian 2008 3 11) (WholeTimeOfDay 2 0 60)))],
                    notesWarnings = []
                  }
            )
      it "reads it as the second 59 if it is not a leap second, when parsing leniently" $ do
        expected <- shouldConformStrict $ parseComponentFromText @Standard $ standardWith "20070311T020059" "20080311T020000,20080311T020059"
        actual <- shouldConformLenient $ parseComponentFromText @Standard $ standardWith "20070311T020060" "20080311T020000,20080311T020060"
        actual `shouldBe` expected
      it "keeps it if it is a leap second at its TZOFFSETFROM" $ do
        Standard observance <- shouldConformStrict $ parseComponentFromText $ standardWith "20081231T185960" "20120630T185960"
        observance
          `shouldBe` ( makeObservance
                         (WholeLocalTime (fromGregorian 2008 12 31) (WholeTimeOfDay 18 59 60))
                         (TimeZoneOffsetFrom (UTCOffset (-18000)))
                         (TimeZoneOffsetTo (UTCOffset (-14400)))
                     )
            { observanceRecurrenceDateTimes =
                S.singleton
                  (RecurrenceDateTimes (DateTimes (NES.singleton (DateTimeFloating (WholeLocalTime (fromGregorian 2012 6 30) (WholeTimeOfDay 18 59 60))))))
            }

  describe "Daylight" $ do
    genValidSpec @Daylight
    componentSpec @Daylight

  describe "makeTimeZone" $
    it "has only an identifier and observances" $
      forAllValid $ \tzid ->
        forAllValid $ \observances ->
          makeTimeZone tzid observances
            `shouldBe` TimeZone
              { timeZoneId = tzid,
                timeZoneLastModified = Nothing,
                timeZoneURL = Nothing,
                timeZoneObservances = observances,
                timeZoneRelatedTos = S.empty,
                timeZoneConcepts = S.empty,
                timeZoneLinks = S.empty,
                timeZoneReferenceIdentifiers = S.empty,
                timeZoneOtherProperties = M.empty
              }

  describe "TimeZone" $ do
    genValidSpec @TimeZoneObservance
    genValidSpec @Standard
    genValidSpec @Daylight
    genValidSpec @Observance
    genValidSpec @TimeZone
    componentSpec @TimeZone

  describe "timeZoneUTCOffsets" $
    it "has the offsets before and after the onsets of every observance" $
      forAll ((,) <$> genLocalTimeAtOneOf [UTCOffset 1172] <*> genLocalTimeAtOneOf [UTCOffset 5400]) $ \(standardStart, daylightStart) -> do
        let standard = makeObservance standardStart (TimeZoneOffsetFrom (UTCOffset 1172)) (TimeZoneOffsetTo (UTCOffset 3600))
        let daylight = makeObservance daylightStart (TimeZoneOffsetFrom (UTCOffset 5400)) (TimeZoneOffsetTo (UTCOffset 7200))
        let timeZone =
              makeTimeZone
                (TimeZoneIdentifier "Example")
                (S.fromList [TimeZoneObservanceStandard (Standard standard), TimeZoneObservanceDaylight (Daylight daylight)])
        S.fromList (timeZoneUTCOffsets timeZone)
          `shouldBe` S.fromList [UTCOffset 1172, UTCOffset 3600, UTCOffset 5400, UTCOffset 7200]

  describe "examples of section 3.6.5" $ do
    -- [section 3.6.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.5)
    --
    -- @
    -- Example:  The following are examples of the "VTIMEZONE" calendar
    --    component:
    --
    --    This is an example showing all the time zone rules for New York
    --    City since April 30, 1967 at 03:00:00 EDT.
    --
    --     BEGIN:VTIMEZONE
    --     TZID:America/New_York
    --     LAST-MODIFIED:20050809T050000Z
    --     BEGIN:DAYLIGHT
    --     DTSTART:19670430T020000
    --     RRULE:FREQ=YEARLY;BYMONTH=4;BYDAY=-1SU;UNTIL=19730429T070000Z
    --     TZOFFSETFROM:-0500
    --     TZOFFSETTO:-0400
    --     TZNAME:EDT
    --     END:DAYLIGHT
    --     BEGIN:STANDARD
    --     DTSTART:19671029T020000
    --     RRULE:FREQ=YEARLY;BYMONTH=10;BYDAY=-1SU;UNTIL=20061029T060000Z
    --     TZOFFSETFROM:-0400
    --     TZOFFSETTO:-0500
    --     TZNAME:EST
    --     END:STANDARD
    --     BEGIN:DAYLIGHT
    --     DTSTART:19740106T020000
    --     RDATE:19750223T020000
    --     TZOFFSETFROM:-0500
    --     TZOFFSETTO:-0400
    --     TZNAME:EDT
    --     END:DAYLIGHT
    --     BEGIN:DAYLIGHT
    --     DTSTART:19760425T020000
    --     RRULE:FREQ=YEARLY;BYMONTH=4;BYDAY=-1SU;UNTIL=19860427T070000Z
    --     TZOFFSETFROM:-0500
    --     TZOFFSETTO:-0400
    --     TZNAME:EDT
    --     END:DAYLIGHT
    --     BEGIN:DAYLIGHT
    --     DTSTART:19870405T020000
    --     RRULE:FREQ=YEARLY;BYMONTH=4;BYDAY=1SU;UNTIL=20060402T070000Z
    --     TZOFFSETFROM:-0500
    --     TZOFFSETTO:-0400
    --     TZNAME:EDT
    --     END:DAYLIGHT
    --     BEGIN:DAYLIGHT
    --     DTSTART:20070311T020000
    --     RRULE:FREQ=YEARLY;BYMONTH=3;BYDAY=2SU
    --     TZOFFSETFROM:-0500
    --     TZOFFSETTO:-0400
    --     TZNAME:EDT
    --     END:DAYLIGHT
    --     BEGIN:STANDARD
    --     DTSTART:20071104T020000
    --     RRULE:FREQ=YEARLY;BYMONTH=11;BYDAY=1SU
    --     TZOFFSETFROM:-0400
    --     TZOFFSETTO:-0500
    --     TZNAME:EST
    --     END:STANDARD
    --     END:VTIMEZONE
    -- @
    it "parses all the time zone rules for New York City" $ do
      contents <- SB.readFile "test_resources/timezone/spec-3.6.5-1"
      component <- shouldConformStrict $ parseComponentFromText $ TE.decodeUtf8 contents
      component
        `shouldBe` ( makeTimeZone
                       (TimeZoneIdentifier "America/New_York")
                       ( S.fromList
                           [ TimeZoneObservanceDaylight $
                               Daylight $
                                 (makeObservance (WholeLocalTime (fromGregorian 1967 04 30) (WholeTimeOfDay 02 00 00)) (TimeZoneOffsetFrom (UTCOffset (-18000))) (TimeZoneOffsetTo (UTCOffset (-14400))))
                                   { observanceRecurrenceRules =
                                       S.singleton
                                         (makeRecurrenceRule FrequencyYearly)
                                           { recurrenceRuleByMonth = S.singleton (ByMonth MonthApril),
                                             recurrenceRuleByDay = S.singleton (ByDaySpecific (-1) Sunday),
                                             recurrenceRuleUntilCount = Just (Left (UntilDateTimeUTC (WholeUTCTime (fromGregorian 1973 04 29) (7 * 3600))))
                                           },
                                     observanceTimeZoneName = S.singleton "EDT"
                                   },
                             TimeZoneObservanceStandard $
                               Standard $
                                 (makeObservance (WholeLocalTime (fromGregorian 1967 10 29) (WholeTimeOfDay 02 00 00)) (TimeZoneOffsetFrom (UTCOffset (-14400))) (TimeZoneOffsetTo (UTCOffset (-18000))))
                                   { observanceRecurrenceRules =
                                       S.singleton
                                         (makeRecurrenceRule FrequencyYearly)
                                           { recurrenceRuleByMonth = S.singleton (ByMonth MonthOctober),
                                             recurrenceRuleByDay = S.singleton (ByDaySpecific (-1) Sunday),
                                             recurrenceRuleUntilCount = Just (Left (UntilDateTimeUTC (WholeUTCTime (fromGregorian 2006 10 29) (6 * 3600))))
                                           },
                                     observanceTimeZoneName = S.singleton "EST"
                                   },
                             TimeZoneObservanceDaylight $
                               Daylight $
                                 (makeObservance (WholeLocalTime (fromGregorian 1974 01 06) (WholeTimeOfDay 02 00 00)) (TimeZoneOffsetFrom (UTCOffset (-18000))) (TimeZoneOffsetTo (UTCOffset (-14400))))
                                   { observanceRecurrenceDateTimes = S.singleton (RecurrenceDateTimes (DateTimes (NES.singleton (DateTimeFloating (WholeLocalTime (fromGregorian 1975 02 23) (WholeTimeOfDay 02 00 00)))))),
                                     observanceTimeZoneName = S.singleton "EDT"
                                   },
                             TimeZoneObservanceDaylight $
                               Daylight $
                                 (makeObservance (WholeLocalTime (fromGregorian 1976 04 25) (WholeTimeOfDay 02 00 00)) (TimeZoneOffsetFrom (UTCOffset (-18000))) (TimeZoneOffsetTo (UTCOffset (-14400))))
                                   { observanceRecurrenceRules =
                                       S.singleton
                                         (makeRecurrenceRule FrequencyYearly)
                                           { recurrenceRuleByMonth = S.singleton (ByMonth MonthApril),
                                             recurrenceRuleByDay = S.singleton (ByDaySpecific (-1) Sunday),
                                             recurrenceRuleUntilCount = Just (Left (UntilDateTimeUTC (WholeUTCTime (fromGregorian 1986 04 27) (7 * 3600))))
                                           },
                                     observanceTimeZoneName = S.singleton "EDT"
                                   },
                             TimeZoneObservanceDaylight $
                               Daylight $
                                 (makeObservance (WholeLocalTime (fromGregorian 1987 04 05) (WholeTimeOfDay 02 00 00)) (TimeZoneOffsetFrom (UTCOffset (-18000))) (TimeZoneOffsetTo (UTCOffset (-14400))))
                                   { observanceRecurrenceRules =
                                       S.singleton
                                         (makeRecurrenceRule FrequencyYearly)
                                           { recurrenceRuleByMonth = S.singleton (ByMonth MonthApril),
                                             recurrenceRuleByDay = S.singleton (ByDaySpecific 1 Sunday),
                                             recurrenceRuleUntilCount = Just (Left (UntilDateTimeUTC (WholeUTCTime (fromGregorian 2006 04 02) (7 * 3600))))
                                           },
                                     observanceTimeZoneName = S.singleton "EDT"
                                   },
                             TimeZoneObservanceDaylight $
                               Daylight $
                                 (makeObservance (WholeLocalTime (fromGregorian 2007 03 11) (WholeTimeOfDay 02 00 00)) (TimeZoneOffsetFrom (UTCOffset (-18000))) (TimeZoneOffsetTo (UTCOffset (-14400))))
                                   { observanceRecurrenceRules =
                                       S.singleton
                                         (makeRecurrenceRule FrequencyYearly)
                                           { recurrenceRuleByMonth = S.singleton (ByMonth MonthMarch),
                                             recurrenceRuleByDay = S.singleton (ByDaySpecific 2 Sunday)
                                           },
                                     observanceTimeZoneName = S.singleton "EDT"
                                   },
                             TimeZoneObservanceStandard $
                               Standard $
                                 (makeObservance (WholeLocalTime (fromGregorian 2007 11 04) (WholeTimeOfDay 02 00 00)) (TimeZoneOffsetFrom (UTCOffset (-14400))) (TimeZoneOffsetTo (UTCOffset (-18000))))
                                   { observanceRecurrenceRules =
                                       S.singleton
                                         (makeRecurrenceRule FrequencyYearly)
                                           { recurrenceRuleByMonth = S.singleton (ByMonth MonthNovember),
                                             recurrenceRuleByDay = S.singleton (ByDaySpecific 1 Sunday)
                                           },
                                     observanceTimeZoneName = S.singleton "EST"
                                   }
                           ]
                       )
                   )
          { timeZoneLastModified = Just (LastModified (WholeUTCTime (fromGregorian 2005 08 09) (5 * 3600)))
          }

    -- [section 3.6.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.5)
    --
    -- @
    -- This is an example showing time zone information for New York City
    -- using only the "DTSTART" property.  Note that this is only
    -- suitable for a recurring event that starts on or later than March
    -- 11, 2007 at 03:00:00 EDT (i.e., the earliest effective transition
    -- date and time) and ends no later than March 9, 2008 at 01:59:59
    -- EST (i.e., latest valid date and time for EST in this scenario).
    -- For example, this can be used for a recurring event that occurs
    -- every Friday, 8:00 A.M.-9:00 A.M., starting June 1, 2007, ending
    -- December 31, 2007,
    --
    --  BEGIN:VTIMEZONE
    --  TZID:America/New_York
    --  LAST-MODIFIED:20050809T050000Z
    --  BEGIN:STANDARD
    --  DTSTART:20071104T020000
    --  TZOFFSETFROM:-0400
    --  TZOFFSETTO:-0500
    --  TZNAME:EST
    --  END:STANDARD
    --  BEGIN:DAYLIGHT
    --  DTSTART:20070311T020000
    --  TZOFFSETFROM:-0500
    --  TZOFFSETTO:-0400
    --  TZNAME:EDT
    --  END:DAYLIGHT
    --  END:VTIMEZONE
    -- @
    it "parses only the most recent rules for New York City" $ do
      contents <- SB.readFile "test_resources/timezone/spec-3.6.5-2"
      component <- shouldConformStrict $ parseComponentFromText $ TE.decodeUtf8 contents
      component
        `shouldBe` ( makeTimeZone
                       (TimeZoneIdentifier "America/New_York")
                       ( S.fromList
                           [ TimeZoneObservanceStandard $
                               Standard $
                                 (makeObservance (WholeLocalTime (fromGregorian 2007 11 04) (WholeTimeOfDay 02 00 00)) (TimeZoneOffsetFrom (UTCOffset (-14400))) (TimeZoneOffsetTo (UTCOffset (-18000))))
                                   { observanceTimeZoneName = S.singleton "EST"
                                   },
                             TimeZoneObservanceDaylight $
                               Daylight $
                                 (makeObservance (WholeLocalTime (fromGregorian 2007 03 11) (WholeTimeOfDay 02 00 00)) (TimeZoneOffsetFrom (UTCOffset (-18000))) (TimeZoneOffsetTo (UTCOffset (-14400))))
                                   { observanceTimeZoneName = S.singleton "EDT"
                                   }
                           ]
                       )
                   )
          { timeZoneLastModified = Just (LastModified (WholeUTCTime (fromGregorian 2005 08 09) (5 * 3600)))
          }

    -- [section 3.6.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.5)
    --
    -- @
    -- This is a simple example showing the current time zone rules for
    -- New York City using a "RRULE" recurrence pattern.  Note that there
    -- is no effective end date to either of the Standard Time or
    -- Daylight Time rules.  This information would be valid for a
    -- recurring event starting today and continuing indefinitely.
    --
    --  BEGIN:VTIMEZONE
    --  TZID:America/New_York
    --  LAST-MODIFIED:20050809T050000Z
    --  TZURL:http://zones.example.com/tz/America-New_York.ics
    --  BEGIN:STANDARD
    --  DTSTART:20071104T020000
    --  RRULE:FREQ=YEARLY;BYMONTH=11;BYDAY=1SU
    --  TZOFFSETFROM:-0400
    --  TZOFFSETTO:-0500
    --  TZNAME:EST
    --  END:STANDARD
    --  BEGIN:DAYLIGHT
    --  DTSTART:20070311T020000
    --  RRULE:FREQ=YEARLY;BYMONTH=3;BYDAY=2SU
    --  TZOFFSETFROM:-0500
    --  TZOFFSETTO:-0400
    --  TZNAME:EDT
    --  END:DAYLIGHT
    --  END:VTIMEZONE
    -- @
    it "parses the current time zone rules for New York City with recurrence rules" $ do
      contents <- SB.readFile "test_resources/timezone/spec-3.6.5-3"
      component <- shouldConformStrict $ parseComponentFromText $ TE.decodeUtf8 contents
      component
        `shouldBe` ( makeTimeZone
                       (TimeZoneIdentifier "America/New_York")
                       ( S.fromList
                           [ TimeZoneObservanceStandard $
                               Standard $
                                 (makeObservance (WholeLocalTime (fromGregorian 2007 11 04) (WholeTimeOfDay 02 00 00)) (TimeZoneOffsetFrom (UTCOffset (-14400))) (TimeZoneOffsetTo (UTCOffset (-18000))))
                                   { observanceRecurrenceRules =
                                       S.singleton
                                         (makeRecurrenceRule FrequencyYearly)
                                           { recurrenceRuleByMonth = S.singleton (ByMonth MonthNovember),
                                             recurrenceRuleByDay = S.singleton (ByDaySpecific 1 Sunday)
                                           },
                                     observanceTimeZoneName = S.singleton "EST"
                                   },
                             TimeZoneObservanceDaylight $
                               Daylight $
                                 (makeObservance (WholeLocalTime (fromGregorian 2007 03 11) (WholeTimeOfDay 02 00 00)) (TimeZoneOffsetFrom (UTCOffset (-18000))) (TimeZoneOffsetTo (UTCOffset (-14400))))
                                   { observanceRecurrenceRules =
                                       S.singleton
                                         (makeRecurrenceRule FrequencyYearly)
                                           { recurrenceRuleByMonth = S.singleton (ByMonth MonthMarch),
                                             recurrenceRuleByDay = S.singleton (ByDaySpecific 2 Sunday)
                                           },
                                     observanceTimeZoneName = S.singleton "EDT"
                                   }
                           ]
                       )
                   )
          { timeZoneLastModified = Just (LastModified (WholeUTCTime (fromGregorian 2005 08 09) (5 * 3600))),
            timeZoneURL = Just (TimeZoneURL "http://zones.example.com/tz/America-New_York.ics")
          }

    -- [section 3.6.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.5)
    --
    -- @
    -- This is an example showing a set of rules for a fictitious time
    -- zone where the Daylight Time rule has an effective end date (i.e.,
    -- after that date, Daylight Time is no longer observed).
    --
    --  BEGIN:VTIMEZONE
    --  TZID:Fictitious
    --  LAST-MODIFIED:19870101T000000Z
    --  BEGIN:STANDARD
    --  DTSTART:19671029T020000
    --  RRULE:FREQ=YEARLY;BYDAY=-1SU;BYMONTH=10
    --  TZOFFSETFROM:-0400
    --  TZOFFSETTO:-0500
    --  TZNAME:EST
    --  END:STANDARD
    --  BEGIN:DAYLIGHT
    --  DTSTART:19870405T020000
    --  RRULE:FREQ=YEARLY;BYDAY=1SU;BYMONTH=4;UNTIL=19980404T070000Z
    --  TZOFFSETFROM:-0500
    --  TZOFFSETTO:-0400
    --  TZNAME:EDT
    --  END:DAYLIGHT
    --  END:VTIMEZONE
    -- @
    it "parses a fictitious time zone whose daylight time ends" $ do
      contents <- SB.readFile "test_resources/timezone/spec-3.6.5-4"
      component <- shouldConformStrict $ parseComponentFromText $ TE.decodeUtf8 contents
      component
        `shouldBe` ( makeTimeZone
                       (TimeZoneIdentifier "Fictitious")
                       ( S.fromList
                           [ TimeZoneObservanceStandard $
                               Standard $
                                 (makeObservance (WholeLocalTime (fromGregorian 1967 10 29) (WholeTimeOfDay 02 00 00)) (TimeZoneOffsetFrom (UTCOffset (-14400))) (TimeZoneOffsetTo (UTCOffset (-18000))))
                                   { observanceRecurrenceRules =
                                       S.singleton
                                         (makeRecurrenceRule FrequencyYearly)
                                           { recurrenceRuleByMonth = S.singleton (ByMonth MonthOctober),
                                             recurrenceRuleByDay = S.singleton (ByDaySpecific (-1) Sunday)
                                           },
                                     observanceTimeZoneName = S.singleton "EST"
                                   },
                             TimeZoneObservanceDaylight $
                               Daylight $
                                 (makeObservance (WholeLocalTime (fromGregorian 1987 04 05) (WholeTimeOfDay 02 00 00)) (TimeZoneOffsetFrom (UTCOffset (-18000))) (TimeZoneOffsetTo (UTCOffset (-14400))))
                                   { observanceRecurrenceRules =
                                       S.singleton
                                         (makeRecurrenceRule FrequencyYearly)
                                           { recurrenceRuleByMonth = S.singleton (ByMonth MonthApril),
                                             recurrenceRuleByDay = S.singleton (ByDaySpecific 1 Sunday),
                                             recurrenceRuleUntilCount = Just (Left (UntilDateTimeUTC (WholeUTCTime (fromGregorian 1998 04 04) (7 * 3600))))
                                           },
                                     observanceTimeZoneName = S.singleton "EDT"
                                   }
                           ]
                       )
                   )
          { timeZoneLastModified = Just (LastModified (WholeUTCTime (fromGregorian 1987 01 01) 0))
          }

    -- [section 3.6.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.5)
    --
    -- @
    -- This is an example showing a set of rules for a fictitious time
    -- zone where the first Daylight Time rule has an effective end date.
    -- There is a second Daylight Time rule that picks up where the other
    -- left off.
    --
    --  BEGIN:VTIMEZONE
    --  TZID:Fictitious
    --  LAST-MODIFIED:19870101T000000Z
    --  BEGIN:STANDARD
    --  DTSTART:19671029T020000
    --  RRULE:FREQ=YEARLY;BYDAY=-1SU;BYMONTH=10
    --  TZOFFSETFROM:-0400
    --  TZOFFSETTO:-0500
    --  TZNAME:EST
    --  END:STANDARD
    --  BEGIN:DAYLIGHT
    --  DTSTART:19870405T020000
    --  RRULE:FREQ=YEARLY;BYDAY=1SU;BYMONTH=4;UNTIL=19980404T070000Z
    --  TZOFFSETFROM:-0500
    --  TZOFFSETTO:-0400
    --  TZNAME:EDT
    --  END:DAYLIGHT
    --  BEGIN:DAYLIGHT
    --  DTSTART:19990424T020000
    --  RRULE:FREQ=YEARLY;BYDAY=-1SU;BYMONTH=4
    --  TZOFFSETFROM:-0500
    --  TZOFFSETTO:-0400
    --  TZNAME:EDT
    --  END:DAYLIGHT
    --  END:VTIMEZONE
    -- @
    it "parses a fictitious time zone with a second daylight time rule" $ do
      contents <- SB.readFile "test_resources/timezone/spec-3.6.5-5"
      component <- shouldConformStrict $ parseComponentFromText $ TE.decodeUtf8 contents
      component
        `shouldBe` ( makeTimeZone
                       (TimeZoneIdentifier "Fictitious")
                       ( S.fromList
                           [ TimeZoneObservanceStandard $
                               Standard $
                                 (makeObservance (WholeLocalTime (fromGregorian 1967 10 29) (WholeTimeOfDay 02 00 00)) (TimeZoneOffsetFrom (UTCOffset (-14400))) (TimeZoneOffsetTo (UTCOffset (-18000))))
                                   { observanceRecurrenceRules =
                                       S.singleton
                                         (makeRecurrenceRule FrequencyYearly)
                                           { recurrenceRuleByMonth = S.singleton (ByMonth MonthOctober),
                                             recurrenceRuleByDay = S.singleton (ByDaySpecific (-1) Sunday)
                                           },
                                     observanceTimeZoneName = S.singleton "EST"
                                   },
                             TimeZoneObservanceDaylight $
                               Daylight $
                                 (makeObservance (WholeLocalTime (fromGregorian 1987 04 05) (WholeTimeOfDay 02 00 00)) (TimeZoneOffsetFrom (UTCOffset (-18000))) (TimeZoneOffsetTo (UTCOffset (-14400))))
                                   { observanceRecurrenceRules =
                                       S.singleton
                                         (makeRecurrenceRule FrequencyYearly)
                                           { recurrenceRuleByMonth = S.singleton (ByMonth MonthApril),
                                             recurrenceRuleByDay = S.singleton (ByDaySpecific 1 Sunday),
                                             recurrenceRuleUntilCount = Just (Left (UntilDateTimeUTC (WholeUTCTime (fromGregorian 1998 04 04) (7 * 3600))))
                                           },
                                     observanceTimeZoneName = S.singleton "EDT"
                                   },
                             TimeZoneObservanceDaylight $
                               Daylight $
                                 (makeObservance (WholeLocalTime (fromGregorian 1999 04 24) (WholeTimeOfDay 02 00 00)) (TimeZoneOffsetFrom (UTCOffset (-18000))) (TimeZoneOffsetTo (UTCOffset (-14400))))
                                   { observanceRecurrenceRules =
                                       S.singleton
                                         (makeRecurrenceRule FrequencyYearly)
                                           { recurrenceRuleByMonth = S.singleton (ByMonth MonthApril),
                                             recurrenceRuleByDay = S.singleton (ByDaySpecific (-1) Sunday)
                                           },
                                     observanceTimeZoneName = S.singleton "EDT"
                                   }
                           ]
                       )
                   )
          { timeZoneLastModified = Just (LastModified (WholeUTCTime (fromGregorian 1987 01 01) 0))
          }

    -- [section 3.6.5](https://datatracker.ietf.org/doc/html/rfc5545#section-3.6.5)
    --
    -- @
    -- For example,
    -- the following represents the time at which the observance of
    -- Standard Time took effect in Fall 1967 for New York City:
    --
    --  DTSTART:19671029T020000
    --
    --  TZOFFSETFROM:-0400
    -- @
    it "combines the TZOFFSETFROM with the DTSTART to find the onset" $ do
      Standard observance <-
        shouldConformStrict $
          parseComponentFromText $
            T.concat
              [ "BEGIN:STANDARD\r\n",
                "DTSTART:19671029T020000\r\n",
                "TZOFFSETFROM:-0400\r\n",
                "TZOFFSETTO:-0500\r\n",
                "END:STANDARD\r\n"
              ]
      observance
        `shouldBe` makeObservance
          (WholeLocalTime (fromGregorian 1967 10 29) (WholeTimeOfDay 02 00 00))
          (TimeZoneOffsetFrom (UTCOffset (-14400)))
          (TimeZoneOffsetTo (UTCOffset (-18000)))
      let TimeZoneOffsetFrom offsetFrom = observanceTimeZoneOffsetFrom observance
      utcOffsetLocalTimeToUTC offsetFrom (observanceDateTimeStart observance)
        `shouldBe` WholeUTCTime (fromGregorian 1967 10 29) (6 * 3600)

  componentScenarioDir @TimeZone [reldir|test_resources/timezone|]
