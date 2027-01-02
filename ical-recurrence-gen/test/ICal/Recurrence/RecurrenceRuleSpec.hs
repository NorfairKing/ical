{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}

module ICal.Recurrence.RecurrenceRuleSpec (spec) where

import Conformance.TestUtils
import qualified Data.Set as S
import Data.Time (DayOfWeek (..), fromGregorian, utc)
import ICal
import ICal.Recurrence
import Test.Syd

spec :: Spec
spec = do
  describe "recurRecurrenceRuleLocalTimes" $
    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- The COUNT rule part defines the number of occurrences at which to
    -- range-bound the recurrence.  The "DTSTART" property value always
    -- counts as the first occurrence.
    -- @
    it "gives only the DTSTART for a COUNT of zero" $ do
      let dtstart = WholeLocalTime (fromGregorian 1997 09 02) (WholeTimeOfDay 09 00 00)
      let rule = (makeRecurrenceRule FrequencyDaily) {recurrenceRuleUntilCount = Just (Right (Count 0))}
      actual <- shouldConformStrict $ runRWithoutZones $ recurRecurrenceRuleLocalTimes (fromGregorian 1998 01 01) dtstart rule
      actual `shouldBe` S.singleton dtstart
  describe "Examples from the spec in section 3.3.10" $ do
    let occurrencesOf limit dtstart printedRule = do
          rule <- shouldConformStrict (propertyContentLineP printedRule)
          shouldConformStrict (propertyContentLineP (propertyContentLineB rule)) `shouldReturn` rule
          shouldConformStrict $ runRWithoutZones $ recurRecurrenceRuleLocalTimes limit dtstart rule
    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- For example,
    -- within a DAILY rule, a value of "8" means every eight days.
    -- @
    it "recurs every eight days" $
      occurrencesOf (fromGregorian 1997 10 01) (WholeLocalTime (fromGregorian 1997 09 02) (WholeTimeOfDay 09 30 00)) "RRULE:FREQ=DAILY;INTERVAL=8"
        `shouldReturn` [ WholeLocalTime (fromGregorian 1997 09 02) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1997 09 10) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1997 09 18) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1997 09 26) (WholeTimeOfDay 09 30 00)
                       ]

    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- For example, within a MONTHLY rule, +1MO (or simply 1MO)
    -- represents the first Monday within the month, whereas -1MO
    -- represents the last Monday of the month.
    -- @
    it "recurs on the first Monday within the month" $
      occurrencesOf (fromGregorian 1997 04 30) (WholeLocalTime (fromGregorian 1997 01 06) (WholeTimeOfDay 09 30 00)) "RRULE:FREQ=MONTHLY;BYDAY=+1MO"
        `shouldReturn` [ WholeLocalTime (fromGregorian 1997 01 06) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1997 02 03) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1997 03 03) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1997 04 07) (WholeTimeOfDay 09 30 00)
                       ]

    it "recurs on the first Monday within the month, without a sign" $
      occurrencesOf (fromGregorian 1997 04 30) (WholeLocalTime (fromGregorian 1997 01 06) (WholeTimeOfDay 09 30 00)) "RRULE:FREQ=MONTHLY;BYDAY=1MO"
        `shouldReturn` [ WholeLocalTime (fromGregorian 1997 01 06) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1997 02 03) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1997 03 03) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1997 04 07) (WholeTimeOfDay 09 30 00)
                       ]

    it "recurs on the last Monday of the month" $
      occurrencesOf (fromGregorian 1997 04 30) (WholeLocalTime (fromGregorian 1997 01 27) (WholeTimeOfDay 09 30 00)) "RRULE:FREQ=MONTHLY;BYDAY=-1MO"
        `shouldReturn` [ WholeLocalTime (fromGregorian 1997 01 27) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1997 02 24) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1997 03 31) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1997 04 28) (WholeTimeOfDay 09 30 00)
                       ]

    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- For example, within a MONTHLY rule, MO
    -- represents all Mondays within the month.
    -- @
    it "recurs on all Mondays within the month" $
      occurrencesOf (fromGregorian 1997 10 10) (WholeLocalTime (fromGregorian 1997 09 01) (WholeTimeOfDay 09 30 00)) "RRULE:FREQ=MONTHLY;BYDAY=MO"
        `shouldReturn` [ WholeLocalTime (fromGregorian 1997 09 01) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1997 09 08) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1997 09 15) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1997 09 22) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1997 09 29) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1997 10 06) (WholeTimeOfDay 09 30 00)
                       ]

    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- For
    -- example, -10 represents the tenth to the last day of the month.
    -- @
    it "recurs on the tenth to the last day of the month" $
      occurrencesOf (fromGregorian 1997 04 30) (WholeLocalTime (fromGregorian 1997 01 22) (WholeTimeOfDay 09 30 00)) "RRULE:FREQ=MONTHLY;BYMONTHDAY=-10"
        `shouldReturn` [ WholeLocalTime (fromGregorian 1997 01 22) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1997 02 19) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1997 03 22) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1997 04 21) (WholeTimeOfDay 09 30 00)
                       ]

    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- For
    -- example, -1 represents the last day of the year (December 31st)
    -- and -306 represents the 306th to the last day of the year (March
    -- 1st).
    -- @
    it "recurs on the last day of the year" $
      occurrencesOf (fromGregorian 2000 12 31) (WholeLocalTime (fromGregorian 1997 12 31) (WholeTimeOfDay 09 30 00)) "RRULE:FREQ=YEARLY;BYYEARDAY=-1"
        `shouldReturn` [ WholeLocalTime (fromGregorian 1997 12 31) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1998 12 31) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1999 12 31) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 2000 12 31) (WholeTimeOfDay 09 30 00)
                       ]

    it "recurs on the 306th to the last day of the year" $
      occurrencesOf (fromGregorian 2000 12 31) (WholeLocalTime (fromGregorian 1997 03 01) (WholeTimeOfDay 09 30 00)) "RRULE:FREQ=YEARLY;BYYEARDAY=-306"
        `shouldReturn` [ WholeLocalTime (fromGregorian 1997 03 01) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1998 03 01) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1999 03 01) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 2000 03 01) (WholeTimeOfDay 09 30 00)
                       ]

    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- For example, 3
    -- represents the third week of the year.
    --
    --    Note: Assuming a Monday week start, week 53 can only occur when
    --    Thursday is January 1 or if it is a leap year and Wednesday is
    --    January 1.
    -- @
    it "recurs in the third week of the year" $
      occurrencesOf (fromGregorian 1998 12 31) (WholeLocalTime (fromGregorian 1997 01 13) (WholeTimeOfDay 09 30 00)) "RRULE:FREQ=YEARLY;BYWEEKNO=3;BYDAY=MO,TU,WE,TH,FR,SA,SU"
        `shouldReturn` [ WholeLocalTime (fromGregorian 1997 01 13) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1997 01 14) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1997 01 15) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1997 01 16) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1997 01 17) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1997 01 18) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1997 01 19) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1998 01 12) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1998 01 13) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1998 01 14) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1998 01 15) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1998 01 16) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1998 01 17) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1998 01 18) (WholeTimeOfDay 09 30 00)
                       ]

    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- For example "the last work day of the month"
    -- could be represented as:
    --
    --  FREQ=MONTHLY;BYDAY=MO,TU,WE,TH,FR;BYSETPOS=-1
    -- @
    it "recurs on the last work day of the month" $
      occurrencesOf (fromGregorian 1997 06 30) (WholeLocalTime (fromGregorian 1997 01 31) (WholeTimeOfDay 09 30 00)) "RRULE:FREQ=MONTHLY;BYDAY=MO,TU,WE,TH,FR;BYSETPOS=-1"
        `shouldReturn` [ WholeLocalTime (fromGregorian 1997 01 31) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1997 02 28) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1997 03 31) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1997 04 30) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1997 05 30) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1997 06 30) (WholeTimeOfDay 09 30 00)
                       ]

    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- For example,
    -- "FREQ=YEARLY;BYMONTH=1" doesn't specify a specific day within the
    -- month or a time.
    -- @
    it "takes the day and the time from the DTSTART" $
      occurrencesOf (fromGregorian 1999 12 31) (WholeLocalTime (fromGregorian 1997 01 15) (WholeTimeOfDay 09 30 00)) "RRULE:FREQ=YEARLY;BYMONTH=1"
        `shouldReturn` [ WholeLocalTime (fromGregorian 1997 01 15) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1998 01 15) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1999 01 15) (WholeTimeOfDay 09 30 00)
                       ]

    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- For example, "FREQ=DAILY;BYMONTH=1"
    -- reduces the number of recurrence instances from all days (if
    -- BYMONTH rule part is not present) to all days in January.
    -- @
    it "reduces all days to all days in January" $
      occurrencesOf (fromGregorian 1998 12 31) (WholeLocalTime (fromGregorian 1998 01 01) (WholeTimeOfDay 09 30 00)) "RRULE:FREQ=DAILY;BYMONTH=1"
        `shouldReturn` S.fromList (map (\day -> WholeLocalTime day (WholeTimeOfDay 09 30 00)) [fromGregorian 1998 01 01 .. fromGregorian 1998 01 31])

    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- For example, "FREQ=YEARLY;BYMONTH=1,2" increases the number of
    -- days within the yearly recurrence set from 1 (if BYMONTH rule part
    -- is not present) to 2.
    -- @
    it "increases the number of days in a year from 1 to 2" $
      occurrencesOf (fromGregorian 1998 12 31) (WholeLocalTime (fromGregorian 1997 01 15) (WholeTimeOfDay 09 30 00)) "RRULE:FREQ=YEARLY;BYMONTH=1,2"
        `shouldReturn` [ WholeLocalTime (fromGregorian 1997 01 15) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1997 02 15) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1998 01 15) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1998 02 15) (WholeTimeOfDay 09 30 00)
                       ]

    it "has 1 day in a year without a BYMONTH" $
      occurrencesOf (fromGregorian 1998 12 31) (WholeLocalTime (fromGregorian 1997 01 15) (WholeTimeOfDay 09 30 00)) "RRULE:FREQ=YEARLY"
        `shouldReturn` [ WholeLocalTime (fromGregorian 1997 01 15) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1998 01 15) (WholeTimeOfDay 09 30 00)
                       ]

    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- Here is an example of evaluating multiple BYxxx rule parts.
    --
    --  DTSTART;TZID=America/New_York:19970105T083000
    --  RRULE:FREQ=YEARLY;INTERVAL=2;BYMONTH=1;BYDAY=SU;BYHOUR=8,9;
    --   BYMINUTE=30
    -- @
    it "applies BYMONTH, BYDAY, BYHOUR and BYMINUTE in order" $
      occurrencesOf (fromGregorian 2000 12 31) (WholeLocalTime (fromGregorian 1997 01 05) (WholeTimeOfDay 08 30 00)) "RRULE:FREQ=YEARLY;INTERVAL=2;BYMONTH=1;BYDAY=SU;BYHOUR=8,9;BYMINUTE=30"
        `shouldReturn` [ WholeLocalTime (fromGregorian 1997 01 05) (WholeTimeOfDay 08 30 00),
                         WholeLocalTime (fromGregorian 1997 01 05) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1997 01 12) (WholeTimeOfDay 08 30 00),
                         WholeLocalTime (fromGregorian 1997 01 12) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1997 01 19) (WholeTimeOfDay 08 30 00),
                         WholeLocalTime (fromGregorian 1997 01 19) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1997 01 26) (WholeTimeOfDay 08 30 00),
                         WholeLocalTime (fromGregorian 1997 01 26) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1999 01 03) (WholeTimeOfDay 08 30 00),
                         WholeLocalTime (fromGregorian 1999 01 03) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1999 01 10) (WholeTimeOfDay 08 30 00),
                         WholeLocalTime (fromGregorian 1999 01 10) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1999 01 17) (WholeTimeOfDay 08 30 00),
                         WholeLocalTime (fromGregorian 1999 01 17) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1999 01 24) (WholeTimeOfDay 08 30 00),
                         WholeLocalTime (fromGregorian 1999 01 24) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1999 01 31) (WholeTimeOfDay 08 30 00),
                         WholeLocalTime (fromGregorian 1999 01 31) (WholeTimeOfDay 09 30 00)
                       ]

    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- Example:  The following is a rule that specifies 10 occurrences that
    --    occur every other day:
    --
    --     FREQ=DAILY;COUNT=10;INTERVAL=2
    --
    --    There are other examples specified in Section 3.8.5.3.
    -- @
    it "has 10 occurrences every other day" $
      occurrencesOf (fromGregorian 1997 12 31) (WholeLocalTime (fromGregorian 1997 09 02) (WholeTimeOfDay 09 30 00)) "RRULE:FREQ=DAILY;COUNT=10;INTERVAL=2"
        `shouldReturn` [ WholeLocalTime (fromGregorian 1997 09 02) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1997 09 04) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1997 09 06) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1997 09 08) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1997 09 10) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1997 09 12) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1997 09 14) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1997 09 16) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1997 09 18) (WholeTimeOfDay 09 30 00),
                         WholeLocalTime (fromGregorian 1997 09 20) (WholeTimeOfDay 09 30 00)
                       ]

  describe "Examples from the spec in section 3.8.5.3" $ do
    let exampleSpec printedStart printedRule limit dtstart rule expected = do
          shouldConformStrict (propertyContentLineP printedStart)
            `shouldReturn` DateTimeStartDateTime (DateTimeZoned "America/New_York" dtstart)
          shouldConformStrict (propertyContentLineP printedRule)
            `shouldReturn` rule
          actual <- shouldConformStrict $ runRWithoutZones $ recurRecurrenceRuleLocalTimes limit dtstart rule
          actual `shouldBe` expected
    it "Daily for 10 occurrences" $ do
      -- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
      --
      -- @
      -- Example:  All examples assume the Eastern United States time zone.
      --
      -- Daily for 10 occurrences:
      --
      -- DTSTART;TZID=America/New_York:19970902T090000
      -- RRULE:FREQ=DAILY;COUNT=10
      --
      -- ==> (1997 9:00 AM EDT) September 2-11
      -- @
      let dtstart = WholeLocalTime (fromGregorian 1997 09 02) (WholeTimeOfDay 09 00 00)
      let rule = (makeRecurrenceRule FrequencyDaily) {recurrenceRuleUntilCount = Just $ Right $ Count 10}
      -- Limit: the set is finite so the limit will just be some point beyond the end
      let limit = fromGregorian 1998 01 01
      exampleSpec "DTSTART;TZID=America/New_York:19970902T090000" "RRULE:FREQ=DAILY;COUNT=10" limit dtstart rule $
        S.map (\d -> WholeLocalTime (fromGregorian 1997 09 d) (WholeTimeOfDay 09 00 00)) [2 .. 11]

    it "Daily until December 24, 1997" $ do
      -- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
      --
      -- @
      -- Daily until December 24, 1997:
      --
      -- DTSTART;TZID=America/New_York:19970902T090000
      -- RRULE:FREQ=DAILY;UNTIL=19971224T000000Z
      --
      -- ==> (1997 9:00 AM EDT) September 2-30;October 1-25
      --     (1997 9:00 AM EST) October 26-31;November 1-30;December 1-23
      -- @
      let dtstart = WholeLocalTime (fromGregorian 1997 09 02) (WholeTimeOfDay 09 00 00)
      let rule = (makeRecurrenceRule FrequencyDaily) {recurrenceRuleUntilCount = Just $ Left $ UntilDateTimeUTC (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1997 12 24) (WholeTimeOfDay 00 00 00)))}
      -- Limit: the set is finite so the limit will just be some point beyond the end
      let limit = fromGregorian 2000 01 01
      let from = fromGregorian 1997 09 02
      let to = fromGregorian 1997 12 23
      exampleSpec "DTSTART;TZID=America/New_York:19970902T090000" "RRULE:FREQ=DAILY;UNTIL=19971224T000000Z" limit dtstart rule $
        S.fromList (map (\d -> WholeLocalTime d (WholeTimeOfDay 09 00 00)) [from .. to])

    it "Daily until December 24, 1997, erratum 6212" $ do
      -- Based on [Erratum 6212](https://www.rfc-editor.org/errata/eid6212):
      --
      -- @
      -- Section 3.8.5.3 says:
      --
      --       Daily until December 24, 1997:
      --
      --        DTSTART;TZID=America/New_York:19970902T090000
      --        RRULE:FREQ=DAILY;UNTIL=19971224T000000Z
      --
      --        ==> (1997 9:00 AM EDT) September 2-30;October 1-25
      --            (1997 9:00 AM EST) October 26-31;November 1-30;December 1-23
      --
      -- It should say:
      --
      --       Daily until December 24, 1997:
      --
      --        DTSTART;TZID=America/New_York:19970902T090000
      --        RRULE:FREQ=DAILY;UNTIL=19971224T140000Z
      --                                        ^^
      --        ==> (1997 9:00 AM EDT) September 2-30;October 1-25
      --            (1997 9:00 AM EST) October 26-31;November 1-30;December 1-24
      --                                                                      ^^
      --
      -- Notes:
      --
      -- The UNTIL rule part has value type DATE-TIME (same as DTSTART), but the
      -- introductory text "Daily until December 24, 1997" mentions a DATE only.
      -- Assuming that "until", like UNTIL, is inclusive, I would expect
      --
      -- (1997 9:00 AM EST) December 24
      --
      -- to be the last instance, i.e. the unstated time is 9:00 AM. Translating to
      -- UTC you get
      --
      -- 19971224T140000Z
      --
      -- The same error occurs in all examples of section 3.8.5.3 with "December 24,
      -- 1997", four in all: pages 123 (above), 125 (twice) and 126. The resulting
      -- occurrences are only affected for pages 123 and 125 (second).
      -- @
      let dtstart = WholeLocalTime (fromGregorian 1997 09 02) (WholeTimeOfDay 09 00 00)
      let rule = (makeRecurrenceRule FrequencyDaily) {recurrenceRuleUntilCount = Just $ Left $ UntilDateTimeUTC (wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1997 12 24) (WholeTimeOfDay 14 00 00)))}
      -- Limit: the set is finite so the limit will just be some point beyond the end
      let limit = fromGregorian 2000 01 01
      let from = fromGregorian 1997 09 02
      let to = fromGregorian 1997 12 24
      exampleSpec "DTSTART;TZID=America/New_York:19970902T090000" "RRULE:FREQ=DAILY;UNTIL=19971224T140000Z" limit dtstart rule $
        S.fromList (map (\d -> WholeLocalTime d (WholeTimeOfDay 09 00 00)) [from .. to])

    it "Every other day - forever" $ do
      -- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
      --
      -- @
      -- Every other day - forever:
      --
      -- DTSTART;TZID=America/New_York:19970902T090000
      -- RRULE:FREQ=DAILY;INTERVAL=2
      --
      -- ==> (1997 9:00 AM EDT) September 2,4,6,8...24,26,28,30;
      --                        October 2,4,6...20,22,24
      --     (1997 9:00 AM EST) October 26,28,30;
      --                        November 1,3,5,7...25,27,29;
      --                        December 1,3,...
      -- @
      let dtstart = WholeLocalTime (fromGregorian 1997 09 02) (WholeTimeOfDay 09 00 00)
      let rule = (makeRecurrenceRule FrequencyDaily) {recurrenceRuleInterval = Interval 2}
      let limit = fromGregorian 1997 12 03
      let from = fromGregorian 1997 09 02
      let to = fromGregorian 1997 12 03
      let everySecond = go
            where
              go = \case
                [] -> []
                [x] -> [x]
                (x : _ : zs) -> x : go zs
      exampleSpec "DTSTART;TZID=America/New_York:19970902T090000" "RRULE:FREQ=DAILY;INTERVAL=2" limit dtstart rule $
        S.fromList (map (\d -> WholeLocalTime d (WholeTimeOfDay 09 00 00)) (everySecond [from .. to]))
    it "Every 10 days, 5 occurrences" $ do
      -- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
      --
      -- @
      -- Every 10 days, 5 occurrences:
      --
      -- DTSTART;TZID=America/New_York:19970902T090000
      -- RRULE:FREQ=DAILY;INTERVAL=10;COUNT=5
      --
      -- ==> (1997 9:00 AM EDT) September 2,12,22;
      --                        October 2,12
      -- @
      let dtstart = WholeLocalTime (fromGregorian 1997 09 02) (WholeTimeOfDay 09 00 00)
      let rule =
            (makeRecurrenceRule FrequencyDaily)
              { recurrenceRuleInterval = Interval 10,
                recurrenceRuleUntilCount = Just $ Right $ Count 5
              }
      -- Limit: the set is finite so the limit will just be some point beyond the end
      let limit = fromGregorian 2000 01 01
      exampleSpec
        "DTSTART;TZID=America/New_York:19970902T090000"
        "RRULE:FREQ=DAILY;INTERVAL=10;COUNT=5"
        limit
        dtstart
        rule
        [ WholeLocalTime (fromGregorian 1997 09 02) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 09 12) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 09 22) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 10 02) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 10 12) (WholeTimeOfDay 09 00 00)
        ]
    it "Every day in January, for 3 years" $ do
      -- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
      --
      -- @
      -- Every day in January, for 3 years:
      --
      -- DTSTART;TZID=America/New_York:19980101T090000
      --
      -- RRULE:FREQ=YEARLY;UNTIL=20000131T140000Z;
      --  BYMONTH=1;BYDAY=SU,MO,TU,WE,TH,FR,SA
      -- or
      -- RRULE:FREQ=DAILY;UNTIL=20000131T140000Z;BYMONTH=1
      --
      -- ==> (1998 9:00 AM EST)January 1-31
      --     (1999 9:00 AM EST)January 1-31
      --     (2000 9:00 AM EST)January 1-31
      -- @
      let dtstart = WholeLocalTime (fromGregorian 1998 01 01) (WholeTimeOfDay 09 00 00)
      let rule =
            (makeRecurrenceRule FrequencyYearly)
              { recurrenceRuleUntilCount = Just $ Left $ UntilDateTimeUTC $ wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 2000 01 31) (WholeTimeOfDay 14 00 00)),
                recurrenceRuleByMonth = [ByMonth MonthJanuary],
                recurrenceRuleByDay =
                  [ ByDayEvery Sunday,
                    ByDayEvery Monday,
                    ByDayEvery Tuesday,
                    ByDayEvery Wednesday,
                    ByDayEvery Thursday,
                    ByDayEvery Friday,
                    ByDayEvery Saturday
                  ]
              }
      -- Limit: the set is finite so the limit will just be some point beyond the end
      let limit = fromGregorian 2000 02 01
      let expected =
            S.fromList
              ( do
                  y <- [1998 .. 2000]
                  md <- [1 .. 31]
                  pure $ WholeLocalTime (fromGregorian y 01 md) (WholeTimeOfDay 09 00 00)
              )
      exampleSpec "DTSTART;TZID=America/New_York:19980101T090000" "RRULE:FREQ=YEARLY;UNTIL=20000131T140000Z;BYMONTH=1;BYDAY=SU,MO,TU,WE,TH,FR,SA" limit dtstart rule expected
      let dailyRule =
            (makeRecurrenceRule FrequencyDaily)
              { recurrenceRuleUntilCount = Just $ Left $ UntilDateTimeUTC $ wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 2000 01 31) (WholeTimeOfDay 14 00 00)),
                recurrenceRuleByMonth = [ByMonth MonthJanuary]
              }
      exampleSpec "DTSTART;TZID=America/New_York:19980101T090000" "RRULE:FREQ=DAILY;UNTIL=20000131T140000Z;BYMONTH=1" limit dtstart dailyRule expected
    it "Weekly for 10 occurrences" $ do
      -- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
      --
      -- @
      -- Weekly for 10 occurrences:
      --
      -- DTSTART;TZID=America/New_York:19970902T090000
      -- RRULE:FREQ=WEEKLY;COUNT=10
      --
      -- ==> (1997 9:00 AM EDT) September 2,9,16,23,30;October 7,14,21
      --     (1997 9:00 AM EST) October 28;November 4
      -- @
      let dtstart = WholeLocalTime (fromGregorian 1997 09 02) (WholeTimeOfDay 09 00 00)
      let rule = (makeRecurrenceRule FrequencyWeekly) {recurrenceRuleUntilCount = Just $ Right $ Count 10}
      -- Limit: the set is finite so the limit will just be some point beyond the end
      let limit = fromGregorian 2000 01 01
      exampleSpec
        "DTSTART;TZID=America/New_York:19970902T090000"
        "RRULE:FREQ=WEEKLY;COUNT=10"
        limit
        dtstart
        rule
        [ WholeLocalTime (fromGregorian 1997 09 02) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 09 09) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 09 16) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 09 23) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 09 30) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 10 07) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 10 14) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 10 21) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 10 28) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 11 04) (WholeTimeOfDay 09 00 00)
        ]
    it "Weekly until December 24, 1997" $ do
      -- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
      --
      -- @
      -- Weekly until December 24, 1997:
      --
      -- DTSTART;TZID=America/New_York:19970902T090000
      -- RRULE:FREQ=WEEKLY;UNTIL=19971224T000000Z
      --
      -- ==> (1997 9:00 AM EDT) September 2,9,16,23,30;
      --                        October 7,14,21
      --     (1997 9:00 AM EST) October 28;
      --                        November 4,11,18,25;
      --                        December 2,9,16,23
      -- @
      let dtstart = WholeLocalTime (fromGregorian 1997 09 02) (WholeTimeOfDay 09 00 00)
      let rule = (makeRecurrenceRule FrequencyWeekly) {recurrenceRuleUntilCount = Just $ Left $ UntilDateTimeUTC $ wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1997 12 24) (WholeTimeOfDay 00 00 00))}
      -- Limit: the set is finite so the limit will just be some point beyond the end
      let limit = fromGregorian 2000 01 01
      exampleSpec
        "DTSTART;TZID=America/New_York:19970902T090000"
        "RRULE:FREQ=WEEKLY;UNTIL=19971224T000000Z"
        limit
        dtstart
        rule
        [ WholeLocalTime (fromGregorian 1997 09 02) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 09 09) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 09 16) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 09 23) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 09 30) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 10 07) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 10 14) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 10 21) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 10 28) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 11 04) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 11 11) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 11 18) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 11 25) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 12 02) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 12 09) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 12 16) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 12 23) (WholeTimeOfDay 09 00 00)
        ]
    it "Every other week - forever" $ do
      -- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
      --
      -- @
      -- Every other week - forever:
      --
      -- DTSTART;TZID=America/New_York:19970902T090000
      -- RRULE:FREQ=WEEKLY;INTERVAL=2;WKST=SU
      --
      -- ==> (1997 9:00 AM EDT) September 2,16,30;
      --                        October 14
      --     (1997 9:00 AM EST) October 28;
      --                        November 11,25;
      --                        December 9,23
      --     (1998 9:00 AM EST) January 6,20;
      --                        February 3, 17
      --     ...
      -- @
      let dtstart = WholeLocalTime (fromGregorian 1997 09 02) (WholeTimeOfDay 09 00 00)
      let rule =
            (makeRecurrenceRule FrequencyWeekly)
              { recurrenceRuleInterval = Interval 2,
                recurrenceRuleWeekStart = WeekStart Sunday
              }
      let limit = fromGregorian 1998 02 17
      exampleSpec
        "DTSTART;TZID=America/New_York:19970902T090000"
        "RRULE:FREQ=WEEKLY;INTERVAL=2;WKST=SU"
        limit
        dtstart
        rule
        [ WholeLocalTime (fromGregorian 1997 09 02) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 09 16) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 09 30) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 10 14) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 10 28) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 11 11) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 11 25) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 12 09) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 12 23) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 01 06) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 01 20) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 02 03) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 02 17) (WholeTimeOfDay 09 00 00)
        ]
    it "Weekly on Tuesday and Thursday for five weeks" $ do
      -- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
      --
      -- @
      -- Weekly on Tuesday and Thursday for five weeks:
      --
      -- DTSTART;TZID=America/New_York:19970902T090000
      -- RRULE:FREQ=WEEKLY;UNTIL=19971007T000000Z;WKST=SU;BYDAY=TU,TH
      --
      -- or
      --
      -- RRULE:FREQ=WEEKLY;COUNT=10;WKST=SU;BYDAY=TU,TH
      --
      -- ==> (1997 9:00 AM EDT) September 2,4,9,11,16,18,23,25,30;
      --                        October 2
      -- @
      let dtstart = WholeLocalTime (fromGregorian 1997 09 02) (WholeTimeOfDay 09 00 00)
      let rule1 =
            (makeRecurrenceRule FrequencyWeekly)
              { recurrenceRuleUntilCount = Just $ Left $ UntilDateTimeUTC $ wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1997 10 07) (WholeTimeOfDay 00 00 00)),
                recurrenceRuleWeekStart = WeekStart Sunday,
                recurrenceRuleByDay = [ByDayEvery Tuesday, ByDayEvery Thursday]
              }
      let rule2 =
            (makeRecurrenceRule FrequencyWeekly)
              { recurrenceRuleUntilCount = Just $ Right $ Count 10,
                recurrenceRuleWeekStart = WeekStart Sunday,
                recurrenceRuleByDay = [ByDayEvery Tuesday, ByDayEvery Thursday]
              }
      -- Limit: the set is finite so the limit will just be some point beyond the end
      let limit = fromGregorian 2000 01 01
      shouldConformStrict (propertyContentLineP "DTSTART;TZID=America/New_York:19970902T090000")
        `shouldReturn` DateTimeStartDateTime (DateTimeZoned "America/New_York" dtstart)
      shouldConformStrict (propertyContentLineP "RRULE:FREQ=WEEKLY;UNTIL=19971007T000000Z;WKST=SU;BYDAY=TU,TH")
        `shouldReturn` rule1
      shouldConformStrict (propertyContentLineP "RRULE:FREQ=WEEKLY;COUNT=10;WKST=SU;BYDAY=TU,TH")
        `shouldReturn` rule2
      res1 <- shouldConformStrict $ runRWithoutZones $ recurRecurrenceRuleLocalTimes limit dtstart rule1
      res2 <- shouldConformStrict $ runRWithoutZones $ recurRecurrenceRuleLocalTimes limit dtstart rule2
      res1
        `shouldBe` [ WholeLocalTime (fromGregorian 1997 09 02) (WholeTimeOfDay 09 00 00),
                     WholeLocalTime (fromGregorian 1997 09 04) (WholeTimeOfDay 09 00 00),
                     WholeLocalTime (fromGregorian 1997 09 09) (WholeTimeOfDay 09 00 00),
                     WholeLocalTime (fromGregorian 1997 09 11) (WholeTimeOfDay 09 00 00),
                     WholeLocalTime (fromGregorian 1997 09 16) (WholeTimeOfDay 09 00 00),
                     WholeLocalTime (fromGregorian 1997 09 18) (WholeTimeOfDay 09 00 00),
                     WholeLocalTime (fromGregorian 1997 09 23) (WholeTimeOfDay 09 00 00),
                     WholeLocalTime (fromGregorian 1997 09 25) (WholeTimeOfDay 09 00 00),
                     WholeLocalTime (fromGregorian 1997 09 30) (WholeTimeOfDay 09 00 00),
                     WholeLocalTime (fromGregorian 1997 10 02) (WholeTimeOfDay 09 00 00)
                   ]
      res2 `shouldBe` res1
    it "Every other week on Monday, Wednesday, and Friday until December 24, 1997, starting on Monday, September 1, 1997" $ do
      -- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
      --
      -- @
      -- Every other week on Monday, Wednesday, and Friday until December 24, 1997, starting on Monday, September 1, 1997:
      --
      -- DTSTART;TZID=America/New_York:19970901T090000
      -- RRULE:FREQ=WEEKLY;INTERVAL=2;UNTIL=19971224T000000Z;WKST=SU;
      --  BYDAY=MO,WE,FR
      --
      -- ==> (1997 9:00 AM EDT) September 1,3,5,15,17,19,29;
      --                        October 1,3,13,15,17
      --     (1997 9:00 AM EST) October 27,29,31;
      --                        November 10,12,14,24,26,28;
      --
      --                        December 8,10,12,22
      -- @
      let dtstart = WholeLocalTime (fromGregorian 1997 09 01) (WholeTimeOfDay 09 00 00)
      let rule =
            (makeRecurrenceRule FrequencyWeekly)
              { recurrenceRuleInterval = Interval 2,
                recurrenceRuleUntilCount = Just $ Left $ UntilDateTimeUTC $ wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1997 12 24) (WholeTimeOfDay 00 00 00)),
                recurrenceRuleWeekStart = WeekStart Sunday,
                recurrenceRuleByDay =
                  [ ByDayEvery Monday,
                    ByDayEvery Wednesday,
                    ByDayEvery Friday
                  ]
              }
      -- Limit: the set is finite so the limit will just be some point beyond the end
      let limit = fromGregorian 2000 01 01
      exampleSpec
        "DTSTART;TZID=America/New_York:19970901T090000"
        "RRULE:FREQ=WEEKLY;INTERVAL=2;UNTIL=19971224T000000Z;WKST=SU;BYDAY=MO,WE,FR"
        limit
        dtstart
        rule
        [ WholeLocalTime (fromGregorian 1997 09 01) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 09 03) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 09 05) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 09 15) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 09 17) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 09 19) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 09 29) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 10 01) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 10 03) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 10 13) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 10 15) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 10 17) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 10 27) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 10 29) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 10 31) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 11 10) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 11 12) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 11 14) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 11 24) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 11 26) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 11 28) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 12 08) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 12 10) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 12 12) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 12 22) (WholeTimeOfDay 09 00 00)
        ]
    it "Every other week on Tuesday and Thursday, for 8 occurrences" $ do
      -- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
      --
      -- @
      -- Every other week on Tuesday and Thursday, for 8 occurrences:
      --
      -- DTSTART;TZID=America/New_York:19970902T090000
      -- RRULE:FREQ=WEEKLY;INTERVAL=2;COUNT=8;WKST=SU;BYDAY=TU,TH
      --
      -- ==> (1997 9:00 AM EDT) September 2,4,16,18,30;
      --                        October 2,14,16
      -- @
      let dtstart = WholeLocalTime (fromGregorian 1997 09 02) (WholeTimeOfDay 09 00 00)
      let rule =
            (makeRecurrenceRule FrequencyWeekly)
              { recurrenceRuleInterval = Interval 2,
                recurrenceRuleUntilCount = Just $ Right $ Count 8,
                recurrenceRuleWeekStart = WeekStart Sunday,
                recurrenceRuleByDay = [ByDayEvery Tuesday, ByDayEvery Thursday]
              }
      -- Limit: the set is finite so the limit will just be some point beyond the end
      let limit = fromGregorian 2000 01 01
      exampleSpec
        "DTSTART;TZID=America/New_York:19970902T090000"
        "RRULE:FREQ=WEEKLY;INTERVAL=2;COUNT=8;WKST=SU;BYDAY=TU,TH"
        limit
        dtstart
        rule
        [ WholeLocalTime (fromGregorian 1997 09 02) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 09 04) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 09 16) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 09 18) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 09 30) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 10 02) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 10 14) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 10 16) (WholeTimeOfDay 09 00 00)
        ]
    it "Monthly on the first Friday for 10 occurrences" $ do
      -- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
      --
      -- @
      -- Monthly on the first Friday for 10 occurrences:
      --
      -- DTSTART;TZID=America/New_York:19970905T090000
      -- RRULE:FREQ=MONTHLY;COUNT=10;BYDAY=1FR
      --
      -- ==> (1997 9:00 AM EDT) September 5;October 3
      --     (1997 9:00 AM EST) November 7;December 5
      --     (1998 9:00 AM EST) January 2;February 6;March 6;April 3
      --     (1998 9:00 AM EDT) May 1;June 5
      -- @
      let dtstart = WholeLocalTime (fromGregorian 1997 09 05) (WholeTimeOfDay 09 00 00)
      let rule =
            (makeRecurrenceRule FrequencyMonthly)
              { recurrenceRuleUntilCount = Just $ Right $ Count 10,
                recurrenceRuleByDay = [ByDaySpecific 1 Friday]
              }
      -- Limit: the set is finite so the limit will just be some point beyond the end
      let limit = fromGregorian 2000 01 01
      exampleSpec
        "DTSTART;TZID=America/New_York:19970905T090000"
        "RRULE:FREQ=MONTHLY;COUNT=10;BYDAY=1FR"
        limit
        dtstart
        rule
        [ WholeLocalTime (fromGregorian 1997 09 05) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 10 03) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 11 07) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 12 05) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 01 02) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 02 06) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 03 06) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 04 03) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 05 01) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 06 05) (WholeTimeOfDay 09 00 00)
        ]
    it "Monthly on the first Friday until December 24, 1997" $ do
      -- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
      --
      -- @
      -- Monthly on the first Friday until December 24, 1997:
      --
      -- DTSTART;TZID=America/New_York:19970905T090000
      -- RRULE:FREQ=MONTHLY;UNTIL=19971224T000000Z;BYDAY=1FR
      --
      -- ==> (1997 9:00 AM EDT) September 5; October 3
      --     (1997 9:00 AM EST) November 7; December 5
      -- @
      let dtstart = WholeLocalTime (fromGregorian 1997 09 05) (WholeTimeOfDay 09 00 00)
      let rule =
            (makeRecurrenceRule FrequencyMonthly)
              { recurrenceRuleUntilCount = Just $ Left $ UntilDateTimeUTC $ wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1997 12 24) (WholeTimeOfDay 00 00 00)),
                recurrenceRuleByDay = [ByDaySpecific 1 Friday]
              }
      -- Limit: the set is finite so the limit will just be some point beyond the end
      let limit = fromGregorian 2000 01 01
      exampleSpec
        "DTSTART;TZID=America/New_York:19970905T090000"
        "RRULE:FREQ=MONTHLY;UNTIL=19971224T000000Z;BYDAY=1FR"
        limit
        dtstart
        rule
        [ WholeLocalTime (fromGregorian 1997 09 05) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 10 03) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 11 07) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 12 05) (WholeTimeOfDay 09 00 00)
        ]
    it "Every other month on the first and last Sunday of the month for 10 occurrences" $ do
      -- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
      --
      -- @
      -- Every other month on the first and last Sunday of the month for 10 occurrences:
      --
      -- DTSTART;TZID=America/New_York:19970907T090000
      -- RRULE:FREQ=MONTHLY;INTERVAL=2;COUNT=10;BYDAY=1SU,-1SU
      --
      -- ==> (1997 9:00 AM EDT) September 7,28
      --     (1997 9:00 AM EST) November 2,30
      --     (1998 9:00 AM EST) January 4,25;March 1,29
      --     (1998 9:00 AM EDT) May 3,31
      -- @
      let dtstart = WholeLocalTime (fromGregorian 1997 09 07) (WholeTimeOfDay 09 00 00)
      let rule =
            (makeRecurrenceRule FrequencyMonthly)
              { recurrenceRuleInterval = Interval 2,
                recurrenceRuleUntilCount = Just $ Right $ Count 10,
                recurrenceRuleByDay = [ByDaySpecific 1 Sunday, ByDaySpecific (-1) Sunday]
              }
      -- Limit: the set is finite so the limit will just be some point beyond the end
      let limit = fromGregorian 2000 01 01
      exampleSpec
        "DTSTART;TZID=America/New_York:19970907T090000"
        "RRULE:FREQ=MONTHLY;INTERVAL=2;COUNT=10;BYDAY=1SU,-1SU"
        limit
        dtstart
        rule
        [ WholeLocalTime (fromGregorian 1997 09 07) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 09 28) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 11 02) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 11 30) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 01 04) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 01 25) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 03 01) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 03 29) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 05 03) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 05 31) (WholeTimeOfDay 09 00 00)
        ]
    it "Monthly on the second-to-last Monday of the month for 6 months" $ do
      -- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
      --
      -- @
      -- Monthly on the second-to-last Monday of the month for 6 months:
      --
      -- DTSTART;TZID=America/New_York:19970922T090000
      -- RRULE:FREQ=MONTHLY;COUNT=6;BYDAY=-2MO
      --
      -- ==> (1997 9:00 AM EDT) September 22;October 20
      --     (1997 9:00 AM EST) November 17;December 22
      --     (1998 9:00 AM EST) January 19;February 16
      -- @
      let dtstart = WholeLocalTime (fromGregorian 1997 09 22) (WholeTimeOfDay 09 00 00)
      let rule =
            (makeRecurrenceRule FrequencyMonthly)
              { recurrenceRuleUntilCount = Just $ Right $ Count 6,
                recurrenceRuleByDay = [ByDaySpecific (-2) Monday]
              }
      -- Limit: the set is finite so the limit will just be some point beyond the end
      let limit = fromGregorian 2000 01 01
      exampleSpec
        "DTSTART;TZID=America/New_York:19970922T090000"
        "RRULE:FREQ=MONTHLY;COUNT=6;BYDAY=-2MO"
        limit
        dtstart
        rule
        [ WholeLocalTime (fromGregorian 1997 09 22) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 10 20) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 11 17) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 12 22) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 01 19) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 02 16) (WholeTimeOfDay 09 00 00)
        ]
    it "Monthly on the third-to-the-last day of the month, forever" $ do
      -- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
      --
      -- @
      -- Monthly on the third-to-the-last day of the month, forever:
      --
      -- DTSTART;TZID=America/New_York:19970928T090000
      -- RRULE:FREQ=MONTHLY;BYMONTHDAY=-3
      --
      -- ==> (1997 9:00 AM EDT) September 28
      --     (1997 9:00 AM EST) October 29;November 28;December 29
      --     (1998 9:00 AM EST) January 29;February 26
      --     ...
      -- @
      let dtstart = WholeLocalTime (fromGregorian 1997 09 28) (WholeTimeOfDay 09 00 00)
      let rule = (makeRecurrenceRule FrequencyMonthly) {recurrenceRuleByMonthDay = [ByMonthDay (-3)]}
      let limit = fromGregorian 1998 02 27
      exampleSpec
        "DTSTART;TZID=America/New_York:19970928T090000"
        "RRULE:FREQ=MONTHLY;BYMONTHDAY=-3"
        limit
        dtstart
        rule
        [ WholeLocalTime (fromGregorian 1997 09 28) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 10 29) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 11 28) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 12 29) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 01 29) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 02 26) (WholeTimeOfDay 09 00 00)
        ]
    it "Monthly on the 2nd and 15th of the month for 10 occurrences" $ do
      -- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
      --
      -- @
      -- Monthly on the 2nd and 15th of the month for 10 occurrences:
      --
      -- DTSTART;TZID=America/New_York:19970902T090000
      -- RRULE:FREQ=MONTHLY;COUNT=10;BYMONTHDAY=2,15
      --
      -- ==> (1997 9:00 AM EDT) September 2,15;October 2,15
      --     (1997 9:00 AM EST) November 2,15;December 2,15
      --     (1998 9:00 AM EST) January 2,15
      -- @
      let dtstart = WholeLocalTime (fromGregorian 1997 09 02) (WholeTimeOfDay 09 00 00)
      let rule =
            (makeRecurrenceRule FrequencyMonthly)
              { recurrenceRuleUntilCount = Just $ Right $ Count 10,
                recurrenceRuleByMonthDay = [ByMonthDay 2, ByMonthDay 15]
              }
      -- Limit: the set is finite so the limit will just be some point beyond the end
      let limit = fromGregorian 2000 01 01
      exampleSpec
        "DTSTART;TZID=America/New_York:19970902T090000"
        "RRULE:FREQ=MONTHLY;COUNT=10;BYMONTHDAY=2,15"
        limit
        dtstart
        rule
        [ WholeLocalTime (fromGregorian 1997 09 02) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 09 15) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 10 02) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 10 15) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 11 02) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 11 15) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 12 02) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 12 15) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 01 02) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 01 15) (WholeTimeOfDay 09 00 00)
        ]
    it "Monthly on the first and last day of the month for 10 occurrences" $ do
      -- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
      --
      -- @
      -- Monthly on the first and last day of the month for 10 occurrences:
      --
      -- DTSTART;TZID=America/New_York:19970930T090000
      -- RRULE:FREQ=MONTHLY;COUNT=10;BYMONTHDAY=1,-1
      --
      -- ==> (1997 9:00 AM EDT) September 30;October 1
      --     (1997 9:00 AM EST) October 31;November 1,30;December 1,31
      --     (1998 9:00 AM EST) January 1,31;February 1
      -- @
      let dtstart = WholeLocalTime (fromGregorian 1997 09 30) (WholeTimeOfDay 09 00 00)
      let rule =
            (makeRecurrenceRule FrequencyMonthly)
              { recurrenceRuleUntilCount = Just $ Right $ Count 10,
                recurrenceRuleByMonthDay = [ByMonthDay 1, ByMonthDay (-1)]
              }
      let limit = fromGregorian 1998 02 02
      exampleSpec
        "DTSTART;TZID=America/New_York:19970930T090000"
        "RRULE:FREQ=MONTHLY;COUNT=10;BYMONTHDAY=1,-1"
        limit
        dtstart
        rule
        [ WholeLocalTime (fromGregorian 1997 09 30) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 10 01) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 10 31) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 11 01) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 11 30) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 12 01) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 12 31) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 01 01) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 01 31) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 02 01) (WholeTimeOfDay 09 00 00)
        ]
    it "Every 18 months on the 10th thru 15th of the month for 10 occurrences" $ do
      -- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
      --
      -- @
      -- Every 18 months on the 10th thru 15th of the month for 10 occurrences:
      --
      -- DTSTART;TZID=America/New_York:19970910T090000
      -- RRULE:FREQ=MONTHLY;INTERVAL=18;COUNT=10;BYMONTHDAY=10,11,12,
      --  13,14,15
      --
      -- ==> (1997 9:00 AM EDT) September 10,11,12,13,14,15
      --     (1999 9:00 AM EST) March 10,11,12,13
      -- @
      let dtstart = WholeLocalTime (fromGregorian 1997 09 10) (WholeTimeOfDay 09 00 00)
      let rule =
            (makeRecurrenceRule FrequencyMonthly)
              { recurrenceRuleInterval = Interval 18,
                recurrenceRuleUntilCount = Just $ Right $ Count 10,
                recurrenceRuleByMonthDay =
                  [ ByMonthDay 10,
                    ByMonthDay 11,
                    ByMonthDay 12,
                    ByMonthDay 13,
                    ByMonthDay 14,
                    ByMonthDay 15
                  ]
              }
      -- Limit: the set is finite so the limit will just be some point beyond the end
      let limit = fromGregorian 2000 01 01
      exampleSpec
        "DTSTART;TZID=America/New_York:19970910T090000"
        "RRULE:FREQ=MONTHLY;INTERVAL=18;COUNT=10;BYMONTHDAY=10,11,12,13,14,15"
        limit
        dtstart
        rule
        [ WholeLocalTime (fromGregorian 1997 09 10) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 09 11) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 09 12) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 09 13) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 09 14) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 09 15) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1999 03 10) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1999 03 11) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1999 03 12) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1999 03 13) (WholeTimeOfDay 09 00 00)
        ]
    it "Every Tuesday, every other month" $ do
      -- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
      --
      -- @
      -- Every Tuesday, every other month:
      --
      -- DTSTART;TZID=America/New_York:19970902T090000
      -- RRULE:FREQ=MONTHLY;INTERVAL=2;BYDAY=TU
      --
      -- ==> (1997 9:00 AM EDT) September 2,9,16,23,30
      --     (1997 9:00 AM EST) November 4,11,18,25
      --     (1998 9:00 AM EST) January 6,13,20,27;March 3,10,17,24,31
      --     ...
      -- @
      let dtstart = WholeLocalTime (fromGregorian 1997 09 02) (WholeTimeOfDay 09 00 00)
      let rule =
            (makeRecurrenceRule FrequencyMonthly)
              { recurrenceRuleInterval = Interval 2,
                recurrenceRuleByDay = [ByDayEvery Tuesday]
              }
      let limit = fromGregorian 1998 04 01
      exampleSpec
        "DTSTART;TZID=America/New_York:19970902T090000"
        "RRULE:FREQ=MONTHLY;INTERVAL=2;BYDAY=TU"
        limit
        dtstart
        rule
        [ WholeLocalTime (fromGregorian 1997 09 02) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 09 09) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 09 16) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 09 23) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 09 30) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 11 04) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 11 11) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 11 18) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 11 25) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 01 06) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 01 13) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 01 20) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 01 27) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 03 03) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 03 10) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 03 17) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 03 24) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 03 31) (WholeTimeOfDay 09 00 00)
        ]
    it "Yearly in June and July for 10 occurrences" $ do
      -- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
      --
      -- @
      -- Yearly in June and July for 10 occurrences:
      --
      -- DTSTART;TZID=America/New_York:19970610T090000
      -- RRULE:FREQ=YEARLY;COUNT=10;BYMONTH=6,7
      --
      -- ==> (1997 9:00 AM EDT) June 10;July 10
      --     (1998 9:00 AM EDT) June 10;July 10
      --     (1999 9:00 AM EDT) June 10;July 10
      --     (2000 9:00 AM EDT) June 10;July 10
      --     (2001 9:00 AM EDT) June 10;July 10
      --
      --   Note: Since none of the BYDAY, BYMONTHDAY, or BYYEARDAY
      --   components are specified, the day is gotten from "DTSTART".
      -- @
      let dtstart = WholeLocalTime (fromGregorian 1997 06 10) (WholeTimeOfDay 09 00 00)
      let rule =
            (makeRecurrenceRule FrequencyYearly)
              { recurrenceRuleUntilCount = Just $ Right $ Count 10,
                recurrenceRuleByMonth = [ByMonth MonthJune, ByMonth MonthJuly]
              }
      -- Limit: the set is finite so the limit will just be some point beyond the end
      let limit = fromGregorian 2020 00 00
      exampleSpec
        "DTSTART;TZID=America/New_York:19970610T090000"
        "RRULE:FREQ=YEARLY;COUNT=10;BYMONTH=6,7"
        limit
        dtstart
        rule
        [ WholeLocalTime (fromGregorian 1997 06 10) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 07 10) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 06 10) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 07 10) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1999 06 10) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1999 07 10) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 2000 06 10) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 2000 07 10) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 2001 06 10) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 2001 07 10) (WholeTimeOfDay 09 00 00)
        ]
    it "Every other year on January, February, and March for 10 occurrences" $ do
      -- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
      --
      -- @
      -- Every other year on January, February, and March for 10 occurrences:
      --
      -- DTSTART;TZID=America/New_York:19970310T090000
      -- RRULE:FREQ=YEARLY;INTERVAL=2;COUNT=10;BYMONTH=1,2,3
      --
      -- ==> (1997 9:00 AM EST) March 10
      --     (1999 9:00 AM EST) January 10;February 10;March 10
      --     (2001 9:00 AM EST) January 10;February 10;March 10
      --     (2003 9:00 AM EST) January 10;February 10;March 10
      -- @
      let dtstart = WholeLocalTime (fromGregorian 1997 03 10) (WholeTimeOfDay 09 00 00)
      let rule =
            (makeRecurrenceRule FrequencyYearly)
              { recurrenceRuleInterval = Interval 2,
                recurrenceRuleUntilCount = Just $ Right $ Count 10,
                recurrenceRuleByMonth = [ByMonth MonthJanuary, ByMonth MonthFebruary, ByMonth MonthMarch]
              }
      -- Limit: the set is finite so the limit will just be some point beyond the end
      let limit = fromGregorian 2020 00 00
      exampleSpec
        "DTSTART;TZID=America/New_York:19970310T090000"
        "RRULE:FREQ=YEARLY;INTERVAL=2;COUNT=10;BYMONTH=1,2,3"
        limit
        dtstart
        rule
        [ WholeLocalTime (fromGregorian 1997 03 10) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1999 01 10) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1999 02 10) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1999 03 10) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 2001 01 10) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 2001 02 10) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 2001 03 10) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 2003 01 10) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 2003 02 10) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 2003 03 10) (WholeTimeOfDay 09 00 00)
        ]
    it "Every third year on the 1st, 100th, and 200th day for 10 occurrences" $ do
      -- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
      --
      -- @
      -- Every third year on the 1st, 100th, and 200th day for 10 occurrences:
      --
      -- DTSTART;TZID=America/New_York:19970101T090000
      -- RRULE:FREQ=YEARLY;INTERVAL=3;COUNT=10;BYYEARDAY=1,100,200
      --
      -- ==> (1997 9:00 AM EST) January 1
      --     (1997 9:00 AM EDT) April 10;July 19
      --     (2000 9:00 AM EST) January 1
      --     (2000 9:00 AM EDT) April 9;July 18
      --     (2003 9:00 AM EST) January 1
      --     (2003 9:00 AM EDT) April 10;July 19
      --     (2006 9:00 AM EST) January 1
      -- @
      let dtstart = WholeLocalTime (fromGregorian 1997 01 01) (WholeTimeOfDay 09 00 00)
      let rule =
            (makeRecurrenceRule FrequencyYearly)
              { recurrenceRuleInterval = Interval 3,
                recurrenceRuleUntilCount = Just $ Right $ Count 10,
                recurrenceRuleByYearDay =
                  [ ByYearDay 1,
                    ByYearDay 100,
                    ByYearDay 200
                  ]
              }
      -- Limit: the set is finite so the limit will just be some point beyond the end
      let limit = fromGregorian 2020 00 00
      exampleSpec
        "DTSTART;TZID=America/New_York:19970101T090000"
        "RRULE:FREQ=YEARLY;INTERVAL=3;COUNT=10;BYYEARDAY=1,100,200"
        limit
        dtstart
        rule
        [ WholeLocalTime (fromGregorian 1997 01 01) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 04 10) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 07 19) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 2000 01 01) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 2000 04 09) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 2000 07 18) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 2003 01 01) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 2003 04 10) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 2003 07 19) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 2006 01 01) (WholeTimeOfDay 09 00 00)
        ]
    it "Every 20th Monday of the year, forever" $ do
      -- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
      --
      -- @
      -- Every 20th Monday of the year, forever:
      --
      -- DTSTART;TZID=America/New_York:19970519T090000
      -- RRULE:FREQ=YEARLY;BYDAY=20MO
      --
      -- ==> (1997 9:00 AM EDT) May 19
      --     (1998 9:00 AM EDT) May 18
      --     (1999 9:00 AM EDT) May 17
      --     ...
      -- @
      let dtstart = WholeLocalTime (fromGregorian 1997 05 19) (WholeTimeOfDay 09 00 00)
      let rule =
            (makeRecurrenceRule FrequencyYearly)
              { recurrenceRuleByDay = [ByDaySpecific 20 Monday]
              }
      let limit = fromGregorian 1999 05 18
      exampleSpec
        "DTSTART;TZID=America/New_York:19970519T090000"
        "RRULE:FREQ=YEARLY;BYDAY=20MO"
        limit
        dtstart
        rule
        [ WholeLocalTime (fromGregorian 1997 05 19) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 05 18) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1999 05 17) (WholeTimeOfDay 09 00 00)
        ]
    it "Monday of week number 20 (where the default start of the week is Monday), forever" $ do
      -- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
      --
      -- @
      -- Monday of week number 20 (where the default start of the week is Monday), forever:
      --
      -- DTSTART;TZID=America/New_York:19970512T090000
      -- RRULE:FREQ=YEARLY;BYWEEKNO=20;BYDAY=MO
      --
      -- ==> (1997 9:00 AM EDT) May 12
      --     (1998 9:00 AM EDT) May 11
      --     (1999 9:00 AM EDT) May 17
      --     ...
      -- @
      let dtstart = WholeLocalTime (fromGregorian 1997 05 12) (WholeTimeOfDay 09 00 00)
      let rule =
            (makeRecurrenceRule FrequencyYearly)
              { recurrenceRuleByWeekNo = [ByWeekNo 20],
                recurrenceRuleByDay = [ByDayEvery Monday]
              }
      let limit = fromGregorian 1999 05 18
      exampleSpec
        "DTSTART;TZID=America/New_York:19970512T090000"
        "RRULE:FREQ=YEARLY;BYWEEKNO=20;BYDAY=MO"
        limit
        dtstart
        rule
        [ WholeLocalTime (fromGregorian 1997 05 12) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 05 11) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1999 05 17) (WholeTimeOfDay 09 00 00)
        ]
    it "Every Thursday in March, forever" $ do
      -- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
      --
      -- @
      -- Every Thursday in March, forever:
      --
      -- DTSTART;TZID=America/New_York:19970313T090000
      -- RRULE:FREQ=YEARLY;BYMONTH=3;BYDAY=TH
      --
      -- ==> (1997 9:00 AM EST) March 13,20,27
      --     (1998 9:00 AM EST) March 5,12,19,26
      --     (1999 9:00 AM EST) March 4,11,18,25
      --     ...
      -- @
      let dtstart = WholeLocalTime (fromGregorian 1997 03 13) (WholeTimeOfDay 09 00 00)
      let rule =
            (makeRecurrenceRule FrequencyYearly)
              { recurrenceRuleByMonth = [ByMonth MonthMarch],
                recurrenceRuleByDay = [ByDayEvery Thursday]
              }
      let limit = fromGregorian 1999 03 26
      exampleSpec
        "DTSTART;TZID=America/New_York:19970313T090000"
        "RRULE:FREQ=YEARLY;BYMONTH=3;BYDAY=TH"
        limit
        dtstart
        rule
        [ WholeLocalTime (fromGregorian 1997 03 13) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 03 20) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 03 27) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 03 05) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 03 12) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 03 19) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 03 26) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1999 03 04) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1999 03 11) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1999 03 18) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1999 03 25) (WholeTimeOfDay 09 00 00)
        ]
    it "Every Thursday, but only during June, July, and August, forever" $ do
      -- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
      --
      -- @
      -- Every Thursday, but only during June, July, and August, forever:
      --
      -- DTSTART;TZID=America/New_York:19970605T090000
      -- RRULE:FREQ=YEARLY;BYDAY=TH;BYMONTH=6,7,8
      --
      -- ==> (1997 9:00 AM EDT) June 5,12,19,26;July 3,10,17,24,31;
      --                        August 7,14,21,28
      --     (1998 9:00 AM EDT) June 4,11,18,25;July 2,9,16,23,30;
      --                        August 6,13,20,27
      --     (1999 9:00 AM EDT) June 3,10,17,24;July 1,8,15,22,29;
      --                        August 5,12,19,26
      --     ...
      -- @
      let dtstart = WholeLocalTime (fromGregorian 1997 06 05) (WholeTimeOfDay 09 00 00)
      let rule =
            (makeRecurrenceRule FrequencyYearly)
              { recurrenceRuleByDay = [ByDayEvery Thursday],
                recurrenceRuleByMonth = [ByMonth MonthJune, ByMonth MonthJuly, ByMonth MonthAugust]
              }
      -- Limit: the set is finite so the limit will just be some point beyond the end
      let limit = fromGregorian 2000 00 00
      exampleSpec
        "DTSTART;TZID=America/New_York:19970605T090000"
        "RRULE:FREQ=YEARLY;BYDAY=TH;BYMONTH=6,7,8"
        limit
        dtstart
        rule
        [ WholeLocalTime (fromGregorian 1997 06 05) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 06 12) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 06 19) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 06 26) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 07 03) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 07 10) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 07 17) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 07 24) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 07 31) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 08 07) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 08 14) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 08 21) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 08 28) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 06 04) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 06 11) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 06 18) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 06 25) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 07 02) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 07 09) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 07 16) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 07 23) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 07 30) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 08 06) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 08 13) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 08 20) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 08 27) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1999 06 03) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1999 06 10) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1999 06 17) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1999 06 24) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1999 07 01) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1999 07 08) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1999 07 15) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1999 07 22) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1999 07 29) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1999 08 05) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1999 08 12) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1999 08 19) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1999 08 26) (WholeTimeOfDay 09 00 00)
        ]

    it "Every Friday the 13th, forever, without its EXDATE" $ do
      -- This example also has an EXDATE that excludes the DTSTART.
      -- This module only tests recurrence rules, so the DTSTART is still an
      -- instance here.
      -- ICal.RecurrenceSpec tests the example as a whole.
      let dtstart = WholeLocalTime (fromGregorian 1997 09 02) (WholeTimeOfDay 09 00 00)
      let rule =
            (makeRecurrenceRule FrequencyMonthly)
              { recurrenceRuleByDay = [ByDayEvery Friday],
                recurrenceRuleByMonthDay = [ByMonthDay 13]
              }
      let limit = fromGregorian 2000 10 14
      exampleSpec
        "DTSTART;TZID=America/New_York:19970902T090000"
        "RRULE:FREQ=MONTHLY;BYDAY=FR;BYMONTHDAY=13"
        limit
        dtstart
        rule
        [ WholeLocalTime (fromGregorian 1997 09 02) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 02 13) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 03 13) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 11 13) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1999 08 13) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 2000 10 13) (WholeTimeOfDay 09 00 00)
        ]

    it "Every Friday the 13th, forever, erratum 5920" $ do
      -- Based on [Erratum 5920](https://www.rfc-editor.org/errata/eid5920)
      --
      -- @
      -- Every Friday the 13th, forever:
      --
      --        DTSTART;TZID=America/New_York:19980213T090000
      --        RRULE:FREQ=MONTHLY;BYDAY=FR;BYMONTHDAY=13
      --
      --        ==> (1998 9:00 AM EST) February 13;March 13;November 13
      --            (1999 9:00 AM EDT) August 13
      --            (2000 9:00 AM EDT) October 13
      --            ...
      -- @
      --
      -- We test both the original and the corrected version because they are
      -- both considered valid.
      let dtstart = WholeLocalTime (fromGregorian 1998 02 13) (WholeTimeOfDay 09 00 00)
      let rule =
            (makeRecurrenceRule FrequencyMonthly)
              { recurrenceRuleByDay = [ByDayEvery Friday],
                recurrenceRuleByMonthDay = [ByMonthDay 13]
              }
      let limit = fromGregorian 2000 10 14
      exampleSpec
        "DTSTART;TZID=America/New_York:19980213T090000"
        "RRULE:FREQ=MONTHLY;BYDAY=FR;BYMONTHDAY=13"
        limit
        dtstart
        rule
        [ WholeLocalTime (fromGregorian 1998 02 13) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 03 13) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 11 13) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1999 08 13) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 2000 10 13) (WholeTimeOfDay 09 00 00)
        ]

    it "The first Saturday that follows the first Sunday of the month, forever" $ do
      -- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
      --
      -- @
      -- The first Saturday that follows the first Sunday of the month, forever:
      --
      -- DTSTART;TZID=America/New_York:19970913T090000
      -- RRULE:FREQ=MONTHLY;BYDAY=SA;BYMONTHDAY=7,8,9,10,11,12,13
      --
      -- ==> (1997 9:00 AM EDT) September 13;October 11
      --     (1997 9:00 AM EST) November 8;December 13
      --     (1998 9:00 AM EST) January 10;February 7;March 7
      --     (1998 9:00 AM EDT) April 11;May 9;June 13...
      --     ...
      -- @
      let dtstart = WholeLocalTime (fromGregorian 1997 09 13) (WholeTimeOfDay 09 00 00)
      let rule =
            (makeRecurrenceRule FrequencyMonthly)
              { recurrenceRuleByDay = [ByDayEvery Saturday],
                recurrenceRuleByMonthDay =
                  [ ByMonthDay 7,
                    ByMonthDay 8,
                    ByMonthDay 9,
                    ByMonthDay 9,
                    ByMonthDay 10,
                    ByMonthDay 11,
                    ByMonthDay 12,
                    ByMonthDay 13
                  ]
              }
      let limit = fromGregorian 1998 06 14
      exampleSpec
        "DTSTART;TZID=America/New_York:19970913T090000"
        "RRULE:FREQ=MONTHLY;BYDAY=SA;BYMONTHDAY=7,8,9,10,11,12,13"
        limit
        dtstart
        rule
        [ WholeLocalTime (fromGregorian 1997 09 13) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 10 11) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 11 08) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 12 13) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 01 10) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 02 07) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 03 07) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 04 11) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 05 09) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 06 13) (WholeTimeOfDay 09 00 00)
        ]
    it "Every 4 years, the first Tuesday after a Monday in November, forever (U.S. Presidential Election day)" $ do
      -- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
      --
      -- @
      -- Every 4 years, the first Tuesday after a Monday in November, forever (U.S. Presidential Election day):
      --
      -- DTSTART;TZID=America/New_York:19961105T090000
      -- RRULE:FREQ=YEARLY;INTERVAL=4;BYMONTH=11;BYDAY=TU;
      --  BYMONTHDAY=2,3,4,5,6,7,8
      --
      --  ==> (1996 9:00 AM EST) November 5
      --      (2000 9:00 AM EST) November 7
      --      (2004 9:00 AM EST) November 2
      --      ...
      -- @
      let dtstart = WholeLocalTime (fromGregorian 1996 11 05) (WholeTimeOfDay 09 00 00)
      let rule =
            (makeRecurrenceRule FrequencyYearly)
              { recurrenceRuleInterval = Interval 4,
                recurrenceRuleByMonth = [ByMonth MonthNovember],
                recurrenceRuleByDay = [ByDayEvery Tuesday],
                recurrenceRuleByMonthDay =
                  [ ByMonthDay 2,
                    ByMonthDay 3,
                    ByMonthDay 4,
                    ByMonthDay 5,
                    ByMonthDay 6,
                    ByMonthDay 7,
                    ByMonthDay 8
                  ]
              }
      let limit = fromGregorian 2004 11 03
      exampleSpec
        "DTSTART;TZID=America/New_York:19961105T090000"
        "RRULE:FREQ=YEARLY;INTERVAL=4;BYMONTH=11;BYDAY=TU;BYMONTHDAY=2,3,4,5,6,7,8"
        limit
        dtstart
        rule
        [ WholeLocalTime (fromGregorian 1996 11 05) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 2000 11 07) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 2004 11 02) (WholeTimeOfDay 09 00 00)
        ]
    it "The third instance into the month of one of Tuesday, Wednesday, or Thursday, for the next 3 months" $ do
      -- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
      --
      -- @
      -- The third instance into the month of one of Tuesday, Wednesday, or Thursday, for the next 3 months:
      --
      -- DTSTART;TZID=America/New_York:19970904T090000
      -- RRULE:FREQ=MONTHLY;COUNT=3;BYDAY=TU,WE,TH;BYSETPOS=3
      --
      -- ==> (1997 9:00 AM EDT) September 4;October 7
      --     (1997 9:00 AM EST) November 6
      -- @
      let dtstart = WholeLocalTime (fromGregorian 1997 09 04) (WholeTimeOfDay 09 00 00)
      let rule =
            (makeRecurrenceRule FrequencyMonthly)
              { recurrenceRuleUntilCount = Just $ Right $ Count 3,
                recurrenceRuleByDay =
                  [ ByDayEvery Tuesday,
                    ByDayEvery Wednesday,
                    ByDayEvery Thursday
                  ],
                recurrenceRuleBySetPos = [BySetPos 3]
              }
      -- Limit: the set is finite so the limit will just be some point beyond the end
      let limit = fromGregorian 2000 00 00
      exampleSpec
        "DTSTART;TZID=America/New_York:19970904T090000"
        "RRULE:FREQ=MONTHLY;COUNT=3;BYDAY=TU,WE,TH;BYSETPOS=3"
        limit
        dtstart
        rule
        [ WholeLocalTime (fromGregorian 1997 09 04) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 10 07) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 11 06) (WholeTimeOfDay 09 00 00)
        ]
    it "The second-to-last weekday of the month" $ do
      -- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
      --
      -- @
      -- The second-to-last weekday of the month:
      --
      -- DTSTART;TZID=America/New_York:19970929T090000
      -- RRULE:FREQ=MONTHLY;BYDAY=MO,TU,WE,TH,FR;BYSETPOS=-2
      --
      -- ==> (1997 9:00 AM EDT) September 29
      --     (1997 9:00 AM EST) October 30;November 27;December 30
      --     (1998 9:00 AM EST) January 29;February 26;March 30
      --     ...
      -- @
      let dtstart = WholeLocalTime (fromGregorian 1997 09 29) (WholeTimeOfDay 09 00 00)
      let rule =
            (makeRecurrenceRule FrequencyMonthly)
              { recurrenceRuleByDay =
                  [ ByDayEvery Monday,
                    ByDayEvery Tuesday,
                    ByDayEvery Wednesday,
                    ByDayEvery Thursday,
                    ByDayEvery Friday
                  ],
                recurrenceRuleBySetPos = [BySetPos (-2)]
              }
      let limit = fromGregorian 1998 04 01
      exampleSpec
        "DTSTART;TZID=America/New_York:19970929T090000"
        "RRULE:FREQ=MONTHLY;BYDAY=MO,TU,WE,TH,FR;BYSETPOS=-2"
        limit
        dtstart
        rule
        [ WholeLocalTime (fromGregorian 1997 09 29) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 10 30) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 11 27) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 12 30) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 01 29) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 02 26) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1998 03 30) (WholeTimeOfDay 09 00 00)
        ]
    -- This one cannot be expressed here.  DTSTART is in America/New_York and the
    -- UNTIL is in UTC, as the spec requires for a zoned DTSTART, but
    -- 'recurRecurrenceRuleLocalTimes' is handed a bare 'LocalTime' and has no
    -- time zone to compare the two in, so the 18:00 and 21:00 instances survive.
    --
    -- ICal.RecurrenceSpec covers it through 'recurEvents', where the calendar
    -- supplies the time zone.
    --
    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- If the "DTSTART" property is specified as a date with UTC time or a
    -- date with local time and time zone reference, then the UNTIL rule
    -- part MUST be specified as a date with UTC time.
    -- @
    xit "Every 3 hours from 9:00 AM to 5:00 PM on a specific day" $ do
      -- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
      --
      -- @
      -- Every 3 hours from 9:00 AM to 5:00 PM on a specific day:
      --
      --  DTSTART;TZID=America/New_York:19970902T090000
      --  RRULE:FREQ=HOURLY;INTERVAL=3;UNTIL=19970902T170000Z
      --
      --  ==> (September 2, 1997 EDT) 09:00,12:00,15:00
      -- @
      -- which should have been:
      -- [Erratum 3883](https://www.rfc-editor.org/errata/eid3883)
      --
      -- @
      -- Every 3 hours from 9:00 AM to 5:00 PM on a specific day:
      --
      --  DTSTART;TZID=America/New_York:19970902T090000
      --  RRULE:FREQ=HOURLY;INTERVAL=3;UNTIL=19970902T210000Z
      --
      --  ==> (September 2, 1997 EDT) 09:00,12:00,15:00
      -- @
      let dtstart = WholeLocalTime (fromGregorian 1997 09 02) (WholeTimeOfDay 09 00 00)
      let rule =
            (makeRecurrenceRule FrequencyHourly)
              { recurrenceRuleInterval = Interval 3,
                recurrenceRuleUntilCount = Just $ Left $ UntilDateTimeUTC $ wholeLocalTimeToUTC utc (WholeLocalTime (fromGregorian 1997 09 02) (WholeTimeOfDay 21 00 00))
              }
      -- Limit: the set is finite so the limit will just be some point beyond the end
      let limit = fromGregorian 2000 00 00
      exampleSpec
        "DTSTART;TZID=America/New_York:19970902T090000"
        "RRULE:FREQ=HOURLY;INTERVAL=3;UNTIL=19970902T210000Z"
        limit
        dtstart
        rule
        [ WholeLocalTime (fromGregorian 1997 09 02) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 09 02) (WholeTimeOfDay 12 00 00),
          WholeLocalTime (fromGregorian 1997 09 02) (WholeTimeOfDay 15 00 00)
        ]
    it "Every 15 minutes for 6 occurrences" $ do
      -- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
      --
      -- @
      -- Every 15 minutes for 6 occurrences:
      --
      -- DTSTART;TZID=America/New_York:19970902T090000
      -- RRULE:FREQ=MINUTELY;INTERVAL=15;COUNT=6
      --
      -- ==> (September 2, 1997 EDT) 09:00,09:15,09:30,09:45,10:00,10:15
      -- @
      let dtstart = WholeLocalTime (fromGregorian 1997 09 02) (WholeTimeOfDay 09 00 00)
      let rule =
            (makeRecurrenceRule FrequencyMinutely)
              { recurrenceRuleInterval = Interval 15,
                recurrenceRuleUntilCount = Just $ Right $ Count 6
              }
      -- Limit: the set is finite so the limit will just be some point beyond the end
      let limit = fromGregorian 2000 00 00
      exampleSpec
        "DTSTART;TZID=America/New_York:19970902T090000"
        "RRULE:FREQ=MINUTELY;INTERVAL=15;COUNT=6"
        limit
        dtstart
        rule
        [ WholeLocalTime (fromGregorian 1997 09 02) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 09 02) (WholeTimeOfDay 09 15 00),
          WholeLocalTime (fromGregorian 1997 09 02) (WholeTimeOfDay 09 30 00),
          WholeLocalTime (fromGregorian 1997 09 02) (WholeTimeOfDay 09 45 00),
          WholeLocalTime (fromGregorian 1997 09 02) (WholeTimeOfDay 10 00 00),
          WholeLocalTime (fromGregorian 1997 09 02) (WholeTimeOfDay 10 15 00)
        ]
    it "Every hour and a half for 4 occurrences" $ do
      -- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
      --
      -- @
      -- Every hour and a half for 4 occurrences:
      --
      -- DTSTART;TZID=America/New_York:19970902T090000
      -- RRULE:FREQ=MINUTELY;INTERVAL=90;COUNT=4
      --
      -- ==> (September 2, 1997 EDT) 09:00,10:30;12:00;13:30
      -- @
      let dtstart = WholeLocalTime (fromGregorian 1997 09 02) (WholeTimeOfDay 09 00 00)
      let rule =
            (makeRecurrenceRule FrequencyMinutely)
              { recurrenceRuleInterval = Interval 90,
                recurrenceRuleUntilCount = Just $ Right $ Count 4
              }
      -- Limit: the set is finite so the limit will just be some point beyond the end
      let limit = fromGregorian 2000 00 00
      exampleSpec
        "DTSTART;TZID=America/New_York:19970902T090000"
        "RRULE:FREQ=MINUTELY;INTERVAL=90;COUNT=4"
        limit
        dtstart
        rule
        [ WholeLocalTime (fromGregorian 1997 09 02) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 09 02) (WholeTimeOfDay 10 30 00),
          WholeLocalTime (fromGregorian 1997 09 02) (WholeTimeOfDay 12 00 00),
          WholeLocalTime (fromGregorian 1997 09 02) (WholeTimeOfDay 13 30 00)
        ]
    it "Every 20 minutes from 9:00 AM to 4:40 PM every day" $ do
      -- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
      --
      -- @
      -- Every 20 minutes from 9:00 AM to 4:40 PM every day:
      --
      -- DTSTART;TZID=America/New_York:19970902T090000
      -- RRULE:FREQ=DAILY;BYHOUR=9,10,11,12,13,14,15,16;BYMINUTE=0,20,40
      -- or
      -- RRULE:FREQ=MINUTELY;INTERVAL=20;BYHOUR=9,10,11,12,13,14,15,16
      --
      -- ==> (September 2, 1997 EDT) 9:00,9:20,9:40,10:00,10:20,
      --                             ... 16:00,16:20,16:40
      --     (September 3, 1997 EDT) 9:00,9:20,9:40,10:00,10:20,
      --                             ...16:00,16:20,16:40
      --     ...
      -- @
      let dtstart = WholeLocalTime (fromGregorian 1997 09 02) (WholeTimeOfDay 09 00 00)
      let rule1 =
            (makeRecurrenceRule FrequencyDaily)
              { recurrenceRuleByHour =
                  [ ByHour 9,
                    ByHour 10,
                    ByHour 11,
                    ByHour 12,
                    ByHour 13,
                    ByHour 14,
                    ByHour 15,
                    ByHour 16
                  ],
                recurrenceRuleByMinute =
                  [ ByMinute 0,
                    ByMinute 20,
                    ByMinute 40
                  ]
              }
      let rule2 =
            (makeRecurrenceRule FrequencyMinutely)
              { recurrenceRuleInterval = Interval 20,
                recurrenceRuleByHour =
                  [ ByHour 9,
                    ByHour 10,
                    ByHour 11,
                    ByHour 12,
                    ByHour 13,
                    ByHour 14,
                    ByHour 15,
                    ByHour 16
                  ]
              }
      let limit = fromGregorian 1997 09 03
      shouldConformStrict (propertyContentLineP "DTSTART;TZID=America/New_York:19970902T090000")
        `shouldReturn` DateTimeStartDateTime (DateTimeZoned "America/New_York" dtstart)
      shouldConformStrict (propertyContentLineP "RRULE:FREQ=DAILY;BYHOUR=9,10,11,12,13,14,15,16;BYMINUTE=0,20,40")
        `shouldReturn` rule1
      shouldConformStrict (propertyContentLineP "RRULE:FREQ=MINUTELY;INTERVAL=20;BYHOUR=9,10,11,12,13,14,15,16")
        `shouldReturn` rule2
      res1 <- shouldConformStrict $ runRWithoutZones $ recurRecurrenceRuleLocalTimes limit dtstart rule1
      res2 <- shouldConformStrict $ runRWithoutZones $ recurRecurrenceRuleLocalTimes limit dtstart rule2
      res1
        `shouldBe` S.fromList
          ( do
              dn <- [2, 3]
              h <- [9 .. 16]
              m <- [00, 20, 40]
              pure (WholeLocalTime (fromGregorian 1997 09 dn) (WholeTimeOfDay h m 00))
          )
      res2 `shouldBe` res1
    it "An example where the days generated makes a difference because of WKST" $ do
      -- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
      --
      -- @
      -- An example where the days generated makes a difference because of WKST:
      --
      -- DTSTART;TZID=America/New_York:19970805T090000
      -- RRULE:FREQ=WEEKLY;INTERVAL=2;COUNT=4;BYDAY=TU,SU;WKST=MO
      --
      -- ==> (1997 EDT) August 5,10,19,24
      -- @
      let dtstart = WholeLocalTime (fromGregorian 1997 08 05) (WholeTimeOfDay 09 00 00)
      let rule =
            (makeRecurrenceRule FrequencyWeekly)
              { recurrenceRuleInterval = Interval 2,
                recurrenceRuleUntilCount = Just $ Right $ Count 4,
                recurrenceRuleByDay = [ByDayEvery Tuesday, ByDayEvery Sunday],
                recurrenceRuleWeekStart = WeekStart Monday
              }
      -- Limit: the set is finite so the limit will just be some point beyond the end
      let limit = fromGregorian 2000 00 00
      exampleSpec
        "DTSTART;TZID=America/New_York:19970805T090000"
        "RRULE:FREQ=WEEKLY;INTERVAL=2;COUNT=4;BYDAY=TU,SU;WKST=MO"
        limit
        dtstart
        rule
        [ WholeLocalTime (fromGregorian 1997 08 05) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 08 10) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 08 19) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 08 24) (WholeTimeOfDay 09 00 00)
        ]
    it "changing only WKST from MO to SU, yields different results.." $ do
      -- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
      --
      -- @
      -- changing only WKST from MO to SU, yields different results...
      --
      -- DTSTART;TZID=America/New_York:19970805T090000
      -- RRULE:FREQ=WEEKLY;INTERVAL=2;COUNT=4;BYDAY=TU,SU;WKST=SU
      --
      -- ==> (1997 EDT) August 5,17,19,31
      -- @
      let dtstart = WholeLocalTime (fromGregorian 1997 08 05) (WholeTimeOfDay 09 00 00)
      let rule =
            (makeRecurrenceRule FrequencyWeekly)
              { recurrenceRuleInterval = Interval 2,
                recurrenceRuleUntilCount = Just $ Right $ Count 4,
                recurrenceRuleByDay = [ByDayEvery Tuesday, ByDayEvery Sunday],
                recurrenceRuleWeekStart = WeekStart Sunday
              }
      -- Limit: the set is finite so the limit will just be some point beyond the end
      let limit = fromGregorian 2000 00 00
      exampleSpec
        "DTSTART;TZID=America/New_York:19970805T090000"
        "RRULE:FREQ=WEEKLY;INTERVAL=2;COUNT=4;BYDAY=TU,SU;WKST=SU"
        limit
        dtstart
        rule
        [ WholeLocalTime (fromGregorian 1997 08 05) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 08 17) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 08 19) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 1997 08 31) (WholeTimeOfDay 09 00 00)
        ]
    -- [section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- Recurrence rules may generate recurrence instances with an invalid
    -- date (e.g., February 30) or nonexistent local time (e.g., 1:30 AM
    -- on a day where the local time is moved forward by an hour at 1:00
    -- AM).  Such recurrence instances MUST be ignored and MUST NOT be
    -- counted as part of the recurrence set.
    -- @
    --
    -- [Erratum 4271](https://www.rfc-editor.org/errata/eid4271)
    --
    -- @
    -- It should say:
    --
    -- Recurrence rules may generate recurrence instances with an invalid
    -- date (e.g., February 30). Such recurrence instances MUST be ignored
    -- and MUST NOT be counted as part of the recurrence set.
    --
    -- Recurrence rules may generate recurrence instances with a nonexistent
    -- local time ((e.g., 1:30 AM on a day where the local time is moved
    -- forward by an hour at 1:00 AM).  Such recurrence instances are
    -- handled as specified in Section 3.3.5.
    -- @
    it "An example where an invalid date (i.e., February 30) is ignored" $ do
      -- [section 3.8.5.3](https://datatracker.ietf.org/doc/html/rfc5545#section-3.8.5.3)
      --
      -- @
      -- An example where an invalid date (i.e., February 30) is ignored.
      --
      -- DTSTART;TZID=America/New_York:20070115T090000
      -- RRULE:FREQ=MONTHLY;BYMONTHDAY=15,30;COUNT=5
      --
      -- ==> (2007 EST) January 15,30
      --     (2007 EST) February 15
      --     (2007 EDT) March 15,30
      -- @
      let dtstart = WholeLocalTime (fromGregorian 2007 01 15) (WholeTimeOfDay 09 00 00)
      let rule =
            (makeRecurrenceRule FrequencyMonthly)
              { recurrenceRuleByMonthDay = [ByMonthDay 15, ByMonthDay 30],
                recurrenceRuleUntilCount = Just $ Right $ Count 5
              }
      -- Limit: the set is finite so the limit will just be some point beyond the end
      let limit = fromGregorian 2020 00 00
      exampleSpec
        "DTSTART;TZID=America/New_York:20070115T090000"
        "RRULE:FREQ=MONTHLY;BYMONTHDAY=15,30;COUNT=5"
        limit
        dtstart
        rule
        [ WholeLocalTime (fromGregorian 2007 01 15) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 2007 01 30) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 2007 02 15) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 2007 03 15) (WholeTimeOfDay 09 00 00),
          WholeLocalTime (fromGregorian 2007 03 30) (WholeTimeOfDay 09 00 00)
        ]
