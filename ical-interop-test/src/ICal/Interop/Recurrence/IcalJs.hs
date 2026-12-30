{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | The JavaScript library ical.js.
module ICal.Interop.Recurrence.IcalJs
  ( icalJsExpander,
  )
where

import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Set as S
import ICal
import ICal.Interop.Everywhere
import ICal.Interop.Exclusion
import ICal.Interop.Recurrence (Expander (..))
import ICal.Interop.Recurrence.Avoid
import ICal.Interop.Recurrence.ZonedAvoid
import Path

icalJsExpander :: Expander
icalJsExpander =
  Expander
    { expanderProgram = [relfile|icaljs-expand|],
      expanderExclusions = icalJsExclusions
    }

icalJsExclusions :: [Exclusion]
icalJsExclusions =
  [ exclusion
      "weeks of the year"
      (changes (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=YEARLY;BYWEEKNO=20;BYDAY=TU"]) :| [])
      ( everywhere
          ( \rule ->
              if S.null (recurrenceRuleByWeekNo rule)
                then rule
                else
                  rule
                    { recurrenceRuleByWeekNo = S.empty,
                      recurrenceRuleBySetPos = S.empty
                    }
          )
      ),
    exclusion
      "an INTERVAL of less than a day with limits"
      (changes (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=HOURLY;INTERVAL=2;BYHOUR=0,9"]) :| [])
      (everywhere withoutIntervalOfLimitedTimes),
    exclusion
      "positions of anything but the days of the week without numbers in a month"
      ( changes (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=WEEKLY;BYMINUTE=0,1;BYSETPOS=1"])
          :| [ changes (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=MONTHLY;BYMONTHDAY=1,25;BYSETPOS=1"]),
               changes (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=MONTHLY;BYDAY=1SA,3TU;BYSETPOS=-2"])
             ]
      )
      ( everywhere
          ( \rule ->
              if S.null (recurrenceRuleByMonthDay rule)
                && not (S.null (recurrenceRuleByDay rule))
                && not (any isNumericByDay (recurrenceRuleByDay rule))
                then withPositionsOnlyIn [FrequencyMonthly] rule
                else rule {recurrenceRuleBySetPos = S.empty}
          )
      ),
    exclusion
      "days from the end of the month in other rules than monthly ones"
      (changes (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=DAILY;BYMONTHDAY=-1,1"]) :| [])
      ( everywhere
          ( \rule ->
              if recurrenceRuleFrequency rule == FrequencyMonthly
                then rule
                else rule {recurrenceRuleByMonthDay = S.map (ByMonthDay . abs . unByMonthDay) (recurrenceRuleByMonthDay rule)}
          )
      ),
    exclusion
      "days of the year with other limits"
      (rejects (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=SECONDLY;BYYEARDAY=1"]) :| [rejects (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=YEARLY;BYMONTHDAY=1;BYYEARDAY=1;BYMONTH=1"])])
      ( everywhere
          ( \rule ->
              if recurrenceRuleFrequency rule == FrequencyYearly
                && S.null (recurrenceRuleByMonthDay rule)
                && S.null (recurrenceRuleByMonth rule)
                && S.null (recurrenceRuleByDay rule)
                then rule
                else rule {recurrenceRuleByYearDay = S.empty}
          )
      ),
    exclusion
      "an INTERVAL of months with limits"
      (changes (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=MONTHLY;INTERVAL=2;BYMONTH=1,10"]) :| [])
      (everywhere withoutIntervalOfMonths),
    exclusion
      "times in monthly and yearly rules"
      ( changes (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=YEARLY;BYHOUR=0,17"])
          :| [ changes (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=MONTHLY;BYHOUR=0,3;BYDAY=1MO"])
             ]
      )
      (everywhere (withoutTimesIn [FrequencyMonthly, FrequencyYearly])),
    exclusion
      "a COUNT of zero"
      (changes (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=DAILY;COUNT=0"]) :| [])
      (everywhere (\(Count c) -> Count (max 1 c))),
    exclusion
      "days with large numbers"
      ( changes (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=YEARLY;BYDAY=47TH"])
          :| [ changes (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=MONTHLY;BYDAY=-5TH,1MO;BYMONTH=1,3;WKST=TU"])
             ]
      )
      (everywhere (withByDayNumbersAtMost 4)),
    exclusion
      "days of the week in days of the month"
      (changes (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=MONTHLY;INTERVAL=2;BYDAY=MO;BYMONTHDAY=-1,1"]) :| [])
      ( everywhere
          ( \rule ->
              if S.null (recurrenceRuleByDay rule)
                then rule
                else rule {recurrenceRuleByMonthDay = S.empty}
          )
      ),
    exclusion
      "a COUNT of limits"
      (changes (inEvent ["DTSTART:20010501T000000Z", "RRULE:FREQ=MONTHLY;COUNT=3;BYMONTH=4,5"]) :| [])
      (everywhere withoutCountOfLimits),
    exclusion
      "days that a month does not have"
      (changes (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=YEARLY;BYMONTHDAY=1,30;BYMONTH=1,2"]) :| [])
      ( everywhere
          ( \rule ->
              if recurrenceRuleFrequency rule == FrequencyYearly
                then rule {recurrenceRuleByMonthDay = S.map (ByMonthDay . max (-28) . min 28 . unByMonthDay) (recurrenceRuleByMonthDay rule)}
                else rule
          )
      ),
    exclusion
      "leap seconds"
      (changes (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=MINUTELY;BYSECOND=0,60"]) :| [])
      (everywhere (\(BySecond s) -> BySecond (min 59 s))),
    -- It tries every second until the next instance, so it never stops looking if
    -- there is none, and may need longer than we wait if there is one.
    exclusion
      "days of the month and months in rules of seconds"
      (timesOut (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=SECONDLY;BYMONTHDAY=30;BYMONTH=2"]) :| [])
      ( everywhere
          ( \rule ->
              if recurrenceRuleFrequency rule == FrequencySecondly
                then
                  rule
                    { recurrenceRuleByMonthDay = S.empty,
                      recurrenceRuleByMonth = S.empty
                    }
                else rule
          )
      ),
    exclusion
      "the day of a DTSTART that a month does not have"
      (changes (inEvent ["DTSTART:20010131T000000Z", "RRULE:FREQ=YEARLY;BYMONTH=1,2"]) :| [])
      (everywhere withLongMonths),
    exclusion
      "UTC offsets with seconds"
      ( changes
          ( withTimeZone
              [ "BEGIN:STANDARD",
                "DTSTART:18000101T000000",
                "TZOFFSETFROM:+001730",
                "TZOFFSETTO:+001730",
                "END:STANDARD"
              ]
              ["DTSTART;TZID=Test:18500101T120000", "RRULE:FREQ=DAILY"]
          )
          :| []
      )
      (everywhere (\(UTCOffset offset) -> UTCOffset (60 * (offset `quot` 60)))),
    gapExclusion,
    repeatedTimeExclusion
  ]
