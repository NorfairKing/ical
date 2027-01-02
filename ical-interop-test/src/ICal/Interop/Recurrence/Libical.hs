{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | The C library libical.
module ICal.Interop.Recurrence.Libical
  ( libicalExpander,
  )
where

import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Set as S
import ICal
import ICal.Interop.Everywhere
import ICal.Interop.Exclusion
import ICal.Interop.Recurrence (Expander (..))
import ICal.Interop.Recurrence.Avoid
import Path

libicalExpander :: Expander
libicalExpander =
  Expander
    { expanderProgram = [relfile|libical-expand|],
      expanderExclusions = libicalExclusions
    }

libicalExclusions :: [Exclusion]
libicalExclusions =
  [ exclusion
      "a COUNT of zero"
      (rejects (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=DAILY;COUNT=0"]) :| [])
      (everywhere (\(Count c) -> Count (max 1 c))),
    -- libical does not count the DTSTART.
    exclusion
      "an INTERVAL of less than a day with limits"
      (changes (inEvent ["DTSTART:20010101T070000Z", "RRULE:FREQ=SECONDLY;INTERVAL=3603;COUNT=4;BYHOUR=6,7"]) :| [])
      (everywhere withoutIntervalOfLimitedTimes),
    exclusion
      "large INTERVALs"
      (rejects (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=SECONDLY;INTERVAL=32768"]) :| [])
      (everywhere (\(Interval i) -> Interval (min 32767 i))),
    exclusion
      "weeks with other limits"
      (changes (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=YEARLY;BYDAY=MO,TU,WE,TH,FR,SA,SU;BYWEEKNO=2;BYMONTH=1"]) :| [])
      (everywhere withoutLimitsOnWeekNumbers),
    -- In a year of 52 weeks, libical takes the 53rd week from the end for the
    -- last week of the year before, but only in a rule without days.
    exclusion
      "the 53rd week from the end without days"
      (changes (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=YEARLY;BYWEEKNO=-53"]) :| [])
      ( everywhere
          ( \rule ->
              if S.member (ByWeekNo (-53)) (recurrenceRuleByWeekNo rule)
                then withDaysOfWeekNumbers rule
                else rule
          )
      ),
    exclusion
      "days of the year with other limits"
      (rejects (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=YEARLY;BYYEARDAY=1;BYMONTH=1"]) :| [])
      (everywhere withoutLimitsOnYearDays),
    exclusion
      "leap seconds"
      (changes (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=MINUTELY;BYSECOND=0,60"]) :| [])
      (everywhere (\(BySecond s) -> BySecond (min 59 s))),
    exclusion
      "rules without any instances"
      (rejects (inEvent ["DTSTART:20010201T000000Z", "RRULE:FREQ=YEARLY;BYDAY=5TH;BYMONTHDAY=1;BYMONTH=1,2"]) :| [])
      ( everywhere
          ( \rule ->
              if any isNumericByDay (recurrenceRuleByDay rule)
                then rule {recurrenceRuleByMonthDay = S.empty}
                else rule
          )
      )
  ]
