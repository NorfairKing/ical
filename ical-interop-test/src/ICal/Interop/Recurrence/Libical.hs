{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | The C library libical.
module ICal.Interop.Recurrence.Libical
  ( libicalExpander,
  )
where

import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Set as S
import Data.Time (DayOfWeek (..))
import ICal
import ICal.Interop.Everywhere
import ICal.Interop.Exclusion
import ICal.Interop.Recurrence (Expander (..))
import ICal.Interop.Recurrence.Avoid
import ICal.Interop.Recurrence.ZonedAvoid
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
    -- libical takes the day after the day of the week of the DTSTART.
    --
    -- [RFC 5545 section 3.3.10](https://datatracker.ietf.org/doc/html/rfc5545#section-3.3.10)
    --
    -- @
    -- Similarly, if the BYMINUTE, BYHOUR, BYDAY,
    -- BYMONTHDAY, or BYMONTH rule part were missing, the appropriate
    -- minute, hour, day, or month would have been retrieved from the
    -- "DTSTART" property.
    -- @
    exclusion
      "weeks without days"
      (changes (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=YEARLY;BYWEEKNO=20"]) :| [])
      (everywhere withDaysOfWeekNumbers),
    exclusion
      "an INTERVAL of less than a day with limits"
      (changes (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=HOURLY;INTERVAL=2;BYHOUR=0,9"]) :| [])
      (everywhere withoutIntervalOfLimitedTimes),
    exclusion
      "positions in other rules than monthly and yearly ones"
      (changes (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=WEEKLY;BYDAY=MO,TU;BYSETPOS=1"]) :| [])
      (everywhere (withPositionsOnlyIn [FrequencyMonthly, FrequencyYearly])),
    exclusion
      "large INTERVALs"
      (rejects (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=SECONDLY;INTERVAL=32768"]) :| [])
      (everywhere (\(Interval i) -> Interval (min 32767 i))),
    exclusion
      "weeks with other limits"
      (changes (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=YEARLY;BYDAY=MO,TU,WE,TH,FR,SA,SU;BYWEEKNO=2;BYMONTH=1"]) :| [])
      (everywhere withoutLimitsOnWeekNumbers),
    exclusion
      "weeks from the end of the year and around New Year"
      ( changes (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=YEARLY;BYDAY=TU;BYWEEKNO=-2;WKST=TU"])
          :| [ changes (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=YEARLY;BYDAY=SU;BYWEEKNO=52"]),
               changes (inEvent ["DTSTART:20020101T000000Z", "RRULE:FREQ=YEARLY;INTERVAL=2;BYDAY=MO,TU,WE,TH,FR,SA,SU;BYWEEKNO=1"])
             ]
      )
      (everywhere (\(ByWeekNo n) -> withoutWeeksAroundNewYear (ByWeekNo (abs n)))),
    exclusion
      "days of the year with other limits"
      (rejects (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=YEARLY;BYYEARDAY=1;BYMONTH=1"]) :| [])
      (everywhere withoutLimitsOnYearDays),
    exclusion
      "positions that no instance has"
      (rejects (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=MONTHLY;BYMONTHDAY=1;BYSETPOS=2"]) :| [])
      (everywhere withFirstAndLastPositions),
    exclusion
      "positions of times"
      (changes (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=MONTHLY;BYHOUR=0,8;BYSETPOS=1"]) :| [])
      (everywhere withoutPositionsOfTimes),
    exclusion
      "a COUNT of times"
      (changes (inEvent ["DTSTART:20010101T000001Z", "RRULE:FREQ=SECONDLY;COUNT=2;BYSECOND=0,1"]) :| [])
      (everywhere withoutCountOfTimes),
    exclusion
      "an INTERVAL of weeks that do not start on Monday"
      (changes (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=WEEKLY;INTERVAL=2;BYDAY=MO,SU;WKST=TU"]) :| [])
      ( everywhere
          ( \rule ->
              if recurrenceRuleFrequency rule == FrequencyWeekly
                then rule {recurrenceRuleWeekStart = WeekStart Monday}
                else rule
          )
      ),
    exclusion
      "leap seconds"
      (changes (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=MINUTELY;BYSECOND=0,60"]) :| [])
      (everywhere (\(BySecond s) -> BySecond (min 59 s))),
    exclusion
      "positions with the same day of the month twice"
      (rejects (inEvent ["DTSTART:20010101T000000Z", "RRULE:FREQ=YEARLY;BYMONTHDAY=-22,1,10;BYMONTH=1;BYSETPOS=-1"]) :| [])
      ( everywhere
          ( \rule ->
              if S.null (recurrenceRuleBySetPos rule)
                then rule
                else rule {recurrenceRuleByMonthDay = S.map (ByMonthDay . abs . unByMonthDay) (recurrenceRuleByMonthDay rule)}
          )
      ),
    exclusion
      "rules without any instances"
      (rejects (inEvent ["DTSTART:20010201T000000Z", "RRULE:FREQ=YEARLY;BYDAY=5TH;BYMONTHDAY=1;BYMONTH=1,2"]) :| [])
      ( everywhere
          ( \rule ->
              if any isNumericByDay (recurrenceRuleByDay rule)
                then rule {recurrenceRuleByMonthDay = S.empty}
                else rule
          )
      ),
    gapExclusion,
    repeatedTimeExclusion
  ]
